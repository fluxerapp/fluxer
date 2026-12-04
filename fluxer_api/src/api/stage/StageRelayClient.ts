// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {Logger} from '@app/api/Logger';
import {
	stageRelayMovesTotal,
	stageRelayRequestsTotal,
	stageRelayRestartsTotal,
	trackUsableStageRelays,
} from '@app/api/stage/StageRelayMetrics';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const RELAY_HEALTH_TIMEOUT_MS = 1500;
const RELAY_REQUEST_TIMEOUT_MS = 2000;
const RELAY_HEALTH_CACHE_MS = 5000;
const RELAY_HEALTH_GRACE_MS = 30_000;
const RELAY_HEALTH_PROBE_MS = 10_000;
const RELAY_STATE_TTL_SECONDS = 60 * 60 * 24;

export interface StageRelayRoom {
	room: string;
	url: string;
	token: string;
}

interface StageRelaySpeaker {
	user_id: string;
	rooms: Array<StageRelayRoom>;
}

export interface StageRelayState {
	origin: StageRelayRoom;
	speakers: Array<StageRelaySpeaker>;
}

interface RelayHealth {
	checkedAt: number;
	healthyAt: number;
	reachable: boolean;
	draining: boolean;
	bootId: string | null;
	stages: number;
}

interface RelaySendResult {
	status: number;
	version: number | null;
}

interface RelayHealthBody {
	ok?: boolean;
	boot_id?: string;
	draining?: boolean;
	stages?: Array<unknown>;
}

function stageRelayId(guildId: GuildID, channelId: ChannelID): string {
	return `${guildId}_${channelId}`;
}

function assignmentKey(channelId: ChannelID): string {
	return `stage:${channelId}:relay`;
}

function versionKey(channelId: ChannelID): string {
	return `stage:${channelId}:relay_version`;
}

function parseStageRelayUrls(raw: string | undefined): Array<string> {
	if (!raw) return [];
	const urls = raw
		.split(/[\s,]+/u)
		.map((value) => value.trim().replace(/\/+$/u, ''))
		.filter((value) => value !== '');
	return [...new Set(urls)];
}

function parseRelayVersion(text: string): number | null {
	try {
		const body = JSON.parse(text) as {version?: unknown};
		return typeof body.version === 'number' && Number.isSafeInteger(body.version) ? body.version : null;
	} catch {
		return null;
	}
}

function rendezvousScore(channelId: ChannelID, url: string): string {
	return createHash('sha256').update(`${channelId}|${url}`).digest('hex');
}

export class StageRelayClient {
	private readonly urls: Array<string>;
	private readonly relays = new Map<string, RelayHealth>();
	private probeTimer: ReturnType<typeof setInterval> | null = null;

	constructor(
		private readonly kv: IKVProvider,
		rawUrls: string | undefined = Config.voice.stageRelayUrl,
		private readonly secret: string | undefined = Config.voice.stageRelaySecret,
	) {
		this.urls = parseStageRelayUrls(rawUrls);
		trackUsableStageRelays(() => this.urls.filter((url) => this.usableNow(url)).length);
		if (this.isConfigured()) {
			void this.probe();
			this.probeTimer = setInterval(() => void this.probe(), RELAY_HEALTH_PROBE_MS);
			this.probeTimer.unref();
		}
	}

	stop(): void {
		if (this.probeTimer) clearInterval(this.probeTimer);
		this.probeTimer = null;
	}

	isConfigured(): boolean {
		return this.urls.length > 0 && Boolean(this.secret);
	}

	async isHealthy(): Promise<boolean> {
		if (!this.isConfigured()) return false;
		const usable = await Promise.all(this.urls.map((url) => this.usable(url)));
		return usable.some(Boolean);
	}

	async nextVersion(channelId: ChannelID): Promise<number> {
		const key = versionKey(channelId);
		const version = await this.kv.incr(key);
		await this.kv.expire(key, RELAY_STATE_TTL_SECONDS);
		return version;
	}

	async push(params: {
		guildId: GuildID;
		channelId: ChannelID;
		version: number;
		state: StageRelayState;
	}): Promise<boolean> {
		if (!this.isConfigured()) return false;
		const {guildId, channelId} = params;
		const id = stageRelayId(guildId, channelId);
		const body = {version: params.version, ...params.state};
		const excluded = new Set<string>();
		for (let attempt = 0; attempt < this.urls.length; attempt += 1) {
			const target = await this.resolve(channelId, excluded);
			if (!target) return false;
			const {status, version} = await this.send(target.url, 'PUT', `/stages/${id}`, body);
			if (status === 200) {
				if (target.previous) {
					stageRelayMovesTotal.inc();
					void this.send(target.previous, 'DELETE', `/stages/${id}`, null);
				}
				if (version !== null && version > params.version) await this.catchUpVersion(channelId, version);
				return true;
			}
			if (status === 503) this.markDraining(target.url);
			excluded.add(target.url);
		}
		return false;
	}

	async release(guildId: GuildID, channelId: ChannelID): Promise<void> {
		if (!this.isConfigured()) return;
		const assigned = await this.kv.get(assignmentKey(channelId));
		if (assigned === null) return;
		if (this.urls.includes(assigned)) {
			await this.send(assigned, 'DELETE', `/stages/${stageRelayId(guildId, channelId)}`, null);
		}
		await this.kv.del(assignmentKey(channelId));
	}

	async closeStage(guildId: GuildID, channelId: ChannelID): Promise<void> {
		if (!this.isConfigured()) return;
		const id = stageRelayId(guildId, channelId);
		await Promise.all(this.urls.map((url) => this.send(url, 'DELETE', `/stages/${id}`, null)));
		await this.kv.del(assignmentKey(channelId));
	}

	private async catchUpVersion(channelId: ChannelID, relayVersion: number): Promise<void> {
		const key = versionKey(channelId);
		const current = Number.parseInt((await this.kv.get(key)) ?? '0', 10) || 0;
		if (relayVersion <= current) return;
		await this.kv.set(key, relayVersion.toString(), 'EX', RELAY_STATE_TTL_SECONDS);
		Logger.warn(
			{channelId: channelId.toString(), relayVersion, current},
			'Stage relay version counter was behind the relay',
		);
	}

	private async resolve(
		channelId: ChannelID,
		excluded: ReadonlySet<string>,
	): Promise<{url: string; previous: string | null} | null> {
		const key = assignmentKey(channelId);
		const assigned = await this.kv.get(key);
		const known = assigned !== null && this.urls.includes(assigned) ? assigned : null;
		if (known && !excluded.has(known) && (await this.usable(known))) {
			await this.kv.expire(key, RELAY_STATE_TTL_SECONDS);
			return {url: known, previous: null};
		}
		const candidates = this.urls.filter((url) => !excluded.has(url));
		const usable = await Promise.all(candidates.map(async (url) => ((await this.usable(url)) ? url : null)));
		const ranked = usable
			.filter((url): url is string => url !== null)
			.sort(
				(a, b) =>
					this.stageCount(a) - this.stageCount(b) ||
					rendezvousScore(channelId, b).localeCompare(rendezvousScore(channelId, a)),
			);
		const pick = ranked[0];
		if (!pick) {
			return known && !excluded.has(known) ? {url: known, previous: null} : null;
		}
		if (assigned === null) {
			if (await this.kv.setnx(key, pick, RELAY_STATE_TTL_SECONDS)) return {url: pick, previous: null};
			const winner = await this.kv.get(key);
			if (winner !== null && this.urls.includes(winner) && !excluded.has(winner)) return {url: winner, previous: null};
		}
		await this.kv.set(key, pick, 'EX', RELAY_STATE_TTL_SECONDS);
		Logger.info({channelId: channelId.toString(), from: known, to: pick}, 'Stage moved to another stage relay');
		return {url: pick, previous: known};
	}

	private async probe(): Promise<void> {
		await Promise.all(this.urls.map((url) => this.usable(url)));
	}

	private stageCount(url: string): number {
		return this.relays.get(url)?.stages ?? 0;
	}

	private usableNow(url: string): boolean {
		const health = this.relays.get(url);
		if (!health || health.draining) return false;
		return health.reachable || (health.healthyAt > 0 && Date.now() - health.healthyAt < RELAY_HEALTH_GRACE_MS);
	}

	private markDraining(url: string): void {
		const health = this.relays.get(url);
		if (health) health.draining = true;
	}

	private async usable(url: string): Promise<boolean> {
		const now = Date.now();
		const cached = this.relays.get(url);
		if (cached && now - cached.checkedAt < RELAY_HEALTH_CACHE_MS) return this.usableNow(url);
		const health: RelayHealth = cached ?? {
			checkedAt: now,
			healthyAt: 0,
			reachable: false,
			draining: false,
			bootId: null,
			stages: 0,
		};
		health.checkedAt = now;
		this.relays.set(url, health);
		try {
			const response = await this.request(url, 'GET', '/health', undefined, RELAY_HEALTH_TIMEOUT_MS);
			const body = response.ok ? ((await response.json()) as RelayHealthBody) : null;
			health.reachable = body?.ok === true;
			if (body && health.reachable) {
				health.healthyAt = now;
				health.draining = body.draining === true;
				health.stages = Array.isArray(body.stages) ? body.stages.length : 0;
				const bootId = typeof body.boot_id === 'string' ? body.boot_id : null;
				if (health.bootId !== null && bootId !== null && bootId !== health.bootId) {
					stageRelayRestartsTotal.inc();
					Logger.warn({url}, 'Stage relay restarted');
				}
				health.bootId = bootId;
			} else {
				Logger.warn({url, status: response.status}, 'Stage relay health check failed');
			}
		} catch (error) {
			health.reachable = false;
			Logger.warn({error, url}, 'Stage relay health check failed');
		}
		return this.usableNow(url);
	}

	private async send(url: string, method: string, path: string, body: unknown): Promise<RelaySendResult> {
		const route = method === 'PUT' ? 'put_stage' : 'delete_stage';
		try {
			const response = await this.request(url, method, path, body);
			const text = await response.text().catch(() => '');
			const ok = response.ok || (method === 'DELETE' && response.status === 404);
			stageRelayRequestsTotal.inc(`route="${route}",result="${ok ? 'ok' : response.status}"`);
			if (!ok) Logger.warn({url, method, path, status: response.status}, 'Stage relay request failed');
			return {status: ok ? 200 : response.status, version: ok ? parseRelayVersion(text) : null};
		} catch (error) {
			stageRelayRequestsTotal.inc(`route="${route}",result="error"`);
			Logger.warn({error, url, method, path}, 'Stage relay request failed');
			return {status: 0, version: null};
		}
	}

	private async request(
		url: string,
		method: string,
		path: string,
		body?: unknown,
		timeoutMs: number = RELAY_REQUEST_TIMEOUT_MS,
	): Promise<Response> {
		const headers: Record<string, string> = {};
		if (this.secret) headers['Authorization'] = `Bearer ${this.secret}`;
		if (body !== undefined && body !== null) headers['Content-Type'] = 'application/json';
		return fetch(`${url}${path}`, {
			method,
			headers,
			body: body !== undefined && body !== null ? JSON.stringify(body) : undefined,
			signal: AbortSignal.timeout(timeoutMs),
		});
	}
}

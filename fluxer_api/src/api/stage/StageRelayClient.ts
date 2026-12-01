// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {Logger} from '@app/api/Logger';

const RELAY_REQUEST_TIMEOUT_MS = 5000;
const RELAY_HEALTH_CACHE_MS = 5000;
const RELAY_HEALTH_GRACE_MS = 30_000;

export interface StageRelayRoom {
	room: string;
	url: string;
	token: string;
}

export interface StageRelaySpeaker {
	user_id: string;
	rooms: Array<StageRelayRoom>;
}

function stageRelayId(guildId: GuildID, channelId: ChannelID): string {
	return `${guildId}_${channelId}`;
}

export class StageRelayClient {
	private healthCheckedAt = 0;
	private healthyAt = 0;
	private healthy = false;

	constructor(
		private readonly baseUrl: string | undefined = Config.voice.stageRelayUrl,
		private readonly secret: string | undefined = Config.voice.stageRelaySecret,
	) {}

	isConfigured(): boolean {
		return Boolean(this.baseUrl && this.secret);
	}

	async isHealthy(): Promise<boolean> {
		if (!this.isConfigured()) return false;
		const now = Date.now();
		if (now - this.healthCheckedAt < RELAY_HEALTH_CACHE_MS) return this.healthy;
		this.healthCheckedAt = now;
		let ok = false;
		try {
			ok = (await this.request('GET', '/health')).ok;
		} catch (error) {
			Logger.warn({error}, 'Stage relay health check failed');
		}
		if (ok) this.healthyAt = now;
		this.healthy = ok || (this.healthyAt > 0 && now - this.healthyAt < RELAY_HEALTH_GRACE_MS);
		return this.healthy;
	}

	async ensureStage(params: {
		guildId: GuildID;
		channelId: ChannelID;
		origin: StageRelayRoom;
		shards: Array<StageRelayRoom>;
	}): Promise<boolean> {
		const id = stageRelayId(params.guildId, params.channelId);
		return this.send('POST', `/stages/${id}`, {
			origin_url: params.origin.url,
			origin_room: params.origin.room,
			origin_token: params.origin.token,
			shards: params.shards,
		});
	}

	async syncSpeakers(params: {
		guildId: GuildID;
		channelId: ChannelID;
		speakers: Array<StageRelaySpeaker>;
	}): Promise<boolean> {
		const id = stageRelayId(params.guildId, params.channelId);
		return this.send('PUT', `/stages/${id}/speakers`, {speakers: params.speakers});
	}

	async closeStage(guildId: GuildID, channelId: ChannelID): Promise<boolean> {
		return this.send('DELETE', `/stages/${stageRelayId(guildId, channelId)}`, null);
	}

	private async send(method: string, path: string, body: unknown): Promise<boolean> {
		if (!this.isConfigured()) return false;
		try {
			const response = await this.request(method, path, body);
			if (!response.ok && response.status !== 404) {
				Logger.warn({method, path, status: response.status}, 'Stage relay request failed');
				return false;
			}
			return true;
		} catch (error) {
			Logger.warn({error, method, path}, 'Stage relay request failed');
			return false;
		}
	}

	private async request(method: string, path: string, body?: unknown): Promise<Response> {
		const headers: Record<string, string> = {};
		if (this.secret) headers['Authorization'] = `Bearer ${this.secret}`;
		if (body !== undefined && body !== null) headers['Content-Type'] = 'application/json';
		return fetch(new URL(path, this.baseUrl), {
			method,
			headers,
			body: body !== undefined && body !== null ? JSON.stringify(body) : undefined,
			signal: AbortSignal.timeout(RELAY_REQUEST_TIMEOUT_MS),
		});
	}
}

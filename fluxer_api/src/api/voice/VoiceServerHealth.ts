// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {Logger} from '@app/api/Logger';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {
	probeLiveKit,
	resolveRoomServiceEndpoint,
	usesPublicEndpoint,
	VoiceEndpointError,
} from '@app/api/voice/VoiceServerEndpoints';
import type {VoiceServerConfigurationMessage, VoiceTopology} from '@app/api/voice/VoiceTopology';

export type VoiceServerHealthStatus = 'up' | 'down' | 'unknown';

export interface VoiceServerHealthState {
	status: VoiceServerHealthStatus;
	checkedAt: Date | null;
	error: string | null;
}

export interface VoiceServerHealthSource {
	get(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): VoiceServerHealthState;
	unplaceable(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): boolean;
	confirm?(server: VoiceServerRecord, deadlineMs: number): Promise<boolean>;
}

const FAILURES_BEFORE_DOWN = 2;
const PROBE_TIMEOUT_MS = 3000;
const CONFIRM_DELAY_MS = 1000;
const FLUXER_VOICE_NODE_HEALTH_INTERVAL_MS = 5000;
const STOPPING_HOLD_MS = 60_000;
const STOPPING_ERROR = 'stopping';
const UNKNOWN: VoiceServerHealthState = {status: 'unknown', checkedAt: null, error: null};

type Probe = (server: VoiceServerRecord) => Promise<void>;
type DownListener = (serverIds: Array<string>) => void;
type FallListener = (server: VoiceServerRecord) => void;
type BootReader = (server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>) => string | null;

interface VoiceBackendHealthOptions {
	probe?: Probe;
	intervalMs?: number;
	confirmDelayMs?: number;
	sampleFluxerVoice?: Probe;
	fluxerVoiceBoot?: BootReader;
	onDown?: DownListener;
	onUp?: DownListener;
	announceDown?: FallListener;
	now?: () => number;
}

const probeVoiceServer: Probe = (server) =>
	probeLiveKit(resolveRoomServiceEndpoint(server), {
		checkAddress: usesPublicEndpoint(server),
		allowPrivate: Config.voice.joinAllowPrivateEndpoints,
		timeoutMs: PROBE_TIMEOUT_MS,
	});

interface Entry extends VoiceServerHealthState {
	failures: number;
	stoppingSinceMs: number | null;
	stoppingBootId: string | null;
	probe: number;
}

type CheckReason = 'periodic' | 'update' | 'ready' | 'confirm';

interface InFlight {
	reason: CheckReason;
	confirming: boolean;
	started: boolean;
	behind: InFlight | null;
	recorded: Promise<void>;
	promise: Promise<void>;
}

function joins(current: InFlight, reason: CheckReason): boolean {
	if (!current.started) return true;
	if (reason === 'periodic') return true;
	if (reason === 'update' || reason === 'confirm') return current.reason !== 'periodic';
	return false;
}

function waitsOnPeriodic(flight: InFlight): boolean {
	if (flight.started) return flight.reason === 'periodic';
	return flight.behind !== null && waitsOnPeriodic(flight.behind);
}

function overtakes(current: InFlight, reason: CheckReason): boolean {
	return reason === 'confirm' && waitsOnPeriodic(current);
}

function key(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): string {
	return `${server.regionId}\u0000${server.serverId}`;
}

function tell<T>(listener: ((value: T) => void) | null, value: T): void {
	if (listener === null) return;
	try {
		listener(value);
	} catch (error) {
		Logger.error({error}, 'Voice server health listener failed');
	}
}

function isDead(entry: Entry | undefined): boolean {
	return entry !== undefined && entry.status === 'down' && entry.stoppingSinceMs === null;
}

class VoiceServerHealthMonitor implements VoiceServerHealthSource {
	private entries = new Map<string, Entry>();
	private inFlight = new Map<string, InFlight>();
	private outstanding = new Map<string, {sinceMs: number; count: number}>();
	private flights = new Set<Promise<void>>();
	private probes = 0;
	private timer: NodeJS.Timeout | null = null;
	private confirms = new Map<string, NodeJS.Timeout>();
	private spacings = new Map<NodeJS.Timeout, (elapsed: boolean) => void>();
	private running = false;

	constructor(
		private readonly listServers: () => Array<VoiceServerRecord>,
		private readonly probe: Probe,
		private readonly intervalMs: number,
		private readonly confirmDelayMs: number,
		private readonly sample: Probe | null,
		private readonly now: () => number,
		private readonly onDown: DownListener | null,
		private readonly onUp: DownListener | null,
		private readonly announceDown: FallListener | null = null,
		private readonly bootOf: BootReader | null = null,
	) {}

	get(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): VoiceServerHealthState {
		const entry = this.entries.get(key(server));
		return entry ? {status: entry.status, checkedAt: entry.checkedAt, error: entry.error} : UNKNOWN;
	}

	unplaceable(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): boolean {
		const k = key(server);
		const entry = this.entries.get(k);
		if (entry === undefined || entry.status === 'unknown') return this.unanswered(k, entry);
		return entry.status === 'down';
	}

	private unanswered(k: string, entry: Entry | undefined): boolean {
		if (entry !== undefined && entry.failures > 0) return true;
		const outstanding = this.outstanding.get(k);
		return outstanding !== undefined && this.now() - outstanding.sinceMs >= this.confirmDelayMs;
	}

	start(): void {
		if (this.timer || this.intervalMs <= 0) return;
		this.timer = setInterval(() => void this.checkAll(), this.intervalMs);
		this.timer.unref();
		void this.checkAll();
	}

	stop(): void {
		if (this.timer) clearInterval(this.timer);
		this.timer = null;
		for (const confirm of this.confirms.values()) clearTimeout(confirm);
		this.confirms.clear();
		for (const [spacing, release] of this.spacings) {
			clearTimeout(spacing);
			release(false);
		}
		this.spacings.clear();
	}

	async checkAll(): Promise<void> {
		if (this.running) return;
		this.running = true;
		try {
			const servers = this.listServers().filter((server) => server.isActive);
			const live = new Set(servers.map(key));
			for (const k of this.entries.keys()) {
				if (!live.has(k)) this.entries.delete(k);
			}
			await Promise.all(servers.map((server) => this.check(server, 'periodic').promise));
			const dead = servers.filter((server) => isDead(this.entries.get(key(server))));
			if (dead.length > 0)
				tell(
					this.onDown,
					dead.map((server) => server.serverId),
				);
		} finally {
			this.running = false;
		}
	}

	async settled(): Promise<void> {
		while (this.flights.size > 0) {
			await Promise.allSettled([...this.flights]);
		}
	}

	recheck(server: VoiceServerRecord): Promise<void> {
		if (!server.isActive) return Promise.resolve();
		return this.check(server, 'update').promise;
	}

	async confirm(server: VoiceServerRecord, deadlineMs: number): Promise<boolean> {
		if (!server.isActive || this.entries.get(key(server))?.status === 'down') return true;
		return this.reprobe(server, deadlineMs);
	}

	async reprobe(server: VoiceServerRecord, deadlineMs: number): Promise<boolean> {
		if (!server.isActive) return true;
		let timer: NodeJS.Timeout | undefined;
		const deadline = new Promise<boolean>((resolve) => {
			timer = setTimeout(() => resolve(false), deadlineMs);
		});
		try {
			return await Promise.race([this.check(server, 'confirm').recorded.then(() => true), deadline]);
		} finally {
			clearTimeout(timer);
		}
	}

	markStopping(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): void {
		const k = key(server);
		const previous = this.entries.get(k);
		const nowMs = this.now();
		this.entries.set(k, {
			status: 'down',
			checkedAt: new Date(nowMs),
			error: STOPPING_ERROR,
			failures: Math.max(previous?.failures ?? 0, FAILURES_BEFORE_DOWN),
			stoppingSinceMs: nowMs,
			stoppingBootId: this.bootOf?.(server) ?? previous?.stoppingBootId ?? null,
			probe: previous?.probe ?? 0,
		});
		if (previous?.status !== 'down') {
			Logger.info({regionId: server.regionId, serverId: server.serverId}, 'Voice server is stopping');
		}
	}

	markReady(server: VoiceServerRecord): Promise<void> {
		const entry = this.entries.get(key(server));
		if (entry !== undefined) {
			entry.stoppingSinceMs = null;
			entry.stoppingBootId = null;
		}
		if (!server.isActive) return Promise.resolve();
		return this.check(server, 'ready').promise;
	}

	private check(server: VoiceServerRecord, reason: CheckReason): InFlight {
		const k = key(server);
		const current = this.inFlight.get(k);
		const overtaken = current !== undefined && overtakes(current, reason);
		if (current !== undefined && !overtaken && joins(current, reason)) {
			if (reason === 'confirm') current.confirming = true;
			return current;
		}
		const behind = current === undefined || overtaken ? null : current;
		let markRecorded = () => {};
		const recorded = new Promise<void>((resolve) => {
			markRecorded = resolve;
		});
		const flight: InFlight = {
			reason,
			confirming: reason === 'confirm',
			started: false,
			behind,
			recorded,
			promise: (behind?.promise ?? Promise.resolve())
				.then(() => {
					flight.started = true;
					flight.behind = null;
					return this.probeAndRecord(server, flight, markRecorded);
				})
				.catch((error: unknown) => {
					Logger.error(
						{regionId: server.regionId, serverId: server.serverId, error},
						'Voice server health check failed',
					);
				})
				.finally(() => {
					markRecorded();
					if (this.inFlight.get(k) === flight) this.inFlight.delete(k);
					this.flights.delete(flight.promise);
				}),
		};
		this.inFlight.set(k, flight);
		this.flights.add(flight.promise);
		return flight;
	}

	private spaced(): Promise<boolean> {
		if (this.confirmDelayMs <= 0) return Promise.resolve(true);
		return new Promise<boolean>((resolve) => {
			const spacing = setTimeout(() => {
				this.spacings.delete(spacing);
				resolve(true);
			}, this.confirmDelayMs);
			spacing.unref();
			this.spacings.set(spacing, resolve);
		});
	}

	private confirmLater(server: VoiceServerRecord): void {
		if (this.timer === null || this.confirmDelayMs <= 0) return;
		const k = key(server);
		const confirm = setTimeout(() => {
			if (this.confirms.get(k) !== confirm) return;
			this.confirms.delete(k);
			void this.check(server, 'update').promise;
		}, this.confirmDelayMs);
		confirm.unref();
		this.confirms.set(k, confirm);
	}

	private async restarted(server: VoiceServerRecord, stopping: Entry): Promise<boolean> {
		if (this.bootOf === null || stopping.stoppingBootId === null) return false;
		await this.sample?.(server);
		const bootId = this.bootOf(server);
		return bootId !== null && bootId !== stopping.stoppingBootId && this.entries.get(key(server)) === stopping;
	}

	private async probeOnce(k: string, server: VoiceServerRecord): Promise<void> {
		const outstanding = this.outstanding.get(k) ?? {sinceMs: this.now(), count: 0};
		outstanding.count += 1;
		this.outstanding.set(k, outstanding);
		try {
			await this.probe(server);
		} finally {
			outstanding.count -= 1;
			if (outstanding.count === 0 && this.outstanding.get(k) === outstanding) this.outstanding.delete(k);
		}
	}

	private async probeAndRecord(server: VoiceServerRecord, flight: InFlight, recorded: () => void): Promise<void> {
		const k = key(server);
		const pending = this.confirms.get(k);
		if (pending !== undefined) clearTimeout(pending);
		this.confirms.delete(k);
		const checkedAt = new Date(this.now());
		this.probes += 1;
		const probe = this.probes;
		try {
			await this.probeOnce(k, server);
		} catch (error) {
			const previous = this.entries.get(k) ?? {
				...UNKNOWN,
				failures: 0,
				stoppingSinceMs: null,
				stoppingBootId: null,
				probe: 0,
			};
			if (previous.probe > probe) return;
			const message = error instanceof Error ? error.message : 'probe failed';
			if (error instanceof VoiceEndpointError && error.reason === 'private') {
				this.entries.set(k, {
					status: 'unknown',
					checkedAt,
					error: message,
					failures: 0,
					stoppingSinceMs: null,
					stoppingBootId: null,
					probe,
				});
				return;
			}
			const failures = flight.confirming
				? Math.max(previous.failures + 1, FAILURES_BEFORE_DOWN)
				: previous.failures + 1;
			const status = failures >= FAILURES_BEFORE_DOWN ? 'down' : previous.status;
			if (status === 'down' && previous.status !== 'down') {
				Logger.warn({regionId: server.regionId, serverId: server.serverId, error: message}, 'Voice server is down');
			}
			const wasDead = isDead(previous);
			this.entries.set(k, {
				status,
				checkedAt,
				error: message,
				failures,
				stoppingSinceMs: null,
				stoppingBootId: null,
				probe,
			});
			if (status === 'down' && !wasDead) {
				tell(this.onDown, [server.serverId]);
				if (previous.status !== 'down') tell(this.announceDown, server);
			}
			if (status === 'down') return;
			if (previous.status !== 'unknown') return this.confirmLater(server);
			recorded();
			if (await this.spaced()) return this.probeAndRecord(server, flight, recorded);
			return;
		}
		const previous = this.entries.get(k);
		if (previous !== undefined && previous.probe > probe) return;
		const held = previous?.stoppingSinceMs != null && checkedAt.getTime() - previous.stoppingSinceMs < STOPPING_HOLD_MS;
		if (held && !(await this.restarted(server, previous))) return;
		this.entries.set(k, {
			status: 'up',
			checkedAt,
			error: null,
			failures: 0,
			stoppingSinceMs: null,
			stoppingBootId: null,
			probe,
		});
		recorded();
		if (isDead(previous)) tell(this.onUp, [server.serverId]);
		if (!held) await this.sample?.(server);
	}
}

class LiveKitHealthMonitor {
	private entries = new Map<string, Entry>();
	private timer: NodeJS.Timeout | null = null;
	private running = false;
	private pass: Promise<void> | null = null;

	constructor(
		private readonly listServers: () => Array<VoiceServerRecord>,
		private readonly probe: Probe,
		private readonly intervalMs: number,
	) {}

	get(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): VoiceServerHealthState {
		const entry = this.entries.get(key(server));
		return entry ? {status: entry.status, checkedAt: entry.checkedAt, error: entry.error} : UNKNOWN;
	}

	unplaceable(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): boolean {
		return this.get(server).status === 'down';
	}

	start(): void {
		if (this.timer || this.intervalMs <= 0) return;
		this.timer = setInterval(() => void this.checkAll(), this.intervalMs);
		this.timer.unref();
		void this.checkAll();
	}

	stop(): void {
		if (this.timer) clearInterval(this.timer);
		this.timer = null;
	}

	async checkAll(): Promise<void> {
		if (this.running) return;
		this.running = true;
		const pass = this.runPass();
		this.pass = pass;
		try {
			await pass;
		} finally {
			this.running = false;
			if (this.pass === pass) this.pass = null;
		}
	}

	async settled(): Promise<void> {
		await this.pass;
	}

	async reprobe(server: VoiceServerRecord): Promise<boolean> {
		if (server.isActive) await this.check(server);
		return true;
	}

	private async runPass(): Promise<void> {
		const servers = this.listServers().filter((server) => server.isActive);
		const live = new Set(servers.map(key));
		for (const k of this.entries.keys()) {
			if (!live.has(k)) this.entries.delete(k);
		}
		await Promise.all(servers.map((server) => this.check(server)));
	}

	private async check(server: VoiceServerRecord): Promise<void> {
		const k = key(server);
		const previous = this.entries.get(k) ?? {
			...UNKNOWN,
			failures: 0,
			stoppingSinceMs: null,
			stoppingBootId: null,
			probe: 0,
		};
		const checkedAt = new Date();
		const settledFields = {stoppingSinceMs: null, stoppingBootId: null, probe: 0};
		try {
			await this.probe(server);
			this.entries.set(k, {status: 'up', checkedAt, error: null, failures: 0, ...settledFields});
		} catch (error) {
			const message = error instanceof Error ? error.message : 'probe failed';
			if (error instanceof VoiceEndpointError && error.reason === 'private') {
				this.entries.set(k, {status: 'unknown', checkedAt, error: message, failures: 0, ...settledFields});
				return;
			}
			const failures = previous.failures + 1;
			const status = failures >= FAILURES_BEFORE_DOWN ? 'down' : previous.status;
			if (status === 'down' && previous.status !== 'down') {
				Logger.warn({regionId: server.regionId, serverId: server.serverId, error: message}, 'Voice server is down');
			}
			this.entries.set(k, {status, checkedAt, error: message, failures, ...settledFields});
		}
	}
}

type BackendHealthTopology = Pick<
	VoiceTopology,
	'getAllRegions' | 'getServersForRegion' | 'getFluxerVoiceServer' | 'listFluxerVoiceServers' | 'onServerMessage'
>;

export class VoiceBackendHealthSource implements VoiceServerHealthSource {
	private readonly liveKit: LiveKitHealthMonitor;
	private readonly fluxerVoice: VoiceServerHealthMonitor;
	private unsubscribe: (() => void) | null = null;

	constructor(
		private readonly topology: BackendHealthTopology,
		{
			probe = probeVoiceServer,
			intervalMs,
			confirmDelayMs = CONFIRM_DELAY_MS,
			sampleFluxerVoice,
			fluxerVoiceBoot,
			onDown,
			onUp,
			announceDown,
			now = Date.now,
		}: VoiceBackendHealthOptions = {},
	) {
		this.liveKit = new LiveKitHealthMonitor(
			() => topology.getAllRegions().flatMap((region) => topology.getServersForRegion(region.id)),
			probe,
			intervalMs ?? Config.voice.healthIntervalMs,
		);
		this.fluxerVoice = new VoiceServerHealthMonitor(
			() => topology.listFluxerVoiceServers(),
			probe,
			intervalMs ?? Math.min(Config.voice.healthIntervalMs, FLUXER_VOICE_NODE_HEALTH_INTERVAL_MS),
			confirmDelayMs,
			sampleFluxerVoice ?? null,
			now,
			onDown ?? null,
			onUp ?? null,
			announceDown ?? null,
			fluxerVoiceBoot ?? null,
		);
	}

	private isLiveKit(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): boolean {
		return this.topology.getFluxerVoiceServer(server.regionId, server.serverId) === null;
	}

	get(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): VoiceServerHealthState {
		return this.isLiveKit(server) ? this.liveKit.get(server) : this.fluxerVoice.get(server);
	}

	unplaceable(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): boolean {
		return this.isLiveKit(server) ? this.liveKit.unplaceable(server) : this.fluxerVoice.unplaceable(server);
	}

	start(): void {
		this.unsubscribe ??= this.topology.onServerMessage((message) => void this.onServerMessage(message));
		this.liveKit.start();
		this.fluxerVoice.start();
	}

	stop(): void {
		this.unsubscribe?.();
		this.unsubscribe = null;
		this.liveKit.stop();
		this.fluxerVoice.stop();
	}

	async checkAll(): Promise<void> {
		await Promise.all([this.liveKit.checkAll(), this.fluxerVoice.checkAll()]);
	}

	async settled(): Promise<void> {
		await Promise.all([this.liveKit.settled(), this.fluxerVoice.settled()]);
	}

	markStopping(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): void {
		this.fluxerVoice.markStopping(server);
	}

	confirm(server: VoiceServerRecord, deadlineMs: number): Promise<boolean> {
		if (this.isLiveKit(server)) return Promise.resolve(true);
		return this.fluxerVoice.confirm(server, deadlineMs);
	}

	reprobe(server: VoiceServerRecord, deadlineMs: number): Promise<boolean> {
		if (this.isLiveKit(server)) return this.liveKit.reprobe(server);
		return this.fluxerVoice.reprobe(server, deadlineMs);
	}

	async onServerMessage(message: VoiceServerConfigurationMessage): Promise<void> {
		if (message.type !== 'server_updated') return;
		const server = this.topology.getFluxerVoiceServer(message.regionId, message.serverId);
		if (server === null) return;
		if (message.node === 'stopping') {
			this.markStopping(server);
			return;
		}
		if (message.node === 'ready') {
			await this.fluxerVoice.markReady(server);
			return;
		}
		if (message.node === 'down') {
			await this.fluxerVoice.confirm(server, PROBE_TIMEOUT_MS);
			return;
		}
		await this.fluxerVoice.recheck(server);
	}
}

export function toHealthResponse(state: VoiceServerHealthState): {
	status: VoiceServerHealthStatus;
	checked_at: string | null;
	error: string | null;
} {
	return {status: state.status, checked_at: state.checkedAt?.toISOString() ?? null, error: state.error};
}

export function healthOf(
	source: VoiceServerHealthSource | null,
	server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>,
): VoiceServerHealthState {
	return source?.get(server) ?? UNKNOWN;
}

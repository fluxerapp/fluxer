// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type NativeScreenHandOver,
	type NativeScreenShare,
	nativeScreenShareOf,
	nativeScreenShareOfAudio,
} from '../media/NativeScreenShare';
import type {FluxerVoiceGatewayReach} from './FluxerVoiceGatewayWrites';

export const FLUXER_VOICE_REJOIN_WINDOW_MS = 30_000;
export const FLUXER_VOICE_REJOIN_FIRST_DELAY_MS = 1_000;
export const FLUXER_VOICE_REJOIN_MAX_DELAY_MS = 8_000;
export const FLUXER_VOICE_REJOIN_KEEP_WAIT_MS = 4_000;
export const FLUXER_VOICE_REJOIN_LATE_GRANT_MS = 60_000;
export const FLUXER_VOICE_REJOIN_GATEWAY_PROBE_MS = 1_000;
export const FLUXER_VOICE_REJOIN_API_ANSWERING_SPREAD_MS = 200;

const API_AWAY_REFUSAL = 'VOICE_TOKEN_FAILED';
const RETRIED_REJOIN_REFUSALS: ReadonlySet<string> = new Set(['VOICE_ENGINE_UNAVAILABLE', API_AWAY_REFUSAL]);
const KEPT_ID_REFUSALS: ReadonlySet<string> = new Set(['VOICE_CONNECTION_NOT_FOUND', 'VOICE_PENDING_EXPIRED']);

export type FluxerVoiceRejoinStep =
	| {readonly type: 'retry'; readonly delayMs: number}
	| {readonly type: 'giveUp'; readonly releaseConnectionIds: ReadonlyArray<string>};

export interface FluxerVoiceRejoinConnection {
	readonly connected: boolean;
	readonly connecting: boolean;
	readonly guildId: string | null;
	readonly channelId: string | null;
}

export interface FluxerVoiceServerUpdateTarget {
	readonly connectionId: string;
	readonly guildId: string | null;
	readonly channelId: string | null;
}

export type FluxerVoiceRejoinOccupancy = (
	guildId: string | null,
	channelId: string,
	connectionIds: ReadonlyArray<string>,
) => boolean;

export interface FluxerVoiceLostSession {
	readonly guildId: string | null;
	readonly channelId: string;
	readonly connectionId: string | null;
	readonly serverLost: boolean;
	readonly camera: boolean;
}

interface HeldScreen {
	release(): void;
}

interface FluxerVoiceRejoinScreenTracks {
	readonly videoTrack: MediaStreamTrack;
	readonly audioTrack?: MediaStreamTrack;
}

export interface FluxerVoiceHeldScreen<Snapshot extends FluxerVoiceRejoinScreenTracks> extends HeldScreen {
	readonly snapshot: Snapshot;
}

export function holdFluxerVoiceRejoinScreen<Snapshot extends FluxerVoiceRejoinScreenTracks>(
	live: Snapshot | null,
): FluxerVoiceHeldScreen<Snapshot> | null {
	if (live === null) return null;
	const share = nativeScreenShareOf(live.videoTrack);
	if (share !== null) return handOverNativeScreen(live, share);
	const snapshot: Snapshot = {
		...live,
		videoTrack: live.videoTrack.clone(),
		...(live.audioTrack ? {audioTrack: live.audioTrack.clone()} : {}),
	};
	return {
		snapshot,
		release: () => {
			snapshot.videoTrack.stop();
			snapshot.audioTrack?.stop();
		},
	};
}

function handOverNativeScreen<Snapshot extends FluxerVoiceRejoinScreenTracks>(
	live: Snapshot,
	share: NativeScreenShare,
): FluxerVoiceHeldScreen<Snapshot> | null {
	const nativeAudio = live.audioTrack !== undefined && nativeScreenShareOfAudio(live.audioTrack) === share;
	let handOver: NativeScreenHandOver | null;
	try {
		handOver = share.handOver();
	} catch {
		return null;
	}
	if (handOver === null) return null;
	const audioTrack = nativeAudio ? handOver.audioTrack : (live.audioTrack?.clone() ?? null);
	const {audioTrack: _liveAudio, ...rest} = live;
	const snapshot = {
		...rest,
		videoTrack: handOver.videoTrack,
		...(audioTrack === null ? {} : {audioTrack}),
	} as Snapshot;
	return {
		snapshot,
		release: () => {
			snapshot.audioTrack?.stop();
			snapshot.videoTrack.stop();
		},
	};
}

export class FluxerVoiceRejoin<Screen extends HeldScreen = HeldScreen> {
	readonly guildId: string | null;
	readonly channelId: string;
	private refusals = 0;
	private apiAwaitedRetryAtMs: number | null = null;
	private wokenByApi = false;
	private camera: boolean;
	private screen: Screen | null = null;
	private kept: string | null = null;
	private abandoned: string | null = null;
	private readonly stale: Array<string> = [];

	constructor(
		lost: FluxerVoiceLostSession,
		private readonly startedAtMs: number,
		private readonly random: () => number = Math.random,
		private readonly occupied: FluxerVoiceRejoinOccupancy = () => false,
	) {
		this.guildId = lost.guildId;
		this.channelId = lost.channelId;
		this.camera = lost.camera;
		this.lose(lost.connectionId, lost.serverLost);
	}

	get keptConnectionId(): string | null {
		return this.kept;
	}

	get staleConnectionIds(): ReadonlyArray<string> {
		return this.stale;
	}

	get heldConnectionIds(): ReadonlyArray<string> {
		return this.held();
	}

	takeCamera(cameraOn: boolean): boolean {
		const restore = this.camera && !cameraOn;
		this.camera = false;
		return restore;
	}

	holdScreen(screen: Screen | null): void {
		if (screen === null || screen === this.screen) return;
		this.screen?.release();
		this.screen = screen;
	}

	takeScreen(): Screen | null {
		const held = this.screen;
		this.screen = null;
		return held;
	}

	end(): void {
		this.takeScreen()?.release();
	}

	targets(guildId: string | null, channelId: string): boolean {
		return this.guildId === guildId && this.channelId === channelId;
	}

	retryIsDue(connection: Omit<FluxerVoiceRejoinConnection, 'guildId'>): boolean {
		return !connection.connected && !connection.connecting && connection.channelId === null;
	}

	onRefused(code: string, nowMs: number): FluxerVoiceRejoinStep | null {
		const kept = this.onKeptRefused(code, nowMs);
		if (kept !== null) return kept;
		if (!RETRIED_REJOIN_REFUSALS.has(code)) return null;
		const awaitingApi = code === API_AWAY_REFUSAL && !this.wokenByApi;
		const step = this.backOff(nowMs);
		this.apiAwaitedRetryAtMs = awaitingApi && step.type === 'retry' ? nowMs + step.delayMs : null;
		return step;
	}

	onApiAnswering(nowMs: number): FluxerVoiceRejoinStep | null {
		const retryAtMs = this.apiAwaitedRetryAtMs;
		if (retryAtMs === null) return null;
		const delayMs = Math.round(FLUXER_VOICE_REJOIN_API_ANSWERING_SPREAD_MS * this.random());
		if (this.pastWindow(nowMs + delayMs) && nowMs < retryAtMs && !this.pastWindow(retryAtMs)) return null;
		this.wokenByApi = true;
		return this.within(nowMs, delayMs);
	}

	onKeptRefused(code: string, nowMs: number): FluxerVoiceRejoinStep | null {
		if (this.kept === null || !KEPT_ID_REFUSALS.has(code)) return null;
		this.abandonKept();
		return this.within(nowMs, 0);
	}

	onKeptUnanswered(connectionId: string, nowMs: number): FluxerVoiceRejoinStep | null {
		if (this.kept !== connectionId) return null;
		this.abandonKept();
		return this.within(nowMs, 0);
	}

	onFreshUnanswered(nowMs: number): FluxerVoiceRejoinStep {
		return this.backOff(nowMs);
	}

	onAskInFlight(nowMs: number): FluxerVoiceRejoinStep {
		return this.within(nowMs, 0);
	}

	onAskDropped(nowMs: number): FluxerVoiceRejoinStep {
		return this.backOff(nowMs);
	}

	reclaims(connectionId: string): boolean {
		return this.kept === null && this.abandoned === connectionId;
	}

	holds(connectionId: string): boolean {
		return this.kept === connectionId || this.stale.includes(connectionId);
	}

	reclaim(connectionId: string): void {
		if (!this.reclaims(connectionId)) return;
		this.stale.splice(this.stale.indexOf(connectionId), 1);
		this.kept = connectionId;
		this.abandoned = null;
	}

	private backOff(nowMs: number): FluxerVoiceRejoinStep {
		this.wokenByApi = false;
		const baseMs = Math.min(FLUXER_VOICE_REJOIN_FIRST_DELAY_MS * 2 ** this.refusals, FLUXER_VOICE_REJOIN_MAX_DELAY_MS);
		this.refusals += 1;
		return this.within(nowMs, Math.round(baseMs + (baseMs / 4) * this.random()));
	}

	private pastWindow(atMs: number): boolean {
		return atMs > this.startedAtMs + FLUXER_VOICE_REJOIN_WINDOW_MS;
	}

	private within(nowMs: number, delayMs: number): FluxerVoiceRejoinStep {
		this.apiAwaitedRetryAtMs = null;
		if (this.pastWindow(nowMs + delayMs) && !this.occupied(this.guildId, this.channelId, this.held())) {
			return {type: 'giveUp', releaseConnectionIds: this.held()};
		}
		return {type: 'retry', delayMs};
	}

	releaseOnConnect(connectionId: string | null): ReadonlyArray<string> {
		const released = this.held().filter((held) => held !== connectionId);
		this.kept = null;
		this.abandoned = null;
		this.stale.length = 0;
		return released;
	}

	onSessionLost(connectionId: string | null, serverLost: boolean, nowMs: number): FluxerVoiceRejoinStep {
		this.lose(connectionId, serverLost);
		return this.backOff(nowMs);
	}

	private lose(connectionId: string | null, serverLost: boolean): void {
		if (connectionId === null) return;
		if (connectionId === this.kept) {
			if (!serverLost) this.abandonKept();
			return;
		}
		if (serverLost && this.kept === null && !this.stale.includes(connectionId)) {
			this.kept = connectionId;
			return;
		}
		if (!this.stale.includes(connectionId)) this.stale.push(connectionId);
	}

	private abandonKept(): void {
		if (this.kept === null) return;
		this.stale.push(this.kept);
		this.abandoned = this.kept;
		this.kept = null;
	}

	private held(): Array<string> {
		return this.kept === null ? [...this.stale] : [...this.stale, this.kept];
	}
}

export interface FluxerVoiceRejoinTimers {
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
	now(): number;
}

export type FluxerVoiceRejoinAskOutcome =
	| {readonly type: 'written'; readonly write: number}
	| {readonly type: 'dropped'}
	| {readonly type: 'joined'};

export type FluxerVoiceRejoinAskSettled = (outcome: FluxerVoiceRejoinAskOutcome) => void;

export interface FluxerVoiceRejoinPorts {
	connect(
		guildId: string | null,
		channelId: string,
		connectionId: string | null,
		settled: FluxerVoiceRejoinAskSettled,
		throttled: boolean,
	): void;
	release(guildId: string | null, connectionId: string): void;
	abort(): void;
	answered(): boolean;
	attempting(): boolean;
	attemptConnectionId(): string | null;
	gatewayReached(write: number): FluxerVoiceGatewayReach;
	probeGateway(): void;
	changed(): void;
	readonly occupies: FluxerVoiceRejoinOccupancy;
	readonly listens: FluxerVoiceRejoinOccupancy;
	readonly timers: FluxerVoiceRejoinTimers;
}

class FluxerVoiceRejoinAsks {
	private kept = 0;
	private fresh = false;
	private last: 'kept' | 'fresh' | null = null;

	ask(keptConnectionId: string | null): void {
		if (keptConnectionId === null) {
			this.fresh = true;
			this.last = 'fresh';
			return;
		}
		this.kept += 1;
		this.last = 'kept';
	}

	dropped(keptConnectionId: string | null): void {
		if (keptConnectionId === null) this.fresh = false;
		else this.kept = Math.max(this.kept - 1, 0);
	}

	refused(code: string): void {
		if (KEPT_ID_REFUSALS.has(code)) {
			this.kept = Math.max(this.kept - 1, 0);
			return;
		}
		if (!RETRIED_REJOIN_REFUSALS.has(code)) return;
		if (this.last === 'kept') this.kept = Math.max(this.kept - 1, 0);
		if (this.last === 'fresh') this.fresh = false;
	}

	answeredByOwn(known: boolean, seated: boolean): boolean {
		if (known) {
			if (seated) {
				this.kept = 0;
				this.fresh = false;
			} else if (this.kept > 0) this.kept -= 1;
			else this.fresh = false;
			return true;
		}
		return this.answeredByFresh();
	}

	answeredByFresh(): boolean {
		const own = this.fresh;
		this.fresh = false;
		return own;
	}
}

interface FluxerVoiceRejoinAsk {
	outcome: FluxerVoiceRejoinAskOutcome | null;
	reachedAtMs: number | null;
}

const ANSWERED_ASK: FluxerVoiceRejoinAsk = {outcome: {type: 'dropped'}, reachedAtMs: null};

interface FluxerVoiceRejoinLateGrants {
	readonly guildId: string | null;
	readonly channelId: string;
	connectionId: string;
	readonly released: ReadonlyArray<string>;
	readonly asks: FluxerVoiceRejoinAsks;
	readonly untilMs: number;
}

export class FluxerVoiceRejoinDriver<Screen extends HeldScreen = HeldScreen> {
	private rejoin: FluxerVoiceRejoin<Screen> | null = null;
	private attemptTimer: unknown = null;
	private answerTimer: unknown = null;
	private ask: FluxerVoiceRejoinAsk | null = null;
	private late: FluxerVoiceRejoinLateGrants | null = null;
	private asks = new FluxerVoiceRejoinAsks();

	constructor(
		private readonly ports: FluxerVoiceRejoinPorts,
		private readonly random: () => number = Math.random,
	) {}

	get current(): FluxerVoiceRejoin<Screen> | null {
		return this.rejoin;
	}

	ignoresServerUpdate(update: FluxerVoiceServerUpdateTarget): boolean {
		const rejoin = this.rejoin;
		return rejoin === null ? this.screensLateGrant(update) : this.screensRejoinGrant(rejoin, update);
	}

	lost(lost: FluxerVoiceLostSession, screen: Screen | null): FluxerVoiceRejoinStep {
		const {rejoin, step} = continueFluxerVoiceRejoin<Screen>(
			this.rejoin,
			lost,
			this.ports.timers.now(),
			this.random,
			this.ports.occupies,
		);
		if (rejoin !== this.rejoin) {
			this.end();
			this.replace(rejoin);
		}
		rejoin.holdScreen(screen);
		this.run(rejoin, step, () => this.rejoin === rejoin);
		return step;
	}

	refused(code: string, connection: FluxerVoiceRejoinConnection): FluxerVoiceRejoinStep | null {
		const rejoin = this.rejoin;
		if (rejoin === null || connection.connected || connection.channelId === null) return null;
		if (!rejoin.targets(connection.guildId, connection.channelId)) return null;
		this.asks.refused(code);
		const step = rejoin.onRefused(code, this.ports.timers.now());
		if (step === null) return null;
		if (step.type === 'retry') this.abortAsk();
		this.run(rejoin, step, () => this.rejoin === rejoin && rejoin.retryIsDue(connection));
		return step;
	}

	apiAnswering(connection: FluxerVoiceRejoinConnection): FluxerVoiceRejoinStep | null {
		const rejoin = this.rejoin;
		if (rejoin === null || this.attemptTimer === null || !rejoin.retryIsDue(connection)) return null;
		const step = rejoin.onApiAnswering(this.ports.timers.now());
		if (step === null) return null;
		this.run(rejoin, step, () => this.rejoin === rejoin && rejoin.retryIsDue(connection), false);
		return step;
	}

	connected(rejoin: FluxerVoiceRejoin<Screen> | null, connectionId: string | null): void {
		const released = rejoin?.releaseOnConnect(connectionId) ?? [];
		const asks = this.asks;
		this.stop();
		this.late =
			rejoin === null || connectionId === null
				? null
				: {
						guildId: rejoin.guildId,
						channelId: rejoin.channelId,
						connectionId,
						released,
						asks,
						untilMs: this.ports.timers.now() + FLUXER_VOICE_REJOIN_LATE_GRANT_MS,
					};
		for (const stale of released) this.ports.release(rejoin?.guildId ?? null, stale);
	}

	forgetLateGrants(): void {
		this.late = null;
	}

	end(): void {
		this.stop();
		this.late = null;
	}

	leave(leftConnectionId: string | null): void {
		const rejoin = this.rejoin;
		this.end();
		if (rejoin === null) return;
		for (const held of rejoin.heldConnectionIds) {
			if (held !== leftConnectionId) this.ports.release(rejoin.guildId, held);
		}
	}

	private stop(): void {
		this.clearTimers();
		this.rejoin?.end();
		this.asks = new FluxerVoiceRejoinAsks();
		this.replace(null);
	}

	private replace(rejoin: FluxerVoiceRejoin<Screen> | null): void {
		if (rejoin === this.rejoin) return;
		this.rejoin = rejoin;
		this.ports.changed();
	}

	private screensRejoinGrant(rejoin: FluxerVoiceRejoin<Screen>, update: FluxerVoiceServerUpdateTarget): boolean {
		const {connectionId} = update;
		if (rejoin.staleConnectionIds.includes(connectionId)) {
			this.asks.answeredByOwn(true, this.seated(rejoin));
			if (!rejoin.reclaims(connectionId) || this.ports.answered()) return true;
			rejoin.reclaim(connectionId);
			this.answeredBy(rejoin);
			return false;
		}
		if (!rejoin.targets(update.guildId, update.channelId ?? rejoin.channelId)) return false;
		const own = this.asks.answeredByOwn(rejoin.holds(connectionId), this.seated(rejoin));
		if (own && this.releasesLeftover(rejoin.guildId, connectionId, this.ports.attemptConnectionId())) return true;
		this.answeredBy(rejoin);
		return false;
	}

	private seated(rejoin: FluxerVoiceRejoin<Screen>): boolean {
		return this.ports.listens(rejoin.guildId, rejoin.channelId, rejoin.heldConnectionIds);
	}

	private answeredBy(rejoin: FluxerVoiceRejoin<Screen>): void {
		if (this.attemptTimer !== null) this.ports.timers.clearTimeout(this.attemptTimer);
		this.attemptTimer = null;
		if (this.answerTimer === null) this.awaitAnswer(rejoin, rejoin.keptConnectionId, ANSWERED_ASK);
	}

	private screensLateGrant(update: FluxerVoiceServerUpdateTarget): boolean {
		const late = this.late;
		if (late === null) return false;
		if (this.ports.timers.now() >= late.untilMs) {
			this.late = null;
			return false;
		}
		if (late.guildId !== update.guildId || late.channelId !== (update.channelId ?? late.channelId)) return false;
		if (late.released.includes(update.connectionId)) return true;
		if (update.connectionId === late.connectionId) return false;
		if (!late.asks.answeredByFresh()) {
			late.connectionId = update.connectionId;
			return false;
		}
		return this.releasesLeftover(late.guildId, update.connectionId, late.connectionId);
	}

	private releasesLeftover(guildId: string | null, connectionId: string, winner: string | null): boolean {
		if (winner === null || winner === connectionId) return false;
		this.ports.release(guildId, connectionId);
		return true;
	}

	private run(
		rejoin: FluxerVoiceRejoin<Screen>,
		step: FluxerVoiceRejoinStep,
		isDue: () => boolean,
		throttled = true,
	): void {
		if (step.type === 'giveUp') {
			this.end();
			for (const stale of step.releaseConnectionIds) this.ports.release(rejoin.guildId, stale);
			return;
		}
		this.clearTimers();
		this.attemptTimer = this.ports.timers.setTimeout(() => {
			this.attemptTimer = null;
			if (!isDue()) return;
			const kept = rejoin.keptConnectionId;
			this.asks.ask(kept);
			const ask: FluxerVoiceRejoinAsk = {outcome: null, reachedAtMs: null};
			this.ask = ask;
			this.awaitAnswer(rejoin, kept, ask);
			this.ports.connect(
				rejoin.guildId,
				rejoin.channelId,
				kept,
				(outcome) => this.askSettled(rejoin, kept, ask, outcome),
				throttled,
			);
		}, step.delayMs);
	}

	private askSettled(
		rejoin: FluxerVoiceRejoin<Screen>,
		kept: string | null,
		ask: FluxerVoiceRejoinAsk,
		outcome: FluxerVoiceRejoinAskOutcome,
	): void {
		if (this.ask !== ask || this.rejoin !== rejoin || ask.outcome !== null) return;
		ask.outcome = outcome;
		if (this.answerTimer !== null) this.ports.timers.clearTimeout(this.answerTimer);
		this.answerTimer = null;
		if (outcome.type === 'dropped') {
			this.askDropped(rejoin, kept);
			return;
		}
		if (outcome.type === 'written') this.ports.probeGateway();
		this.awaitAnswer(rejoin, kept, ask, FLUXER_VOICE_REJOIN_GATEWAY_PROBE_MS);
	}

	private askDropped(rejoin: FluxerVoiceRejoin<Screen>, kept: string | null): void {
		this.asks.dropped(kept);
		if (this.ports.answered()) {
			this.ask = null;
			this.awaitAnswer(rejoin, rejoin.keptConnectionId, ANSWERED_ASK);
			return;
		}
		const step = rejoin.onAskDropped(this.ports.timers.now());
		if (step.type === 'retry') this.abortAsk();
		this.ask = null;
		this.run(rejoin, step, () => this.rejoin === rejoin);
	}

	private abortAsk(): void {
		if (this.ask?.outcome?.type !== 'joined') this.ports.abort();
	}

	private awaitAnswer(
		rejoin: FluxerVoiceRejoin<Screen>,
		kept: string | null,
		ask: FluxerVoiceRejoinAsk,
		waitMs = FLUXER_VOICE_REJOIN_KEEP_WAIT_MS,
	): void {
		this.answerTimer = this.ports.timers.setTimeout(() => {
			this.answerTimer = null;
			if (this.rejoin !== rejoin || this.ports.answered()) return;
			const now = this.ports.timers.now();
			const dueInMs = this.answerDueInMs(ask, now);
			if (dueInMs === null) {
				this.askDropped(rejoin, kept);
				return;
			}
			if (dueInMs > 0) {
				const step = rejoin.onAskInFlight(now);
				if (step.type === 'giveUp') {
					this.run(rejoin, step, () => this.rejoin === rejoin);
					return;
				}
				if (ask.outcome?.type === 'written' && ask.reachedAtMs === null) this.ports.probeGateway();
				this.awaitAnswer(rejoin, kept, ask, dueInMs);
				return;
			}
			const step = kept === null ? rejoin.onFreshUnanswered(now) : rejoin.onKeptUnanswered(kept, now);
			if (step === null) return;
			if (step.type === 'retry') this.abortAsk();
			this.run(rejoin, step, () => this.rejoin === rejoin);
		}, waitMs);
	}

	private answerDueInMs(ask: FluxerVoiceRejoinAsk, nowMs: number): number | null {
		const outcome = ask.outcome;
		if (outcome === null) return FLUXER_VOICE_REJOIN_GATEWAY_PROBE_MS;
		if (outcome.type === 'joined') return this.ports.attempting() ? FLUXER_VOICE_REJOIN_GATEWAY_PROBE_MS : null;
		if (outcome.type === 'dropped') return 0;
		if (ask.reachedAtMs === null) {
			const reach = this.ports.gatewayReached(outcome.write);
			if (reach.type === 'lost') return null;
			if (reach.type === 'pending') return FLUXER_VOICE_REJOIN_GATEWAY_PROBE_MS;
			ask.reachedAtMs = reach.atMs;
		}
		return ask.reachedAtMs + FLUXER_VOICE_REJOIN_KEEP_WAIT_MS - nowMs;
	}

	private clearTimers(): void {
		if (this.attemptTimer !== null) this.ports.timers.clearTimeout(this.attemptTimer);
		if (this.answerTimer !== null) this.ports.timers.clearTimeout(this.answerTimer);
		this.attemptTimer = null;
		this.answerTimer = null;
		this.ask = null;
	}
}

export function continueFluxerVoiceRejoin<Screen extends HeldScreen>(
	current: FluxerVoiceRejoin<Screen> | null,
	lost: FluxerVoiceLostSession,
	nowMs: number,
	random: () => number = Math.random,
	occupied: FluxerVoiceRejoinOccupancy = () => false,
): {readonly rejoin: FluxerVoiceRejoin<Screen>; readonly step: FluxerVoiceRejoinStep} {
	if (current?.targets(lost.guildId, lost.channelId)) {
		return {rejoin: current, step: current.onSessionLost(lost.connectionId, lost.serverLost, nowMs)};
	}
	return {rejoin: new FluxerVoiceRejoin<Screen>(lost, nowMs, random, occupied), step: {type: 'retry', delayMs: 0}};
}

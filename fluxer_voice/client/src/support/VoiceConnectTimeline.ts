// SPDX-License-Identifier: AGPL-3.0-or-later

export const VoiceConnectStep = Object.freeze({
	RUNTIME_READY: 'runtimeReady',
	PANEL_MOUNTED: 'panelMounted',
	MIC_REQUESTED: 'micRequested',
	OP4_SENT: 'op4Sent',
	VOICE_SERVER_UPDATE: 'voiceServerUpdate',
	CLIENT_LOADED: 'clientLoaded',
	CODECS_READY: 'codecsReady',
	ENGINE_SELECTED: 'engineSelected',
	NATIVE_HOST_PORT: 'nativeHostPort',
	NATIVE_HOST_READY: 'nativeHostReady',
	NATIVE_HOST_OPEN: 'nativeHostOpen',
	ROOM_CREATED: 'roomCreated',
	ROOM_CONNECTED: 'roomConnected',
	MIC_TRACK_READY: 'micTrackReady',
	MIC_EARLY_TAKEN: 'micEarlyTaken',
} as const);

export type VoiceConnectStep = (typeof VoiceConnectStep)[keyof typeof VoiceConnectStep];

export const VOICE_CONNECT_TIMELINE_STEPS_MAX = 32;
export const VOICE_CONNECT_TIMELINE_RECONNECTS_MAX = 4;

export interface VoiceConnectTimelineStep {
	readonly step: string;
	readonly atMs: number;
}

export interface VoiceConnectTimelineReconnect {
	readonly index: number;
	readonly atMs: number;
	readonly dialFamily: string | null;
	readonly steps: ReadonlyArray<VoiceConnectTimelineStep>;
}

export interface VoiceConnectTimelineSnapshot {
	readonly startedAt: string;
	readonly mediaWorker: string | null;
	readonly nativeHost: string | null;
	readonly dialFamily: string | null;
	readonly steps: ReadonlyArray<VoiceConnectTimelineStep>;
	readonly handshakes: number;
	readonly reconnects: ReadonlyArray<VoiceConnectTimelineReconnect>;
}

export interface VoiceConnectClock {
	readonly now: () => number;
	readonly wallNow: () => number;
}

const browserClock: VoiceConnectClock = {
	now: () => performance.now(),
	wallNow: () => Date.now(),
};

interface Segment {
	readonly origin: number;
	readonly steps: Array<VoiceConnectTimelineStep>;
	dialFamily: string | null;
}

interface Reconnect extends Segment {
	readonly index: number;
	readonly atMs: number;
}

interface Attempt extends Segment {
	readonly startedAt: string;
	readonly reconnects: Array<Reconnect>;
	mediaWorker: string | null;
	nativeHost: string | null;
	handshakes: number;
}

function elapsedMs(origin: number, now: number): number {
	return Math.max(0, Math.round((now - origin) * 10) / 10);
}

function record(segment: Segment, step: string, now: number): void {
	if (segment.steps.length >= VOICE_CONNECT_TIMELINE_STEPS_MAX) return;
	if (segment.steps.some((recorded) => recorded.step === step)) return;
	segment.steps.push({step, atMs: elapsedMs(segment.origin, now)});
}

export class VoiceConnectTimeline {
	private attempt: Attempt | null = null;

	constructor(private readonly clock: VoiceConnectClock = browserClock) {}

	begin(): void {
		this.attempt = {
			origin: this.clock.now(),
			startedAt: new Date(this.clock.wallNow()).toISOString(),
			steps: [],
			reconnects: [],
			mediaWorker: null,
			nativeHost: null,
			dialFamily: null,
			handshakes: 0,
		};
	}

	mark(step: string): void {
		if (this.attempt !== null) record(this.attempt, step, this.clock.now());
	}

	beginHandshake(): void {
		const attempt = this.attempt;
		if (attempt === null) return;
		attempt.handshakes += 1;
		if (attempt.handshakes === 1) return;
		const now = this.clock.now();
		attempt.reconnects.push({
			index: attempt.handshakes - 1,
			atMs: elapsedMs(attempt.origin, now),
			origin: now,
			steps: [],
			dialFamily: null,
		});
		if (attempt.reconnects.length > VOICE_CONNECT_TIMELINE_RECONNECTS_MAX) attempt.reconnects.shift();
	}

	markHandshake(step: string): void {
		const segment = this.handshakeSegment();
		if (segment !== null) record(segment, step, this.clock.now());
	}

	noteMediaWorker(state: string): void {
		if (this.attempt !== null && this.attempt.mediaWorker === null) this.attempt.mediaWorker = state;
	}

	noteNativeHost(origin: string): void {
		if (this.attempt !== null && this.attempt.nativeHost === null) this.attempt.nativeHost = origin;
	}

	noteDialFamily(family: string): void {
		const segment = this.handshakeSegment();
		if (segment !== null && segment.dialFamily === null) segment.dialFamily = family;
	}

	atMs(step: string): number | null {
		return this.attempt?.steps.find((recorded) => recorded.step === step)?.atMs ?? null;
	}

	snapshot(): VoiceConnectTimelineSnapshot | null {
		const attempt = this.attempt;
		if (attempt === null) return null;
		return {
			startedAt: attempt.startedAt,
			mediaWorker: attempt.mediaWorker,
			nativeHost: attempt.nativeHost,
			dialFamily: attempt.dialFamily,
			steps: [...attempt.steps],
			handshakes: attempt.handshakes,
			reconnects: attempt.reconnects.map((reconnect) => ({
				index: reconnect.index,
				atMs: reconnect.atMs,
				dialFamily: reconnect.dialFamily,
				steps: [...reconnect.steps],
			})),
		};
	}

	private handshakeSegment(): Segment | null {
		const attempt = this.attempt;
		if (attempt === null) return null;
		return attempt.handshakes > 1 ? (attempt.reconnects.at(-1) ?? null) : attempt;
	}
}

export const voiceConnectTimeline = new VoiceConnectTimeline();

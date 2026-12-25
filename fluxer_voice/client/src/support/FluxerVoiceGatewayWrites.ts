// SPDX-License-Identifier: AGPL-3.0-or-later

export const FLUXER_VOICE_GATEWAY_VOICE_OPS_WINDOW_MS = 1_000;
export const FLUXER_VOICE_GATEWAY_VOICE_OPS_DRAIN_MS = 500;
export const FLUXER_VOICE_GATEWAY_ACK_FALLBACK_MS = 5_000;

const KEPT_WRITES = 256;

export type FluxerVoiceGatewayReach =
	| {readonly type: 'reached'; readonly atMs: number}
	| {readonly type: 'pending'}
	| {readonly type: 'lost'};

interface HeartbeatWrite {
	readonly kind: 'heartbeat';
	readonly write: number;
	readonly atMs: number;
	readonly proves: boolean;
	ackedAtMs: number | null;
}

interface VoiceOpWrite {
	readonly kind: 'voiceOp';
	readonly write: number;
}

type GatewayWrite = HeartbeatWrite | VoiceOpWrite;

const PENDING: FluxerVoiceGatewayReach = {type: 'pending'};
const LOST: FluxerVoiceGatewayReach = {type: 'lost'};

let lastWrite = 0;

export class FluxerVoiceGatewayWrites {
	private writes: Array<GatewayWrite> = [];
	private unacked: Array<HeartbeatWrite> = [];

	heartbeat(atMs: number): void {
		const heartbeat: HeartbeatWrite = {
			kind: 'heartbeat',
			write: ++lastWrite,
			atMs,
			proves: this.unacked.length === 0,
			ackedAtMs: null,
		};
		this.unacked.push(heartbeat);
		this.keep(heartbeat);
	}

	voiceOp(): number {
		const voiceOp: VoiceOpWrite = {kind: 'voiceOp', write: ++lastWrite};
		this.keep(voiceOp);
		return voiceOp.write;
	}

	acked(atMs: number): void {
		const heartbeat = this.unacked.shift();
		if (heartbeat !== undefined) heartbeat.ackedAtMs = atMs;
	}

	reset(): void {
		this.writes = [];
		this.unacked = [];
	}

	reached(write: number): FluxerVoiceGatewayReach {
		const index = this.writes.findIndex((entry) => entry.kind === 'voiceOp' && entry.write === write);
		if (index < 0) return LOST;
		const admittedBy = this.admittedBy(index);
		if (admittedBy === null) return PENDING;
		for (let next = index + 1; next < this.writes.length; next += 1) {
			const heartbeat = this.writes[next];
			if (heartbeat?.kind !== 'heartbeat' || heartbeat.atMs < admittedBy) continue;
			if (heartbeat.ackedAtMs === null) return PENDING;
			if (heartbeat.proves && heartbeat.ackedAtMs - heartbeat.atMs < FLUXER_VOICE_GATEWAY_ACK_FALLBACK_MS) {
				return {type: 'reached', atMs: heartbeat.ackedAtMs};
			}
		}
		return PENDING;
	}

	private admittedBy(index: number): number | null {
		let previous = Number.NEGATIVE_INFINITY;
		let beforePrevious = Number.NEGATIVE_INFINITY;
		for (let at = 0; at < index; at += 1) {
			if (this.writes[at]?.kind !== 'voiceOp') continue;
			const arrivedBy = this.firstAckAfter(at);
			if (arrivedBy === null) return null;
			const admitted = Math.max(arrivedBy, queuedAdmissionBy(previous, beforePrevious));
			beforePrevious = previous;
			previous = admitted;
		}
		return queuedAdmissionBy(previous, beforePrevious);
	}

	private firstAckAfter(index: number): number | null {
		for (let next = index + 1; next < this.writes.length; next += 1) {
			const entry = this.writes[next];
			if (entry?.kind === 'heartbeat' && entry.ackedAtMs !== null) return entry.ackedAtMs;
		}
		return null;
	}

	private keep(entry: GatewayWrite): void {
		this.writes.push(entry);
		if (this.writes.length > KEPT_WRITES) this.writes.shift();
	}
}

function queuedAdmissionBy(previous: number, beforePrevious: number): number {
	return (
		Math.max(previous, beforePrevious + FLUXER_VOICE_GATEWAY_VOICE_OPS_WINDOW_MS) +
		FLUXER_VOICE_GATEWAY_VOICE_OPS_DRAIN_MS
	);
}

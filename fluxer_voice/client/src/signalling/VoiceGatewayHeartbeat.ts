// SPDX-License-Identifier: AGPL-3.0-or-later

import {requireVoiceGatewayHeartbeatIntervalMs} from '../protocol/VoiceGatewayHeartbeatContract';
import type {HeartbeatPayload} from '../protocol/VoiceProtocol';
import type {VoiceClientLogger} from './VoiceClientLogger';
import type {VoiceTimers} from './VoiceGatewaySocketContracts';
import {isRecord} from './VoiceWireValidation';

export const VoiceHeartbeatAckDisposition = Object.freeze({
	ACCEPTED: 'accepted',
	INVALID: 'invalid',
	NONCE_MISMATCH: 'nonce-mismatch',
} as const);

export type VoiceHeartbeatAckDisposition =
	(typeof VoiceHeartbeatAckDisposition)[keyof typeof VoiceHeartbeatAckDisposition];

export interface VoiceHeartbeatAckResult {
	readonly disposition: VoiceHeartbeatAckDisposition;
	readonly nonceValue: unknown;
}

interface VoiceGatewayHeartbeatOptions {
	readonly timers: VoiceTimers;
	readonly logger: VoiceClientLogger;
	readonly maximumResumeAgeMs: number;
	readonly missedHeartbeatLimit: number;
	readonly readSequence: () => number;
	readonly sendHeartbeat: (payload: HeartbeatPayload) => boolean;
	readonly onTimeout: () => void;
	readonly onPing: (RTTMs: number) => void;
}

export class VoiceGatewayHeartbeat {
	private readonly timers: VoiceTimers;
	private readonly logger: VoiceClientLogger;
	private readonly maximumResumeAgeMs: number;
	private readonly missedHeartbeatLimit: number;
	private readonly readSequence: () => number;
	private readonly sendPayload: (payload: HeartbeatPayload) => boolean;
	private readonly onTimeout: () => void;
	private readonly onPing: (RTTMs: number) => void;
	private intervalMs = 0;
	private intervalHandle: number | null = null;
	private missedHeartbeats = 0;
	private awaitingAck = false;
	private nonce = 0;
	private outstandingNonce: number | null = null;
	private outstandingSentAt: number | null = null;
	private lastAckTime: number | null = null;

	constructor(options: VoiceGatewayHeartbeatOptions) {
		this.timers = options.timers;
		this.logger = options.logger;
		this.maximumResumeAgeMs = options.maximumResumeAgeMs;
		this.missedHeartbeatLimit = options.missedHeartbeatLimit;
		this.readSequence = options.readSequence;
		this.sendPayload = options.sendHeartbeat;
		this.onTimeout = options.onTimeout;
		this.onPing = options.onPing;
	}

	start(intervalMs: number): void {
		const heartbeatIntervalMs = requireVoiceGatewayHeartbeatIntervalMs(intervalMs);
		this.stop();
		this.intervalMs = heartbeatIntervalMs;
		this.missedHeartbeats = 0;
		this.awaitingAck = false;
		this.outstandingNonce = null;
		this.outstandingSentAt = null;
		this.logger.info('voice.voice_signaling_heartbeat_loop.started', {heartbeatIntervalMs});
		this.tick();
		this.intervalHandle = this.timers.setInterval(() => this.tick(), heartbeatIntervalMs);
	}

	stop(): void {
		if (this.intervalHandle == null) {
			return;
		}
		this.timers.clearInterval(this.intervalHandle);
		this.intervalHandle = null;
		this.logger.info('voice.voice_signaling_heartbeat_loop.stopped', {
			lastSeq: this.readSequence(),
			missedHeartbeats: this.missedHeartbeats,
			awaitingAck: this.awaitingAck,
		});
	}

	requestNow(): boolean {
		if (this.intervalHandle == null) {
			return false;
		}
		this.logger.debug('voice.signaling_heartbeat.requested', {awaitingAck: this.awaitingAck});
		this.send();
		return true;
	}

	reset(): void {
		this.stop();
		this.awaitingAck = false;
		this.outstandingNonce = null;
		this.outstandingSentAt = null;
		this.lastAckTime = null;
	}

	acknowledge(data: unknown): VoiceHeartbeatAckResult {
		const nonceValue = this.readNonce(data);
		if (nonceValue == null) {
			return {disposition: VoiceHeartbeatAckDisposition.INVALID, nonceValue: this.readNonceField(data)};
		}
		if (nonceValue !== this.outstandingNonce) {
			this.logger.warn('voice.heartbeat_ack.dropped', {
				reason: 'nonce-mismatch',
				hasOutstandingHeartbeat: this.outstandingNonce != null,
				missedHeartbeats: this.missedHeartbeats,
			});
			return {disposition: VoiceHeartbeatAckDisposition.NONCE_MISMATCH, nonceValue};
		}
		this.acceptAck();
		return {disposition: VoiceHeartbeatAckDisposition.ACCEPTED, nonceValue};
	}

	unansweredMs(now: number): number | null {
		if (this.intervalHandle == null || this.outstandingSentAt == null) {
			return null;
		}
		return now - this.outstandingSentAt;
	}

	isResumeFresh(now: number): boolean {
		if (this.lastAckTime == null) {
			return true;
		}
		return now - this.lastAckTime <= this.maximumResumeAgeMs;
	}

	ackAgeMs(now: number): number | null {
		if (this.lastAckTime == null) {
			return null;
		}
		return now - this.lastAckTime;
	}

	markResume(now: number): void {
		this.lastAckTime = now;
	}

	private tick(): void {
		if (this.awaitingAck) {
			this.missedHeartbeats += 1;
			if (this.missedHeartbeats >= this.missedHeartbeatLimit) {
				this.logTimeout();
				this.onTimeout();
				return;
			}
		}
		this.send();
	}

	private send(): void {
		const sentAt = this.timers.now();
		const nonce = Math.max(Math.trunc(sentAt), this.nonce + 1);
		this.nonce = nonce;
		this.awaitingAck = true;
		this.outstandingNonce = nonce;
		this.outstandingSentAt = sentAt;
		const lastSeq = this.readSequence();
		this.logger.debug('voice.signaling_heartbeat.sent', {
			lastSeq,
			missedHeartbeats: this.missedHeartbeats,
			heartbeatIntervalMs: this.intervalMs,
		});
		this.sendPayload({t: nonce, seq_ack: lastSeq});
	}

	private acceptAck(): void {
		const now = this.timers.now();
		const sentAt = this.outstandingSentAt;
		this.missedHeartbeats = 0;
		this.awaitingAck = false;
		this.outstandingNonce = null;
		this.outstandingSentAt = null;
		this.lastAckTime = now;
		if (sentAt == null || sentAt > now) {
			this.logger.debug('voice.signaling_heartbeat.acknowledged', {rttMs: null});
			return;
		}
		const RTTMs = now - sentAt;
		this.logger.debug('voice.signaling_heartbeat.acknowledged', {rttMs: RTTMs});
		this.onPing(RTTMs);
	}

	private logTimeout(): void {
		this.logger.warn('voice.voice_signaling_heartbeat.timed_out', {
			lastSeq: this.readSequence(),
			missedHeartbeats: this.missedHeartbeats,
			missedHeartbeatLimit: this.missedHeartbeatLimit,
		});
	}

	private readNonce(data: unknown): number | null {
		const value = this.readNonceField(data);
		if (typeof value !== 'number') {
			return null;
		}
		if (!Number.isSafeInteger(value)) {
			return null;
		}
		if (value < 0) {
			return null;
		}
		return value;
	}

	private readNonceField(data: unknown): unknown {
		if (!isRecord(data)) {
			return null;
		}
		const value = data.t;
		if (value == null) {
			return null;
		}
		return value;
	}
}

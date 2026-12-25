// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {VoiceConnectStep} from './VoiceConnectTimeline';

export const EarlyMicrophoneEnd = Object.freeze({
	REPLACED: 'replaced',
	DISCONNECTED: 'disconnected',
	OTHER_ENGINE: 'otherEngine',
	UNUSED: 'unused',
	SETTINGS_CHANGED: 'settingsChanged',
	ENDED: 'ended',
	UNSUPPORTED: 'unsupported',
} as const);

export type EarlyMicrophoneEnd = (typeof EarlyMicrophoneEnd)[keyof typeof EarlyMicrophoneEnd];

export interface EarlyMicrophoneConnection {
	readonly channelId: string | null;
	readonly connecting: boolean;
	readonly connected: boolean;
}

export interface EarlyMicrophoneContextHold {
	readonly ready?: Promise<void>;
	release(): void;
}

export interface EarlyMicrophoneSource<T> {
	readonly holdAudioContexts: () => EarlyMicrophoneContextHold;
	readonly prepare: () => Promise<boolean>;
	readonly open: (channelId: string) => Promise<T | null>;
	readonly close: (capture: T) => void;
	readonly live: (capture: T) => boolean;
	readonly timeline: {mark(step: string): void};
	readonly logger: VoiceClientLogger;
}

interface Attempt<T> {
	readonly channelId: string;
	hold: EarlyMicrophoneContextHold | null;
	opened: Promise<T | null>;
	capture: T | null;
	armed: boolean;
}

export class EarlyMicrophone<T> {
	private attempt: Attempt<T> | null = null;

	constructor(private readonly source: EarlyMicrophoneSource<T>) {}

	open(channelId: string): void {
		if (this.attempt?.channelId === channelId) return;
		this.cancel(EarlyMicrophoneEnd.REPLACED);
		const attempt: Attempt<T> = {channelId, hold: null, opened: Promise.resolve(null), capture: null, armed: false};
		this.attempt = attempt;
		attempt.hold = this.holdAudioContexts();
		this.source.timeline.mark(VoiceConnectStep.MIC_REQUESTED);
		attempt.opened = this.run(attempt);
	}

	isOpenFor(channelId: string): boolean {
		return this.attempt?.channelId === channelId;
	}

	arm(channelId: string, connection: EarlyMicrophoneConnection): void {
		const attempt = this.attempt;
		if (attempt?.channelId !== channelId) return;
		attempt.armed = true;
		this.sync(connection);
	}

	sync(connection: EarlyMicrophoneConnection): void {
		const attempt = this.attempt;
		if (attempt === null || !attempt.armed) return;
		const stillJoining = connection.connecting || connection.connected;
		if (!stillJoining || connection.channelId !== attempt.channelId) {
			this.cancel(EarlyMicrophoneEnd.DISCONNECTED);
		}
	}

	async take(channelId: string, accepts: (capture: T) => boolean): Promise<T | null> {
		const attempt = this.attempt;
		if (attempt?.channelId !== channelId) return null;
		const capture = attempt.capture ?? (await attempt.opened);
		if (this.attempt !== attempt || capture === null) return null;
		this.attempt = null;
		this.releaseHold(attempt);
		if (!this.source.live(capture)) {
			this.discard(capture, EarlyMicrophoneEnd.ENDED);
			return null;
		}
		if (!accepts(capture)) {
			this.discard(capture, EarlyMicrophoneEnd.SETTINGS_CHANGED);
			return null;
		}
		this.source.timeline.mark(VoiceConnectStep.MIC_EARLY_TAKEN);
		return capture;
	}

	release(channelId: string, end: EarlyMicrophoneEnd): void {
		if (this.attempt?.channelId === channelId) this.cancel(end);
	}

	cancel(end: EarlyMicrophoneEnd): void {
		const attempt = this.attempt;
		if (attempt === null) return;
		this.attempt = null;
		this.releaseHold(attempt);
		if (attempt.capture !== null) {
			this.discard(attempt.capture, end);
			return;
		}
		this.source.logger.debug('voice.early_microphone.cancelled', {end, opening: true});
	}

	private discard(capture: T, end: EarlyMicrophoneEnd): void {
		this.source.logger.debug('voice.early_microphone.closed', {end});
		this.closeQuietly(capture);
	}

	private closeQuietly(capture: T): void {
		try {
			this.source.close(capture);
		} catch (error) {
			this.source.logger.warn('voice.early_microphone.close_failed', {error});
		}
	}

	private async run(attempt: Attempt<T>): Promise<T | null> {
		try {
			const started = attempt.hold?.ready;
			if (started !== undefined) {
				await started;
				if (this.attempt !== attempt) return null;
			}
			const granted = await this.source.prepare();
			if (this.attempt !== attempt || !granted) {
				this.forget(attempt);
				return null;
			}
			const capture = await this.source.open(attempt.channelId);
			if (capture === null) {
				this.forget(attempt);
				return null;
			}
			if (this.attempt !== attempt) {
				this.closeQuietly(capture);
				return null;
			}
			attempt.capture = capture;
			this.source.timeline.mark(VoiceConnectStep.MIC_TRACK_READY);
			return capture;
		} catch (error) {
			this.source.logger.warn('voice.early_microphone.open_failed', {error});
			this.forget(attempt);
			return null;
		}
	}

	private forget(attempt: Attempt<T>): void {
		if (this.attempt === attempt) this.attempt = null;
		this.releaseHold(attempt);
	}

	private holdAudioContexts(): EarlyMicrophoneContextHold | null {
		try {
			return this.source.holdAudioContexts();
		} catch (error) {
			this.source.logger.warn('voice.early_microphone.context_hold_failed', {error});
			return null;
		}
	}

	private releaseHold(attempt: Attempt<T>): void {
		const hold = attempt.hold;
		if (hold === null) return;
		attempt.hold = null;
		hold.release();
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {LocalVideoTrack} from '@app/features/voice/call/CallModel';
import {
	isSameVoiceCallTarget,
	type VoiceCallPhase,
	type VoiceCallTarget,
} from '@app/features/voice/engine/VoiceCallSlot';
import {action, makeObservable, observableRef} from 'mobx';

export const OWN_CAMERA_QUEUE_MS = 10_000;

export type OwnCameraHandoffRelease = 'failure' | 'switch' | 'leave' | 'expired' | 'replaced' | 'cancelled';

export interface OwnCameraHandoffScheduler {
	setTimeout(callback: () => void, timeoutMs: number): number;
	clearTimeout(timeout: number): void;
}

export interface OwnCameraHandoffOffer {
	readonly track: LocalVideoTrack;
	readonly target: VoiceCallTarget | null;
	readonly publish: (() => Promise<void>) | null;
}

export interface OwnCameraCallObservation {
	readonly phase: VoiceCallPhase;
	readonly target: VoiceCallTarget | null;
}

interface OwnCameraHandoffEntry {
	readonly track: LocalVideoTrack;
	readonly target: VoiceCallTarget | null;
	readonly publish: (() => Promise<void>) | null;
	publishing: boolean;
	timer: number | null;
}

export function isCameraQueuedUntilAudible(phase: VoiceCallPhase, revealed: boolean): boolean {
	if (revealed) return false;
	return phase === 'connecting' || phase === 'connected' || phase === 'moving';
}

const windowScheduler: OwnCameraHandoffScheduler = {
	setTimeout: (callback, timeoutMs) => window.setTimeout(callback, timeoutMs),
	clearTimeout: (timeout) => window.clearTimeout(timeout),
};

export class OwnCameraHandoffStore {
	displayTrack: LocalVideoTrack | null = null;
	lastRelease: OwnCameraHandoffRelease | null = null;
	private entry: OwnCameraHandoffEntry | null = null;
	private taken: LocalVideoTrack | null = null;

	constructor(private readonly scheduler: OwnCameraHandoffScheduler = windowScheduler) {
		makeObservable<OwnCameraHandoffStore, 'entry'>(this, {
			displayTrack: observableRef,
			lastRelease: observableRef,
			entry: observableRef,
			offer: action,
			take: action,
			settle: action,
			release: action,
			observeCall: action,
		});
	}

	get queued(): boolean {
		return this.entry?.publish != null;
	}

	offer(offer: OwnCameraHandoffOffer): void {
		this.release('replaced');
		const entry: OwnCameraHandoffEntry = {
			track: offer.track,
			target: offer.target,
			publish: offer.publish,
			publishing: false,
			timer: null,
		};
		entry.timer = this.scheduler.setTimeout(() => {
			entry.timer = null;
			if (this.entry === entry) this.release('expired');
		}, OWN_CAMERA_QUEUE_MS);
		this.lastRelease = null;
		this.entry = entry;
		this.displayTrack = offer.track;
	}

	take(): LocalVideoTrack | null {
		const entry = this.entry;
		if (entry === null) return null;
		this.clearTimer(entry);
		this.entry = null;
		this.taken = entry.track;
		return entry.track;
	}

	settle(track: LocalVideoTrack, published: boolean): void {
		if (this.taken !== track) return;
		this.taken = null;
		if (!published) track.stop();
		if (this.entry === null && this.displayTrack === track) this.displayTrack = null;
	}

	release(reason: OwnCameraHandoffRelease): void {
		const entry = this.entry;
		if (entry === null) return;
		this.clearTimer(entry);
		this.entry = null;
		this.lastRelease = reason;
		entry.track.stop();
		if (this.displayTrack === entry.track) this.displayTrack = this.taken;
	}

	observeCall(call: OwnCameraCallObservation): void {
		const entry = this.entry;
		if (entry === null) return;
		if (call.phase === 'idle') {
			this.release('leave');
			return;
		}
		if (call.phase === 'failed') {
			this.release('failure');
			return;
		}
		if (entry.target !== null && !isSameVoiceCallTarget(entry.target, call.target)) {
			this.release('switch');
			return;
		}
		if (call.phase !== 'audible' || entry.publish === null || entry.publishing) return;
		entry.publishing = true;
		const publish = entry.publish;
		void publish()
			.catch(() => undefined)
			.finally(() => {
				if (this.entry === entry) this.release('failure');
			});
	}

	private clearTimer(entry: OwnCameraHandoffEntry): void {
		if (entry.timer === null) return;
		this.scheduler.clearTimeout(entry.timer);
		entry.timer = null;
	}
}

const OwnCameraHandoff = new OwnCameraHandoffStore();

export default OwnCameraHandoff;

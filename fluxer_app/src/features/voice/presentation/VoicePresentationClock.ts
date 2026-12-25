// SPDX-License-Identifier: AGPL-3.0-or-later

import {IDLE_VOICE_CALL_SLOT, type VoiceCallSlot} from '@app/features/voice/engine/VoiceCallSlot';
import {
	continuesVoiceAttempt,
	IDLE_VOICE_PRESENTATION,
	presentVoiceCall,
	type VoicePresentation,
	type VoicePresentationMount,
	voicePresentationMountFor,
} from '@app/features/voice/presentation/VoicePresentation';
import {action, computed, type IComputedValue, makeObservable, observableRef} from 'mobx';

const SETTLE_STEPS_MAX = 8;

export interface VoicePresentationClockHost {
	now(): number;
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
}

export const browserVoicePresentationClockHost: VoicePresentationClockHost = {
	now: () => performance.now(),
	setTimeout: (callback, delayMs) => window.setTimeout(callback, delayMs),
	clearTimeout: (handle) => window.clearTimeout(handle as number),
};

export type VoiceChannelRowStatus = 'none' | 'connecting' | 'reconnecting' | 'connected' | 'failed';

export class VoicePresentationClock {
	presentation: VoicePresentation = IDLE_VOICE_PRESENTATION;
	private slot: VoiceCallSlot = IDLE_VOICE_CALL_SLOT;
	private mountedFrom: VoicePresentationMount = 'absent';
	private timer: unknown = null;
	private disposed = false;
	private readonly targetSelectors = new Map<string, IComputedValue<boolean>>();
	private readonly rowSelectors = new Map<string, IComputedValue<VoiceChannelRowStatus>>();

	constructor(private readonly host: VoicePresentationClockHost) {
		makeObservable<this, 'commit'>(this, {
			presentation: observableRef,
			commit: action,
		});
	}

	update(slot: VoiceCallSlot): void {
		if (this.disposed) return;
		this.clearTimer();
		if (!continuesVoiceAttempt(slot, this.presentation)) {
			this.mountedFrom = voicePresentationMountFor(this.presentation);
		}
		this.slot = slot;
		this.settle();
	}

	isPresentedTarget(channelId: string): boolean {
		let selector = this.targetSelectors.get(channelId);
		if (selector === undefined) {
			selector = computed(() => this.presentation.target?.channelId === channelId);
			this.targetSelectors.set(channelId, selector);
		}
		return selector.get();
	}

	rowStatus(channelId: string): VoiceChannelRowStatus {
		let selector = this.rowSelectors.get(channelId);
		if (selector === undefined) {
			selector = computed(() => selectRowStatus(this.presentation, channelId));
			this.rowSelectors.set(channelId, selector);
		}
		return selector.get();
	}

	dispose(): void {
		this.disposed = true;
		this.clearTimer();
		this.targetSelectors.clear();
		this.rowSelectors.clear();
	}

	private settle(): void {
		for (let step = 0; step < SETTLE_STEPS_MAX; step += 1) {
			const now = this.host.now();
			const next = presentVoiceCall(this.slot, now, this.presentation, this.mountedFrom);
			if (next !== this.presentation) this.commit(next);
			const at = next.nextChangeAt;
			if (at === null) return;
			if (at > now) {
				this.schedule(at - now);
				return;
			}
		}
	}

	private schedule(delayMs: number): void {
		const attemptId = this.slot.attemptId;
		this.timer = this.host.setTimeout(() => {
			this.timer = null;
			if (this.disposed || this.slot.attemptId !== attemptId) return;
			this.settle();
		}, delayMs);
	}

	private clearTimer(): void {
		if (this.timer === null) return;
		this.host.clearTimeout(this.timer);
		this.timer = null;
	}

	private commit(next: VoicePresentation): void {
		this.presentation = next;
	}
}

function selectRowStatus(presentation: VoicePresentation, channelId: string): VoiceChannelRowStatus {
	if (presentation.target?.channelId !== channelId) return 'none';
	if (presentation.phase === 'failed') return 'failed';
	if (presentation.showReconnecting) return 'reconnecting';
	if (presentation.revealed) return 'connected';
	return presentation.showConnecting ? 'connecting' : 'none';
}

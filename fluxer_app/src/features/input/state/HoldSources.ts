// SPDX-License-Identifier: AGPL-3.0-or-later

import type {HoldAction} from '@app/features/app/keybindings/utils/RuntimeKeybinds';

export type HoldReleased = () => Promise<void> | void;

export class HoldSources {
	private readonly pttSources = new Set<string>();
	private readonly prioritySources = new Set<string>();
	private readonly ptmSources = new Set<string>();
	private readonly priorityVadSources = new Set<string>();
	private releaseTimer: ReturnType<typeof setTimeout> | null = null;
	private readonly getReleaseDelay: () => number;
	private readonly onPrioritySpeakerChange: (held: boolean) => void;

	constructor(getReleaseDelay: () => number, onPrioritySpeakerChange: (held: boolean) => void) {
		this.getReleaseDelay = getReleaseDelay;
		this.onPrioritySpeakerChange = onPrioritySpeakerChange;
	}

	get prioritySpeakerHeld(): boolean {
		return this.prioritySources.size > 0 || this.priorityVadSources.size > 0;
	}

	press(action: HoldAction, sourceId: string): boolean {
		switch (action) {
			case 'voice_push_to_talk':
			case 'voice_push_to_talk_priority': {
				if (this.pttSources.has(sourceId)) return false;
				const wasEmpty = this.pttSources.size === 0;
				this.pttSources.add(sourceId);
				this.clearReleaseTimer();
				for (const priorityId of this.prioritySources) {
					if (!this.pttSources.has(priorityId)) this.prioritySources.delete(priorityId);
				}
				if (action === 'voice_push_to_talk_priority') this.prioritySources.add(sourceId);
				this.publishPrioritySpeaker();
				return wasEmpty;
			}
			case 'voice_push_to_mute':
				return this.addSource(this.ptmSources, sourceId);
			case 'voice_priority_vad': {
				const activated = this.addSource(this.priorityVadSources, sourceId);
				this.publishPrioritySpeaker();
				return activated;
			}
		}
	}

	release(action: HoldAction, sourceId: string, onReleased?: HoldReleased): void {
		switch (action) {
			case 'voice_push_to_talk':
			case 'voice_push_to_talk_priority': {
				if (!this.pttSources.delete(sourceId)) return;
				if (this.pttSources.size > 0) {
					this.prioritySources.delete(sourceId);
					this.publishPrioritySpeaker();
					return;
				}
				this.clearReleaseTimer();
				this.releaseTimer = setTimeout(() => {
					this.releaseTimer = null;
					this.prioritySources.clear();
					void Promise.resolve(onReleased?.()).finally(() => this.publishPrioritySpeaker());
				}, this.getReleaseDelay());
				return;
			}
			case 'voice_push_to_mute':
				if (this.removeSource(this.ptmSources, sourceId)) void onReleased?.();
				return;
			case 'voice_priority_vad':
				if (this.removeSource(this.priorityVadSources, sourceId)) void onReleased?.();
				this.publishPrioritySpeaker();
				return;
		}
	}

	resetPushToTalk(): void {
		this.pttSources.clear();
		this.prioritySources.clear();
		this.clearReleaseTimer();
		this.publishPrioritySpeaker();
	}

	resetPushToMute(): void {
		this.ptmSources.clear();
		this.priorityVadSources.clear();
		this.publishPrioritySpeaker();
	}

	private publishPrioritySpeaker(): void {
		this.onPrioritySpeakerChange(this.prioritySpeakerHeld);
	}

	private addSource(sources: Set<string>, sourceId: string): boolean {
		if (sources.has(sourceId)) return false;
		sources.add(sourceId);
		return sources.size === 1;
	}

	private removeSource(sources: Set<string>, sourceId: string): boolean {
		if (!sources.delete(sourceId)) return false;
		return sources.size === 0;
	}

	private clearReleaseTimer(): void {
		if (this.releaseTimer === null) return;
		clearTimeout(this.releaseTimer);
		this.releaseTimer = null;
	}
}

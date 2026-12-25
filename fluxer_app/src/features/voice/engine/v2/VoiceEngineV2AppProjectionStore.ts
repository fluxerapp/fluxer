// SPDX-License-Identifier: AGPL-3.0-or-later

import assert from 'node:assert/strict';
import {Store} from '@app/features/voice/engine/Store';
import VoiceSpeakingStore from '@app/features/voice/engine/VoiceSpeakingStore';
import type {VoiceEngineV2AppControllerHost} from '@app/features/voice/engine/v2/VoiceEngineV2AppControllerHost';
import type {VoiceEngineV2Snapshot} from '@fluxer/voice_engine_v2/src/core/state';
import type {VoiceEngineV2Model} from '@fluxer/voice_engine_v2/src/protocol/types';
import {isVoiceEngineV2FrameReceivedEvent} from '@fluxer/voice_engine_v2/src/runtime/frameCoalescing';

const FRAME_NOTIFY_FLUSH_INTERVAL_MS = 1000;

export class VoiceEngineV2AppProjectionStore extends Store {
	private frameFlushTimer: ReturnType<typeof setTimeout> | null = null;
	private notifyFlushScheduled = false;
	private disposed = false;
	private speakingUpdateDepth = 0;
	private pendingGeneralChange = false;
	private readonly pendingSpeakingIdentities = new Set<string>();

	constructor(private readonly host: VoiceEngineV2AppControllerHost) {
		super();
		host.subscribe(({event}) => {
			if (isVoiceEngineV2FrameReceivedEvent(event)) {
				this.scheduleFrameFlush();
				return;
			}
			if (this.speakingUpdateDepth > 0 && event.type === 'room.participantJoined') {
				this.pendingSpeakingIdentities.add(event.participant.identity);
			} else {
				this.pendingGeneralChange = true;
			}
			this.scheduleNotifyFlush();
		});
	}

	runSpeakingUpdate(update: () => void): void {
		this.speakingUpdateDepth += 1;
		try {
			update();
		} finally {
			this.speakingUpdateDepth -= 1;
		}
		assert.ok(this.speakingUpdateDepth >= 0, 'speaking update depth must not go negative');
	}

	private scheduleFrameFlush(): void {
		if (this.frameFlushTimer !== null) return;
		this.frameFlushTimer = setTimeout(() => {
			assert.notEqual(this.frameFlushTimer, null, 'frame flush fired without a scheduled timer');
			this.frameFlushTimer = null;
			this.update(() => {});
		}, FRAME_NOTIFY_FLUSH_INTERVAL_MS);
		assert.notEqual(this.frameFlushTimer, null, 'frame flush scheduling must record the timer handle');
	}

	private scheduleNotifyFlush(): void {
		assert.equal(this.disposed, false, 'notify flush scheduling requires a live store');
		if (this.notifyFlushScheduled) return;
		this.notifyFlushScheduled = true;
		queueMicrotask(() => {
			if (!this.notifyFlushScheduled) return;
			this.notifyFlushScheduled = false;
			if (this.disposed) return;
			const generalChange = this.pendingGeneralChange;
			const speakingIdentities = new Set(this.pendingSpeakingIdentities);
			this.pendingGeneralChange = false;
			this.pendingSpeakingIdentities.clear();
			if (generalChange) this.update(() => {});
			VoiceSpeakingStore.publish(speakingIdentities);
			if (generalChange) {
				VoiceSpeakingStore.retainIdentities(
					new Set(this.host.model.participants.map((participant) => participant.identity)),
				);
			}
		});
		assert.equal(this.notifyFlushScheduled, true, 'notify flush scheduling must record the pending flush');
	}

	get snapshot(): VoiceEngineV2Snapshot {
		return this.host.snapshot;
	}

	get model(): VoiceEngineV2Model {
		return this.host.model;
	}
}

export function createVoiceEngineV2AppProjectionStore(
	host: VoiceEngineV2AppControllerHost,
): VoiceEngineV2AppProjectionStore {
	return new VoiceEngineV2AppProjectionStore(host);
}

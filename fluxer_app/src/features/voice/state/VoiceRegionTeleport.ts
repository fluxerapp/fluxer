// SPDX-License-Identifier: AGPL-3.0-or-later

import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import {makeAutoObservable} from 'mobx';

const VOICE_REGION_TELEPORT_SOUND_GRACE_MS = 2500;

class VoiceRegionTeleport {
	isTeleporting = false;
	channelId: string | null = null;
	private soundSuppressedUntilMs = 0;

	constructor() {
		makeAutoObservable<this, 'soundSuppressedUntilMs'>(this, {soundSuppressedUntilMs: false}, {autoBind: true});
	}

	beginTeleport(channelId: string | null): void {
		this.isTeleporting = true;
		this.channelId = channelId;
	}

	endTeleport(): void {
		if (!this.isTeleporting) {
			return;
		}
		this.isTeleporting = false;
		this.channelId = null;
		const graceUntilMs = Date.now() + VOICE_REGION_TELEPORT_SOUND_GRACE_MS;
		this.soundSuppressedUntilMs = Math.max(this.soundSuppressedUntilMs, graceUntilMs);
	}

	shouldSuppressRejoinSounds(): boolean {
		if (this.isTeleporting || StageStartDraft.silencesVoice) {
			return true;
		}
		return Date.now() < this.soundSuppressedUntilMs;
	}
}

export default new VoiceRegionTeleport();

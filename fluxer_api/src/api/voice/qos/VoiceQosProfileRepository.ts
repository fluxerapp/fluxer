// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceQosEpochClock} from '@app/api/voice/qos/VoiceQosEpoch';
import {enqueueVoiceQos} from '@app/api/voice/qos/VoiceQosHooks';
import type {VoiceQosProfilePolicy} from '@fluxer/limits/src/VoiceQos';
import type {VoiceQosProfile} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';

export interface VoiceQosProfileStore {
	getVoiceQosProfile(): Promise<VoiceQosProfile>;
	updateVoiceQosProfile(update: (current: VoiceQosProfile) => VoiceQosProfile): Promise<VoiceQosProfile>;
}

export interface VoiceQosProfileWrite {
	profile: VoiceQosProfile;
	epoch: number;
}

export function voiceQosProfilePolicy(profile: VoiceQosProfile): VoiceQosProfilePolicy {
	return {mode: profile.mode, trait_classes: profile.trait_classes, defaults: profile.defaults};
}

export class VoiceQosProfileRepository {
	constructor(
		private readonly store: VoiceQosProfileStore,
		private readonly epochs: VoiceQosEpochClock,
	) {}

	get(): Promise<VoiceQosProfile> {
		return this.store.getVoiceQosProfile();
	}

	async replace(next: VoiceQosProfile): Promise<VoiceQosProfileWrite> {
		const profile = await this.store.updateVoiceQosProfile(() => next);
		const epoch = await this.epochs.publishWrite({kind: 'all'});
		enqueueVoiceQos({kind: 'everyone', direction: 'unknown'}, epoch);
		return {profile, epoch};
	}
}

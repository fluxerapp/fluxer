// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceEngineV2AudioMode} from '@fluxer/voice_engine_v2/src/protocol/types';

export interface PushToTalkModeSignals {
	readonly pushToTalkRequired: boolean;
	readonly pushToTalkEnabled: boolean;
	readonly hasPushToTalkKeybind: boolean;
	readonly keylessPushToTalk: boolean;
}

export interface PushToMuteModeSignals extends PushToTalkModeSignals {
	readonly hasPushToMuteKeybind: boolean;
}

export interface VoiceAudioModeSignals extends PushToMuteModeSignals {
	readonly studio: boolean;
}

export function isPushToTalkEffective(signals: PushToTalkModeSignals): boolean {
	if (signals.pushToTalkRequired) return true;
	return signals.pushToTalkEnabled && (signals.hasPushToTalkKeybind || signals.keylessPushToTalk);
}

export function isPushToTalkActive(signals: VoiceAudioModeSignals): boolean {
	if (signals.pushToTalkRequired) return true;
	if (signals.studio) return false;
	return isPushToTalkEffective(signals);
}

export function isPushToMuteActive(signals: PushToMuteModeSignals): boolean {
	return !isPushToTalkEffective(signals) && signals.hasPushToMuteKeybind;
}

export function voiceAudioModeFor(signals: VoiceAudioModeSignals): VoiceEngineV2AudioMode {
	if (isPushToTalkActive(signals)) return 'pushToTalk';
	if (isPushToMuteActive(signals)) return 'pushToMute';
	return 'voiceActivity';
}

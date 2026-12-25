// SPDX-License-Identifier: AGPL-3.0-or-later

import Keybind from '@app/features/input/state/InputKeybind';
import {
	isPushToMuteActive,
	isPushToTalkActive,
	type VoiceAudioModeSignals,
	voiceAudioModeFor,
} from '@app/features/input/utils/TransmitMode';
import MediaPermission from '@app/features/permissions/system/state/MediaPermission';
import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {getActiveVoiceProcessingMode} from '@app/features/voice/utils/VoiceProcessingProfile';
import type {VoiceEngineV2AudioControls, VoiceEngineV2AudioMode} from '@fluxer/voice_engine_v2/src/protocol/types';

function voiceAudioModeSignalsFromAppState(): VoiceAudioModeSignals {
	return {
		pushToTalkRequired: Keybind.isPushToTalkRequired(),
		pushToTalkEnabled: Keybind.isPushToTalkEnabled(),
		hasPushToTalkKeybind: Keybind.hasPushToTalkKeybind(),
		keylessPushToTalk: isFluxerVoiceCaptureActive(),
		studio: getActiveVoiceProcessingMode(VoiceSettings) === 'studio',
		hasPushToMuteKeybind: Keybind.hasPushToMuteKeybind(),
	};
}

export function isPushToTalkActiveFromAppState(): boolean {
	return isPushToTalkActive(voiceAudioModeSignalsFromAppState());
}

export function isPushToMuteActiveFromAppState(): boolean {
	return isPushToMuteActive(voiceAudioModeSignalsFromAppState());
}

function getVoiceAudioModeFromAppState(): VoiceEngineV2AudioMode {
	return voiceAudioModeFor(voiceAudioModeSignalsFromAppState());
}

export function getVoiceAudioControlsFromAppState(): VoiceEngineV2AudioControls {
	return {
		mode: getVoiceAudioModeFromAppState(),
		locallyMuted: LocalVoiceState.getSelfMute(),
		preferredLocallyMuted: LocalVoiceState.getSelfMute(),
		locallyDeafened: LocalVoiceState.getSelfDeaf(),
		mutedByPermission: isFluxerVoiceSwitchOn() && MediaPermission.isMicrophoneExplicitlyDenied(),
		hasUserSetMute: LocalVoiceState.getHasUserSetMute(),
		hasUserSetDeaf: LocalVoiceState.getHasUserSetDeaf(),
		shouldUnmuteOnUndeafen: LocalVoiceState.shouldUnmuteOnUndeafen,
		pushToTalkActive: isPushToTalkActiveFromAppState() && Keybind.pushToTalkHeld,
		pushToMuteActive: isPushToMuteActiveFromAppState() && Keybind.pushToMuteHeld,
		inputVolume: VoiceSettings.inputVolume,
		outputVolume: VoiceSettings.outputVolume,
	};
}

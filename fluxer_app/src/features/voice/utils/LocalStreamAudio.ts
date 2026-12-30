// SPDX-License-Identifier: AGPL-3.0-or-later

import * as VoiceSettingsCommands from '@app/features/voice/commands/VoiceSettingsCommands';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';

export type LocalStreamAudioState = 'none' | 'shared' | 'muted';

export interface LocalStreams {
	readonly camera: boolean;
	readonly screen: boolean;
	readonly audio: LocalStreamAudioState;
}

export function selectLocalStreams(): LocalStreams {
	const participants = MediaEngine.participants;
	for (const identity in participants) {
		const participant = participants[identity];
		if (!participant?.isLocal) continue;
		const screen = participant.isScreenShareEnabled;
		let audio: LocalStreamAudioState = 'none';
		if (screen && participant.isScreenShareAudioEnabled) audio = VoiceSettings.muteStreamAudio ? 'muted' : 'shared';
		return {camera: participant.isCameraEnabled, screen, audio};
	}
	return {camera: false, screen: false, audio: 'none'};
}

export function toggleLocalStreamAudio(): void {
	VoiceSettingsCommands.update({muteStreamAudio: !VoiceSettings.muteStreamAudio});
}

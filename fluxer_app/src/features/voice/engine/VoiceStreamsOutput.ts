// SPDX-License-Identifier: AGPL-3.0-or-later

import NativePermission from '@app/features/permissions/system/state/NativePermission';
import type {Room} from '@app/features/voice/call/CallModel';
import {fluxerVoiceRoomNativeCapture} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import VoiceSettings, {STREAMS_OUTPUT_SAME_AS_VOICE} from '@app/features/voice/state/VoiceSettings';

function streamsOutputPlatform(): boolean {
	return NativePermission.isWindowsDesktop || NativePermission.isLinuxDesktop;
}

export function roomSplitsStreamsOutput(room: Room | null | undefined): boolean {
	return room != null && streamsOutputPlatform() && fluxerVoiceRoomNativeCapture(room);
}

export function activeRoomSplitsStreamsOutput(): boolean {
	return roomSplitsStreamsOutput(globalThis.window?._mediaEngine?.room);
}

export function streamsOutputDeviceId(streamsDeviceId: string, voiceDeviceId: string): string {
	return streamsDeviceId === STREAMS_OUTPUT_SAME_AS_VOICE ? voiceDeviceId : streamsDeviceId;
}

export function nativeStreamsOutputDeviceId(streamsDeviceId: string): string | null {
	return streamsDeviceId === STREAMS_OUTPUT_SAME_AS_VOICE ? null : streamsDeviceId;
}

export function soundOutputDeviceId(split: boolean, streamsDeviceId: string, voiceDeviceId: string): string {
	return split ? streamsOutputDeviceId(streamsDeviceId, voiceDeviceId) : voiceDeviceId;
}

export function currentSoundOutputDeviceId(): string {
	return soundOutputDeviceId(
		activeRoomSplitsStreamsOutput(),
		VoiceSettings.getStreamsOutputDeviceId(),
		VoiceSettings.getOutputDeviceId(),
	);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Room} from '@app/features/voice/call/CallModel';
import {isFluxerVoiceRoom, VoiceRoomEngine} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {isVoiceMeshRoom} from '@app/features/voice/engine/mesh/VoiceMeshRoom';

export function isNonSfuRoom(room: Room): boolean {
	return isVoiceMeshRoom(room) || isFluxerVoiceRoom(room);
}

export function voiceRoomEngine(room: Room): VoiceRoomEngine {
	if (isFluxerVoiceRoom(room)) return VoiceRoomEngine.FLUXER_VOICE;
	if (isVoiceMeshRoom(room)) return VoiceRoomEngine.MESH;
	return VoiceRoomEngine.SFU;
}

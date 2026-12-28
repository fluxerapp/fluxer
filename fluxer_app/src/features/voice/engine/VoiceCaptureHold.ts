// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Room} from '@app/features/voice/call/CallModel';
import {
	holdFluxerVoiceRoomCapture,
	isFluxerVoiceRoom,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';

export function micTestCaptureHold(room: Room | null): (() => () => void) | null {
	if (room === null || !isFluxerVoiceRoom(room)) return null;
	return () => {
		holdFluxerVoiceRoomCapture(room, true);
		return () => holdFluxerVoiceRoomCapture(room, false);
	};
}

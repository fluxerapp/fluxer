// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	holdFluxerVoiceRoomCapture,
	isFluxerVoiceRoom,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import type {Room} from 'livekit-client';

export function micTestCaptureHold(room: Room | null): (() => () => void) | null {
	if (room === null || !isFluxerVoiceRoom(room)) return null;
	return () => {
		holdFluxerVoiceRoomCapture(room, true);
		return () => holdFluxerVoiceRoomCapture(room, false);
	};
}

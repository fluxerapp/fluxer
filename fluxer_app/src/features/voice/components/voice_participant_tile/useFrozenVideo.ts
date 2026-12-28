// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RemoteTrackPublication, Room} from '@app/features/voice/call/CallModel';
import {
	fluxerVoiceRoomVideoFrozen,
	watchFluxerVoiceRoomVideoFrozen,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCallRoom';
import {useCallback, useSyncExternalStore} from 'react';

export function useFrozenVideo({
	room,
	publication,
	enabled,
}: {
	room: Room | undefined;
	publication: RemoteTrackPublication | null | undefined;
	enabled: boolean;
}): boolean {
	const track = publication?.track;
	const subscribe = useCallback(
		(listener: () => void) =>
			enabled && room !== undefined ? watchFluxerVoiceRoomVideoFrozen(room, track, listener) : () => {},
		[enabled, room, track],
	);
	const getSnapshot = useCallback(
		() => enabled && room !== undefined && fluxerVoiceRoomVideoFrozen(room, track),
		[enabled, room, track],
	);
	return useSyncExternalStore(subscribe, getSnapshot, getSnapshot);
}

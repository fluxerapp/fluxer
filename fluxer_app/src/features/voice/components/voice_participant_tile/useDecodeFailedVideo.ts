// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type Participant,
	ParticipantEvent,
	type RemoteTrackPublication,
	type Room,
} from '@app/features/voice/call/CallModel';
import {fluxerVoiceRoomVideoDecodeFailed} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCallRoom';
import {useCallback, useSyncExternalStore} from 'react';

export function useDecodeFailedVideo({
	room,
	participant,
	publication,
	enabled,
}: {
	room: Room | undefined;
	participant: Participant;
	publication: RemoteTrackPublication | null | undefined;
	enabled: boolean;
}): boolean {
	const subscribe = useCallback(
		(listener: () => void) => {
			if (!enabled) return () => {};
			participant.on(ParticipantEvent.TrackStreamStateChanged, listener);
			participant.on(ParticipantEvent.TrackSubscribed, listener);
			participant.on(ParticipantEvent.TrackUnsubscribed, listener);
			return () => {
				participant.off(ParticipantEvent.TrackStreamStateChanged, listener);
				participant.off(ParticipantEvent.TrackSubscribed, listener);
				participant.off(ParticipantEvent.TrackUnsubscribed, listener);
			};
		},
		[enabled, participant],
	);
	const getSnapshot = useCallback(
		() => enabled && room !== undefined && fluxerVoiceRoomVideoDecodeFailed(room, publication?.track),
		[enabled, publication, room],
	);
	return useSyncExternalStore(subscribe, getSnapshot, getSnapshot);
}

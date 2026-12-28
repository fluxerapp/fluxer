// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Room} from '@app/features/voice/call/CallModel';
import {Room as LiveKitRoom} from 'livekit-client';

export function liveKitCallRoom(room: LiveKitRoom): Room {
	return room as unknown as Room;
}

export function liveKitRoomOf(room: Room | null | undefined): LiveKitRoom | null {
	return room instanceof LiveKitRoom ? room : null;
}

export function liveKitPublisherTransceivers(room: Room | null): Array<RTCRtpTransceiver> {
	return liveKitRoomOf(room)?.engine?.pcManager?.publisher?.getTransceivers() ?? [];
}

export function liveKitSubscriberTransportPresent(room: Room | null): boolean {
	return liveKitRoomOf(room)?.engine?.pcManager?.subscriber != null;
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {isStreamRoomName} from '@app/api/infrastructure/FluxerVoiceService';
import type {RoomListing} from '@app/api/infrastructure/ILiveKitService';

export async function drainRoomsSettled(
	listing: RoomListing | null,
	relocateStream: (room: string) => Promise<void>,
): Promise<boolean> {
	if (listing === null || listing.unlisted > 0) return false;
	const busy = listing.rooms.filter((room) => room.numParticipants > 0);
	if (busy.length === 0) return true;
	if (busy.every((room) => isStreamRoomName(room.name))) {
		await Promise.all(busy.map((room) => relocateStream(room.name)));
	}
	return false;
}

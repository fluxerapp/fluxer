// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Room} from '@app/features/voice/call/CallModel';
import {liveKitCallRoom, liveKitRoomOf} from '@app/features/voice/engine/livekit/LiveKitCallRoom';
import type {LiveKitRoomOptions} from '@app/features/voice/engine/livekit/LiveKitRoomFactory';
import {VoiceMeshEngine, type VoiceMeshTarget} from '@app/features/voice/engine/mesh/VoiceMeshEngine';
import {Room as LiveKitRoom, RoomEvent} from 'livekit-client';

const meshRooms = new WeakSet<Room>();

export function createVoiceMeshRoom(roomOptions: LiveKitRoomOptions, target: VoiceMeshTarget): Room {
	const liveKitRoom = new LiveKitRoom({
		...roomOptions,
		dynacast: false,
		e2ee: undefined,
		encryption: undefined,
		publishDefaults: {...roomOptions.publishDefaults, simulcast: false, backupCodec: false},
		createEngine: (options) => new VoiceMeshEngine(options, target),
	});
	liveKitRoom.on(RoomEvent.Connected, () => {
		if (liveKitRoom.engine instanceof VoiceMeshEngine) liveKitRoom.engine.start(liveKitRoom);
	});
	const room = liveKitCallRoom(liveKitRoom);
	meshRooms.add(room);
	return room;
}

export function isVoiceMeshRoom(room: Room): boolean {
	return meshRooms.has(room);
}

export function holdVoiceMeshConversion(room: Room | null, held: boolean): void {
	const engine = liveKitRoomOf(room)?.engine;
	if (engine instanceof VoiceMeshEngine) engine.holdConversion(held);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import CallClock from '@app/features/mods/extras/CallClock';
import CallGarden from '@app/features/mods/garden/CallGarden';
import CallBossFight from '@app/features/mods/quest/CallBossFight';
import Clan from '@app/features/mods/quest/Clan';
import TeamGame from '@app/features/mods/quest/TeamGame';
import {startSoundboardPickerKeybind} from '@app/features/voice/components/soundboard/SoundboardPickerModal';
import {startVoiceViewerWakeLock} from '@app/features/voice/engine/VoiceViewerWakeLockBinding';
import {useElectronScreenSharePicker} from '@app/features/voice/hooks/useElectronScreenSharePicker';
import {startScreenSharePiPController} from '@app/features/voice/state/ScreenSharePiPController';
import {startScreenSharePreviewUploader} from '@app/features/voice/state/ScreenSharePreviewUploader';
import {RoomAudioRenderer, type RoomAudioRendererProps, RoomContext} from '@livekit/components-react';
import type {Room} from 'livekit-client';
import type React from 'react';
import {useEffect} from 'react';

export {LocalParticipantControls} from '@app/features/voice/components/voice_connection_status/LocalParticipantControls';
export {
	noteFluxerVoiceClientGrant,
	prewarmFluxerVoiceClient,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoom';
export {default as MediaEngine} from '@app/features/voice/engine/MediaEngineFacade';

const RemoteAudioRenderer: React.ComponentType<RoomAudioRendererProps & {'data-flx'?: string}> = RoomAudioRenderer;

let nextRoomAudioKey = 0;
const roomAudioKeys = new WeakMap<Room, number>();

function roomAudioKey(room: Room): number {
	let key = roomAudioKeys.get(room);
	if (key === undefined) {
		key = nextRoomAudioKey++;
		roomAudioKeys.set(room, key);
	}
	return key;
}

export function VoiceRoomAudio({room}: {room: Room | null}): React.ReactElement | null {
	if (room === null) return null;
	return (
		<RoomContext.Provider value={room} key={roomAudioKey(room)}>
			<RemoteAudioRenderer data-flx="app.app.app-wrapper.room-audio-renderer" />
		</RoomContext.Provider>
	);
}

export function VoiceRuntimeEffects(): null {
	useElectronScreenSharePicker();
	useEffect(() => startScreenSharePiPController(), []);
	useEffect(() => startScreenSharePreviewUploader(), []);
	useEffect(() => startVoiceViewerWakeLock(), []);
	useEffect(() => startSoundboardPickerKeybind(), []);
	useEffect(() => CallGarden.start(), []);
	useEffect(() => CallClock.start(), []);
	useEffect(() => CallBossFight.start(), []);
	useEffect(() => TeamGame.start(), []);
	useEffect(() => Clan.start(), []);
	return null;
}

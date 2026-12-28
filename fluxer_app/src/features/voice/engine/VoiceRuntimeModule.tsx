// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Room} from '@app/features/voice/call/CallModel';
import {startSoundboardPickerKeybind} from '@app/features/voice/components/soundboard/SoundboardPickerModal';
import {LiveKitRoomAudio} from '@app/features/voice/engine/livekit/LiveKitCallComponents';
import {startVoiceViewerWakeLock} from '@app/features/voice/engine/VoiceViewerWakeLockBinding';
import {useElectronScreenSharePicker} from '@app/features/voice/hooks/useElectronScreenSharePicker';
import {startScreenSharePiPController} from '@app/features/voice/state/ScreenSharePiPController';
import {startScreenSharePreviewUploader} from '@app/features/voice/state/ScreenSharePreviewUploader';
import type React from 'react';
import {useEffect} from 'react';

export {LocalParticipantControls} from '@app/features/voice/components/voice_connection_status/LocalParticipantControls';
export {
	noteFluxerVoiceClientGrant,
	prewarmFluxerVoiceClient,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoom';
export {default as MediaEngine} from '@app/features/voice/engine/MediaEngineFacade';

export function VoiceRoomAudio({room}: {room: Room | null}): React.ReactElement | null {
	if (room === null) return null;
	return <LiveKitRoomAudio room={room} data-flx="app.app.app-wrapper.live-kit-room-audio" />;
}

export function VoiceRuntimeEffects(): null {
	useElectronScreenSharePicker();
	useEffect(() => startScreenSharePiPController(), []);
	useEffect(() => startScreenSharePreviewUploader(), []);
	useEffect(() => startVoiceViewerWakeLock(), []);
	useEffect(() => startSoundboardPickerKeybind(), []);
	return null;
}

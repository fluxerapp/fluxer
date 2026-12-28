// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Room} from '@app/features/voice/call/CallModel';
import {
	getLocalCameraPublications,
	getLocalPublicationMediaStreamTrack,
} from '@app/features/voice/engine/VoiceTrackPublicationUtils';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {voiceDeviceManager} from '@app/features/voice/utils/VoiceDeviceManager';

function readActiveCameraDeviceId(room: Room): string | null {
	const participant = room.localParticipant;
	if (!participant) return null;
	const publication = getLocalCameraPublications(participant)[0];
	if (!publication) return null;
	const track = getLocalPublicationMediaStreamTrack(publication);
	if (!track || track.readyState === 'ended') return null;
	return track.getSettings().deviceId ?? null;
}

export function bindCameraDeviceSync(room: Room, recapture: () => void): () => void {
	let savedDeviceWasListed: boolean | null = null;
	return voiceDeviceManager.subscribe((state) => {
		const savedDeviceId = VoiceSettings.getVideoDeviceId();
		if (state.videoDevices.length === 0 || !savedDeviceId || savedDeviceId === 'default') {
			savedDeviceWasListed = null;
			return;
		}
		const listed = state.videoDevices.some((device) => device.deviceId === savedDeviceId);
		const returned = listed && savedDeviceWasListed === false;
		savedDeviceWasListed = listed;
		if (!returned) return;
		const activeDeviceId = readActiveCameraDeviceId(room);
		if (activeDeviceId === null || activeDeviceId === savedDeviceId) return;
		recapture();
	});
}

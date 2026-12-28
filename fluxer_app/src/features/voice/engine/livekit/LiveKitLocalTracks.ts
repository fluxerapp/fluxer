// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	AudioCaptureOptions,
	LocalAudioTrack,
	LocalTrack,
	LocalTrackFactory,
	LocalVideoTrack,
	VideoCaptureOptions,
} from '@app/features/voice/call/CallModel';
import {
	createLocalAudioTrack,
	createLocalVideoTrack,
	type AudioCaptureOptions as LiveKitAudioCaptureOptions,
	LocalAudioTrack as LiveKitLocalAudioTrack,
	LocalTrack as LiveKitLocalTrack,
	LocalVideoTrack as LiveKitLocalVideoTrack,
	type VideoCaptureOptions as LiveKitVideoCaptureOptions,
} from 'livekit-client';

function audioTrack(track: LiveKitLocalAudioTrack): LocalAudioTrack {
	return track as unknown as LocalAudioTrack;
}

function videoTrack(track: LiveKitLocalVideoTrack): LocalVideoTrack {
	return track as unknown as LocalVideoTrack;
}

export const liveKitLocalTracks = Object.freeze<LocalTrackFactory>({
	owns: (track: LocalTrack) => (track as unknown) instanceof LiveKitLocalTrack,
	createLocalAudioTrack: async (options?: AudioCaptureOptions) =>
		audioTrack(await createLocalAudioTrack(options as LiveKitAudioCaptureOptions | undefined)),
	createLocalVideoTrack: async (options?: VideoCaptureOptions) =>
		videoTrack(await createLocalVideoTrack(options as LiveKitVideoCaptureOptions | undefined)),
	localAudioTrack: (mediaStreamTrack, constraints, userProvidedTrack) =>
		audioTrack(new LiveKitLocalAudioTrack(mediaStreamTrack, constraints, userProvidedTrack)),
	localVideoTrack: (mediaStreamTrack, constraints, userProvidedTrack) =>
		videoTrack(new LiveKitLocalVideoTrack(mediaStreamTrack, constraints, userProvidedTrack)),
});

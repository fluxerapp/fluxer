// SPDX-License-Identifier: AGPL-3.0-or-later

import assert from 'node:assert/strict';
import {Logger} from '@app/features/platform/utils/AppLogger';
import type {Room} from '@app/features/voice/call/CallModel';
import {liveKitCallRoom} from '@app/features/voice/engine/livekit/LiveKitCallRoom';
import {createE2EEKeyProvider, createE2EEWorker} from '@app/features/voice/engine/livekit/VoiceE2EEKeyProvider';
import {getSharedVoiceAudioContext} from '@app/features/voice/engine/VoiceSharedAudioContext';
import {getRoomVideoPublishDefaults} from '@app/features/voice/utils/CodecCapabilityDetector';
import {getH264HardwareProfilesSync} from '@app/features/voice/utils/GpuEncoderCapabilities';
import {
	getVideoDecoderExclusionsSync,
	loadVideoDecoderExclusions,
} from '@app/features/voice/utils/VideoDecoderCapabilities';
import {getScreenShareBitrateCeilingBps} from '@app/features/voice/utils/VideoQualityEntitlement';
import {type ExternalE2EEKeyProvider, Room as LiveKitRoom, type RoomOptions} from 'livekit-client';

const logger = new Logger('LiveKitRoomFactory');
const VIDEO_DECODER_EXCLUSION_TIMEOUT_MS = 500;

export type LiveKitDecoderExclusions = RoomOptions['subscriberVideoCodecExclusions'];

export type LiveKitRoomOptions = RoomOptions;

export interface LiveKitRoomSetup {
	readonly roomOptions: LiveKitRoomOptions;
	readonly e2eeKeyProvider: ExternalE2EEKeyProvider | null;
	readonly e2eeWorker: Worker | null;
}

export async function loadLiveKitDecoderExclusions(): Promise<LiveKitDecoderExclusions> {
	let timeoutId: NodeJS.Timeout | undefined;
	const timeout = new Promise<null>((resolve) => {
		timeoutId = setTimeout(() => resolve(null), VIDEO_DECODER_EXCLUSION_TIMEOUT_MS);
	});
	try {
		await Promise.race([loadVideoDecoderExclusions(), timeout]);
	} finally {
		if (timeoutId !== undefined) {
			clearTimeout(timeoutId);
		}
	}
	const exclusions = getVideoDecoderExclusionsSync();
	return exclusions && exclusions.length > 0 ? exclusions : undefined;
}

function createWebAudioMixOption(): RoomOptions['webAudioMix'] {
	const audioContext = getSharedVoiceAudioContext();
	if (audioContext) {
		assert.notEqual(audioContext.state, 'closed', 'shared voice AudioContext handed to LiveKit must not be closed');
		return {audioContext};
	}
	return true;
}

function createRoomPublishDefaults(): RoomOptions['publishDefaults'] {
	return {
		screenShareEncoding: {
			maxBitrate: getScreenShareBitrateCeilingBps(),
			maxFramerate: 30,
			priority: 'high',
		},
		...getRoomVideoPublishDefaults(),
	};
}

export function createLiveKitRoomSetup(
	e2eeKey: string | null,
	subscriberVideoCodecExclusions: LiveKitDecoderExclusions,
): LiveKitRoomSetup {
	const roomOptions: RoomOptions = {
		adaptiveStream: false,
		dynacast: true,
		webAudioMix: createWebAudioMixOption(),
		publishDefaults: createRoomPublishDefaults(),
		subscriberVideoCodecExclusions,
		h264HardwareProfiles: getH264HardwareProfilesSync()?.profiles,
	};
	let e2eeKeyProvider: ExternalE2EEKeyProvider | null = null;
	let e2eeWorker: Worker | null = null;
	if (e2eeKey) {
		try {
			e2eeKeyProvider = createE2EEKeyProvider();
			e2eeWorker = createE2EEWorker();
			roomOptions.e2ee = {keyProvider: e2eeKeyProvider, worker: e2eeWorker};
		} catch (error) {
			logger.error('Failed to construct E2EE key provider/worker', error);
			e2eeWorker?.terminate();
			e2eeKeyProvider = null;
			e2eeWorker = null;
		}
	}
	return {roomOptions, e2eeKeyProvider, e2eeWorker};
}

export function createLiveKitRoom(roomOptions: LiveKitRoomOptions): Room {
	return liveKitCallRoom(new LiveKitRoom(roomOptions));
}

export function createRegionHotSwapRoomOptions(): LiveKitRoomOptions {
	const cachedExclusions = getVideoDecoderExclusionsSync();
	return {
		adaptiveStream: false,
		dynacast: true,
		webAudioMix: createWebAudioMixOption(),
		publishDefaults: createRoomPublishDefaults(),
		subscriberVideoCodecExclusions: cachedExclusions && cachedExclusions.length > 0 ? cachedExclusions : undefined,
	};
}

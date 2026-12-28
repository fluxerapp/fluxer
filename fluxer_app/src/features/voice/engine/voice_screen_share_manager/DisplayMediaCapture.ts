// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import type {ScreenShareCaptureOptions} from '@app/features/voice/call/CallModel';
import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import {
	type CapturedScreenShareTracks,
	type DisplayScreenShareCaptureContext,
	stopMediaTrack,
	stopUnselectedStreamTracks,
} from '@app/features/voice/engine/voice_screen_share_manager/shared';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {SCREEN_SHARE_AUDIO_CAPTURE_CONSTRAINTS} from '@app/features/voice/utils/AudioPublishOptions';
import {
	isNativeBridgeAudioTrack,
	rememberCapturedDisplayAudioTrack,
} from '@app/features/voice/utils/NativeAudioCaptureBridge';
import {ScreenShareAudioCaptureError} from '@app/features/voice/utils/ScreenShareAudioCaptureError';
import {showScreenShareAudioUnavailableToast} from '@app/features/voice/utils/ScreenShareAudioNotice';
import {resolveScreenShareCursorCapture} from '@app/features/voice/utils/ScreenShareOptions';

const logger = new Logger('DisplayMediaCapture');

type DisplayMediaVideoConstraints = MediaTrackConstraints & {
	cursor?: 'always' | 'motion' | 'never';
	displaySurface?: 'browser' | 'monitor' | 'window';
};
type DisplayMediaAudioConstraints = MediaTrackConstraints & {
	restrictOwnAudio?: boolean;
	suppressLocalAudioPlayback?: boolean;
};
function resolveDisplayMediaCursorCapture(
	displaySurface: DisplayMediaVideoConstraints['displaySurface'],
): 'always' | 'motion' | 'never' {
	return resolveScreenShareCursorCapture(
		isFluxerVoiceCaptureActive() ? VoiceSettings.screenShareCursor : 'auto',
		displaySurface,
	);
}

function getDisplayMediaOptions(options?: ScreenShareCaptureOptions): DisplayMediaStreamOptions {
	let videoConstraints: MediaTrackConstraints | boolean = options?.video ?? true;
	const resolution = options?.resolution;
	if (resolution && resolution.width > 0 && resolution.height > 0) {
		videoConstraints = typeof videoConstraints === 'boolean' ? {} : videoConstraints;
		videoConstraints = {
			...videoConstraints,
			width: {ideal: resolution.width},
			height: {ideal: resolution.height},
			frameRate: {ideal: resolution.frameRate, max: resolution.frameRate},
		};
	}
	const base = (typeof videoConstraints === 'boolean' ? {} : videoConstraints) as DisplayMediaVideoConstraints;
	videoConstraints = {
		...base,
		cursor: base.cursor ?? resolveDisplayMediaCursorCapture(base.displaySurface),
	} as MediaTrackConstraints;
	let audioConstraints: DisplayMediaStreamOptions['audio'] = options?.audio ?? false;
	if (audioConstraints) {
		const baseAudio = typeof audioConstraints === 'object' ? audioConstraints : {};
		audioConstraints = {
			...baseAudio,
			...SCREEN_SHARE_AUDIO_CAPTURE_CONSTRAINTS,
			...(options?.restrictOwnAudio === true ? {restrictOwnAudio: true} : {}),
			...(options?.suppressLocalAudioPlayback === true ? {suppressLocalAudioPlayback: true} : {}),
		} as DisplayMediaAudioConstraints;
	}
	return {
		audio: audioConstraints,
		video: videoConstraints,
		controller: options?.controller,
		selfBrowserSurface: options?.selfBrowserSurface,
		surfaceSwitching: options?.surfaceSwitching,
		systemAudio: options?.systemAudio,
		windowAudio: options?.windowAudio,
		monitorTypeSurfaces: options?.monitorTypeSurfaces,
		preferCurrentTab: options?.preferCurrentTab,
	} as DisplayMediaStreamOptions;
}

function capturesWholeScreen(stream: MediaStream): boolean {
	return stream.getVideoTracks()[0]?.getSettings().displaySurface === 'monitor';
}

function dropWholeScreenAudio(stream: MediaStream): boolean {
	if (!isFluxerVoiceCaptureActive() || !capturesWholeScreen(stream)) return false;
	const browserAudioTracks = stream.getAudioTracks().filter((track) => !isNativeBridgeAudioTrack(track));
	if (browserAudioTracks.length === 0) return false;
	for (const track of browserAudioTracks) {
		stream.removeTrack(track);
		stopMediaTrack(track);
	}
	rememberCapturedDisplayAudioTrack(browserAudioTracks[0], true);
	logger.warn('Whole screen audio from the browser includes the call itself, sharing video only');
	showScreenShareAudioUnavailableToast('web-whole-screen-audio');
	return true;
}

export function withWholeScreenAudioGuard(options: ScreenShareCaptureOptions): ScreenShareCaptureOptions {
	return {...options, onDisplayMediaStream: dropWholeScreenAudio};
}

export async function createDisplayScreenShareTracks(
	options?: ScreenShareCaptureOptions,
	captureContext?: DisplayScreenShareCaptureContext,
): Promise<CapturedScreenShareTracks> {
	if (!navigator.mediaDevices.getDisplayMedia) {
		throw new Error('getDisplayMedia not supported');
	}
	const displayMediaOptions = getDisplayMediaOptions(options);
	const stream = await navigator.mediaDevices.getDisplayMedia(displayMediaOptions);
	try {
		const droppedAudio = dropWholeScreenAudio(stream);
		const videoTrack = stream.getVideoTracks()[0];
		if (!videoTrack) {
			throw new Error('No video track found in screen share capture');
		}
		if (options?.contentHint) {
			videoTrack.contentHint = options.contentHint;
		}
		const capturedAudioTrack = stream.getAudioTracks()[0];
		const audioTrack = capturedAudioTrack?.readyState === 'live' ? capturedAudioTrack : undefined;
		if (!droppedAudio) {
			rememberCapturedDisplayAudioTrack(capturedAudioTrack, Boolean(capturedAudioTrack) && !audioTrack);
		}
		if (captureContext?.requireAudio && !audioTrack) {
			throw new ScreenShareAudioCaptureError({
				sourceId: captureContext.sourceId,
				reason: 'required-audio-track-missing',
				detail: 'display capture completed without the requested native audio track',
			});
		}
		stopUnselectedStreamTracks(stream, [videoTrack, audioTrack]);
		return {
			videoTrack,
			audioTrack,
			displayCapture: captureContext,
		};
	} catch (error) {
		stream.getTracks().forEach(stopMediaTrack);
		throw error;
	}
}

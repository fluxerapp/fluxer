// SPDX-License-Identifier: AGPL-3.0-or-later

import {LimitResolver} from '@app/features/app/utils/LimitResolverAdapter';
import {isLimitToggleEnabled} from '@app/features/app/utils/LimitUtils';
import {
	activeFluxerVoiceQualityLimits,
	isActiveRoomFluxerVoice,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {isActiveVoiceChannelP2p} from '@app/features/voice/state/ChannelP2pStatus';
import {
	BASE_VIDEO_QUALITY_CAPS,
	FULL_VIDEO_QUALITY_CAPS,
	type VideoQualityCaps,
} from '@app/features/voice/utils/VideoQualityCaps';
import {MAX_SCREEN_SHARE_BITRATE} from '@fluxer/constants/src/LimitConstants';
import {
	resolveVoiceMediaCaps,
	type VoiceMediaCaps,
	type VoiceMediaCapsResolver,
} from '@fluxer/limits/src/VoiceMediaCaps';
import type {FluxerVoiceQualityLimits, FluxerVoiceSourceQuality} from '@fluxer/voice_client/livekit';

const WIDE_ASPECT_HEIGHT = 9;
const WIDE_ASPECT_WIDTH = 16;

function fluxerVoiceLimitResolver(): VoiceMediaCapsResolver | null {
	if (!isActiveRoomFluxerVoice()) return null;
	const guildId = globalThis.window?._mediaEngine?.guildId ?? null;
	return (key, fallback) => LimitResolver.resolve({key, fallback, context: {guildId}});
}

export function fluxerVoiceSourceMaxHeight(source: FluxerVoiceSourceQuality): number | null {
	const fromPixels =
		source.maxPixels === null
			? null
			: Math.round(Math.sqrt((source.maxPixels * WIDE_ASPECT_HEIGHT) / WIDE_ASPECT_WIDTH));
	const fromEdge =
		source.maxLongEdge === null ? null : Math.round((source.maxLongEdge * WIDE_ASPECT_HEIGHT) / WIDE_ASPECT_WIDTH);
	if (fromPixels === null) return fromEdge;
	return fromEdge === null ? fromPixels : Math.min(fromPixels, fromEdge);
}

export function fluxerVoiceServerMediaCaps(
	limits: FluxerVoiceQualityLimits | null,
	fallback: VoiceMediaCaps,
): VoiceMediaCaps {
	const screen = limits?.screen ?? null;
	const camera = limits?.camera ?? null;
	return {
		screen_max_bitrate_bps: screen?.maxBitrateBps || fallback.screen_max_bitrate_bps,
		screen_max_framerate: screen?.maxFramerate || fallback.screen_max_framerate,
		screen_max_height: (screen === null ? null : fluxerVoiceSourceMaxHeight(screen)) ?? fallback.screen_max_height,
		camera_max_framerate: camera?.maxFramerate || fallback.camera_max_framerate,
		camera_max_height: (camera === null ? null : fluxerVoiceSourceMaxHeight(camera)) ?? fallback.camera_max_height,
	};
}

export function getFluxerVoiceMediaCaps(): VoiceMediaCaps | null {
	const resolve = fluxerVoiceLimitResolver();
	if (resolve === null) return null;
	const mirror = resolveVoiceMediaCaps(resolve);
	const server = activeFluxerVoiceQualityLimits();
	return server === null ? mirror : fluxerVoiceServerMediaCaps(server, mirror);
}

export function hasHigherVideoQuality(): boolean {
	const fluxerVoiceResolve = fluxerVoiceLimitResolver();
	if (fluxerVoiceResolve !== null) {
		return isLimitToggleEnabled(
			{feature_higher_video_quality: fluxerVoiceResolve('feature_higher_video_quality', 0)},
			'feature_higher_video_quality',
		);
	}
	return (
		isActiveVoiceChannelP2p() ||
		isLimitToggleEnabled(
			{
				feature_higher_video_quality: LimitResolver.resolve({
					key: 'feature_higher_video_quality',
					fallback: 0,
				}),
			},
			'feature_higher_video_quality',
		)
	);
}

export function getVideoQualityCaps(): VideoQualityCaps {
	const fluxerVoice = getFluxerVoiceMediaCaps();
	if (fluxerVoice !== null) {
		return {
			screenShareMaxHeight: fluxerVoice.screen_max_height,
			screenShareMaxFrameRate: fluxerVoice.screen_max_framerate,
			cameraMaxHeight: fluxerVoice.camera_max_height,
		};
	}
	if (hasHigherVideoQuality()) return FULL_VIDEO_QUALITY_CAPS;
	return {
		screenShareMaxHeight: LimitResolver.resolve({
			key: 'max_screen_share_resolution',
			fallback: BASE_VIDEO_QUALITY_CAPS.screenShareMaxHeight,
		}),
		screenShareMaxFrameRate: LimitResolver.resolve({
			key: 'max_screen_share_frame_rate',
			fallback: BASE_VIDEO_QUALITY_CAPS.screenShareMaxFrameRate,
		}),
		cameraMaxHeight: LimitResolver.resolve({
			key: 'max_camera_resolution',
			fallback: BASE_VIDEO_QUALITY_CAPS.cameraMaxHeight,
		}),
	};
}

export function getScreenShareBitrateCeilingBps(): number {
	const fluxerVoice = getFluxerVoiceMediaCaps();
	if (fluxerVoice !== null) return fluxerVoice.screen_max_bitrate_bps;
	return LimitResolver.resolve({key: 'max_screen_share_bitrate', fallback: MAX_SCREEN_SHARE_BITRATE});
}

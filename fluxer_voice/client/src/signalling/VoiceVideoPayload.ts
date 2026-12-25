// SPDX-License-Identifier: AGPL-3.0-or-later

import invariant from 'tiny-invariant';
import type {SSRC} from '../protocol/MediaEngineTypes';
import type {VideoSendPayload, VideoStream, VideoStreamPayload} from '../protocol/VoiceProtocol';

export interface VoiceVideoPayloadValues {
	readonly audioSsrc: SSRC;
	readonly videoSsrc: SSRC;
	readonly rtxSsrc: SSRC | null;
	readonly streams: ReadonlyArray<VideoStream> | null;
}

export function buildVoiceVideoSendPayload(data: VoiceVideoPayloadValues): VideoSendPayload {
	if (data.videoSsrc === 0) {
		invariant(data.rtxSsrc == null, 'cleared voice video payload must not include RTX');
		invariant(
			data.streams == null || data.streams.length === 0,
			'cleared voice video payload must not include streams',
		);
		return {
			audio_ssrc: data.audioSsrc,
			video_ssrc: 0,
			rtx_ssrc: 0,
			streams: [],
		};
	}
	invariant(data.streams != null, 'published voice video payload must include streams');
	invariant(data.streams.length > 0, 'published voice video payload streams must be non-empty');
	invariant(data.rtxSsrc != null, 'published voice video payload must include RTX');
	return {
		audio_ssrc: data.audioSsrc,
		video_ssrc: data.videoSsrc,
		rtx_ssrc: data.rtxSsrc,
		streams: data.streams.map(buildVoiceVideoStreamPayload),
	};
}

function buildVoiceVideoStreamPayload(stream: VideoStream): VideoStreamPayload {
	invariant(stream.rtxSsrc != null, 'published voice video stream must include RTX');
	return {
		type: stream.type,
		rid: stream.rid,
		ssrc: stream.ssrc,
		rtx_ssrc: stream.rtxSsrc,
		active: stream.active,
		quality: stream.quality,
	};
}

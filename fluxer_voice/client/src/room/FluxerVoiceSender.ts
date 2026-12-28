// SPDX-License-Identifier: AGPL-3.0-or-later

import {EventEmitter} from 'eventemitter3';
import {MAX_VIDEO_FRAME_RATE} from '../internal/VideoCaptureLimits';
import type {PumpVideoEncoding} from '../media/MediaPumpProtocol';
import {videoContentHintOf, videoScalabilityModeOf} from '../media/WebCodecsVideoConfig';
import {
	VOICE_OPUS_CODEC_PARAMETERS,
	VOICE_VIDEO_CODEC_PROTOCOL_TABLE,
	type VoiceVideoCodecInternalName,
} from '../protocol/VoiceCodecContract.generated';

const VIDEO_CLOCK_RATE = 90_000;
const OPUS_CLOCK_RATE = 48_000;
const OPUS_CHANNELS = 2;

export interface FluxerVoiceSenderEvents {
	rateLowered: (frameRate: number) => void;
	rateReset: () => void;
}

export interface FluxerVoiceSenderHost {
	readonly kind: 'audio' | 'video';
	readonly videoCodec: () => VoiceVideoCodecInternalName | null;
	readonly replaced: () => void;
	readonly sourceSwapped: () => void;
	readonly parametersChanged: () => void;
}

function copyParameters(parameters: RTCRtpSendParameters): RTCRtpSendParameters {
	return {
		...parameters,
		encodings: parameters.encodings.map((encoding) => ({...encoding})),
		codecs: parameters.codecs.map((codec) => ({...codec})),
	};
}

type ScalableEncodingParameters = RTCRtpEncodingParameters & {readonly scalabilityMode?: string};

function positiveOrNull(value: number | undefined): number | null {
	return value != null && Number.isFinite(value) && value > 0 ? value : null;
}

export function fluxerVoiceVideoEncoding(
	parameters: RTCRtpSendParameters,
	track: Pick<MediaStreamTrack, 'contentHint'> | null,
	grantedFramerate: number | null,
): PumpVideoEncoding {
	const encoding: ScalableEncodingParameters | undefined = parameters.encodings[0];
	const ceiling = Math.min(grantedFramerate ?? MAX_VIDEO_FRAME_RATE, MAX_VIDEO_FRAME_RATE);
	const requested = positiveOrNull(encoding?.maxFramerate);
	const scale = positiveOrNull(encoding?.scaleResolutionDownBy);
	return {
		maxBitrateBps: positiveOrNull(encoding?.maxBitrate),
		maxFramerate: Math.min(requested ?? ceiling, ceiling),
		scaleResolutionDownBy: scale == null ? null : Math.max(1, scale),
		scalabilityMode: videoScalabilityModeOf(encoding?.scalabilityMode),
		contentHint: videoContentHintOf(track),
	};
}

export type FluxerVoiceSenderHandle = Pick<FluxerVoiceSender, 'on' | 'off'>;

export class FluxerVoiceSender extends EventEmitter<FluxerVoiceSenderEvents> {
	readonly gatesMutedCapture = true;
	private parameters: RTCRtpSendParameters;

	constructor(
		private trackValue: MediaStreamTrack | null,
		encodings: ReadonlyArray<RTCRtpEncodingParameters>,
		private readonly host: FluxerVoiceSenderHost,
	) {
		super();
		this.parameters = {
			transactionId: '',
			encodings: encodings.map((encoding) => ({...encoding})),
			codecs: [],
			headerExtensions: [],
			rtcp: {},
		};
	}

	get track(): MediaStreamTrack | null {
		return this.trackValue;
	}

	replaceTrack(track: MediaStreamTrack | null): Promise<void> {
		if (track !== this.trackValue) {
			this.trackValue = track;
			this.host.replaced();
		}
		this.host.sourceSwapped();
		return Promise.resolve();
	}

	getParameters(): RTCRtpSendParameters {
		return {...copyParameters(this.parameters), codecs: this.codecs()};
	}

	setParameters(parameters: RTCRtpSendParameters): Promise<void> {
		this.parameters = copyParameters(parameters);
		this.host.parametersChanged();
		return Promise.resolve();
	}

	getStats(): Promise<RTCStatsReport> {
		return Promise.resolve(new Map() as RTCStatsReport);
	}

	lowerRate(frameRate: number): void {
		this.emit('rateLowered', frameRate);
	}

	resetRate(): void {
		this.emit('rateReset');
	}

	private codecs(): Array<RTCRtpCodecParameters> {
		if (this.host.kind === 'audio') {
			return [
				{
					mimeType: 'audio/opus',
					clockRate: OPUS_CLOCK_RATE,
					channels: OPUS_CHANNELS,
					payloadType: VOICE_OPUS_CODEC_PARAMETERS.payload_type,
				},
			];
		}
		const codec = this.host.videoCodec();
		if (codec == null) {
			return [];
		}
		const row = VOICE_VIDEO_CODEC_PROTOCOL_TABLE[codec];
		return [{mimeType: `video/${row.protocolName}`, clockRate: VIDEO_CLOCK_RATE, payloadType: row.payloadType}];
	}
}

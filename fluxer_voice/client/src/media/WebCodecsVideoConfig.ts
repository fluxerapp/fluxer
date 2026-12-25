// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	MediaEngineVideoContentHint,
	MediaEngineVideoScalabilityMode,
	MediaEngineVideoSource,
} from '../internal/MediaBridgeProtocolTypes';
import {clampVideoFrameRate, fitWithinPixelBudget} from '../internal/VideoCaptureLimits';
import {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';
import {type VideoCodecLevelInput, WEB_VIDEO_DECODER_LEVEL_INPUT, webCodecsVideoCodecString} from './VideoCodecLevels';

const WebCodecsBitstreamFormat = Object.freeze({
	ANNEX_B: 'annexb',
} as const);

type WebCodecsBitstreamFormat = (typeof WebCodecsBitstreamFormat)[keyof typeof WebCodecsBitstreamFormat];

interface HEVCEncoderOptions {
	readonly format: WebCodecsBitstreamFormat;
}

export interface HEVCVideoEncoderConfig extends VideoEncoderConfig {
	readonly hevc: HEVCEncoderOptions;
}

export type WebCodecsVideoEncoderConfig = VideoEncoderConfig | HEVCVideoEncoderConfig;

export interface WebVideoEncoderSettings {
	readonly codec: VoiceVideoCodecInternalName;
	readonly width: number;
	readonly height: number;
	readonly bitrateBps: number;
	readonly framerate: number;
	readonly scalabilityMode: MediaEngineVideoScalabilityMode | null;
	readonly contentHint: MediaEngineVideoContentHint | null;
	readonly hardwareAcceleration: VideoEncoderHardwarePreference;
	readonly bitrateMode: VideoEncoderRateMode;
	readonly levelCeiling?: VideoCodecLevelInput;
}

export type VideoEncoderRateMode = 'constant' | 'variable';

const VIDEO_ENCODER_RATE_MODES: ReadonlyArray<VideoEncoderRateMode> = Object.freeze(['constant', 'variable']);

export type VideoEncoderHardwarePreference = 'prefer-hardware' | 'no-preference' | 'prefer-software';

export const VIDEO_ENCODER_HARDWARE_PREFERENCES: ReadonlyArray<VideoEncoderHardwarePreference> = Object.freeze([
	'prefer-hardware',
	'no-preference',
]);

const LOW_RESOLUTION_ENCODER_PREFERENCES: ReadonlyArray<VideoEncoderHardwarePreference> = Object.freeze([
	'prefer-software',
	'prefer-hardware',
	'no-preference',
]);

const SOFTWARE_BELOW_HEIGHT = 360;
const AV1_SOFTWARE_BELOW_HEIGHT = 270;

export function videoEncoderHardwarePreferences(
	codec: VoiceVideoCodecInternalName,
	height: number,
): ReadonlyArray<VideoEncoderHardwarePreference> {
	const softwareBelow = codec === VoiceVideoCodecInternalName.AV1 ? AV1_SOFTWARE_BELOW_HEIGHT : SOFTWARE_BELOW_HEIGHT;
	return height < softwareBelow ? LOW_RESOLUTION_ENCODER_PREFERENCES : VIDEO_ENCODER_HARDWARE_PREFERENCES;
}

export interface VideoEncoderSupportProbe {
	readonly isConfigSupported?: (config: VideoEncoderConfig) => Promise<VideoEncoderSupport>;
}

export interface VideoEncoderKind {
	readonly hardwareAcceleration: VideoEncoderHardwarePreference;
	readonly bitrateMode: VideoEncoderRateMode;
}

export interface VideoEncoderSetup extends VideoEncoderKind {
	readonly scalabilityMode: MediaEngineVideoScalabilityMode | null;
}

export const VideoEncoderSetupOrder = Object.freeze({
	RATE_MODE_FIRST: 'rateModeFirst',
	HARDWARE_FIRST: 'hardwareFirst',
} as const);

export type VideoEncoderSetupOrder = (typeof VideoEncoderSetupOrder)[keyof typeof VideoEncoderSetupOrder];

const HARDWARE_FIRST_ABOVE_HEIGHT = 360;

export function videoEncoderSetupOrder(height: number, underPressure: boolean): VideoEncoderSetupOrder {
	return underPressure && height > HARDWARE_FIRST_ABOVE_HEIGHT
		? VideoEncoderSetupOrder.HARDWARE_FIRST
		: VideoEncoderSetupOrder.RATE_MODE_FIRST;
}

export function videoEncoderSetupCandidates(
	preferences: ReadonlyArray<VideoEncoderHardwarePreference>,
	scalabilityModes: ReadonlyArray<MediaEngineVideoScalabilityMode | null>,
	order: VideoEncoderSetupOrder,
): Array<VideoEncoderSetup> {
	const candidates: Array<VideoEncoderSetup> = [];
	const outer = order === VideoEncoderSetupOrder.HARDWARE_FIRST ? preferences : VIDEO_ENCODER_RATE_MODES;
	for (const first of outer) {
		const inner = order === VideoEncoderSetupOrder.HARDWARE_FIRST ? VIDEO_ENCODER_RATE_MODES : preferences;
		for (const second of inner) {
			for (const scalabilityMode of scalabilityModes) {
				candidates.push(
					order === VideoEncoderSetupOrder.HARDWARE_FIRST
						? {
								hardwareAcceleration: first as VideoEncoderHardwarePreference,
								bitrateMode: second as VideoEncoderRateMode,
								scalabilityMode,
							}
						: {
								hardwareAcceleration: second as VideoEncoderHardwarePreference,
								bitrateMode: first as VideoEncoderRateMode,
								scalabilityMode,
							},
				);
			}
		}
	}
	return candidates;
}

export async function supportedVideoEncoderSetup(
	encoder: VideoEncoderSupportProbe | undefined,
	preferences: ReadonlyArray<VideoEncoderHardwarePreference>,
	scalabilityModes: ReadonlyArray<MediaEngineVideoScalabilityMode | null>,
	configFor: (setup: VideoEncoderSetup) => VideoEncoderConfig,
	order: VideoEncoderSetupOrder = VideoEncoderSetupOrder.RATE_MODE_FIRST,
): Promise<VideoEncoderSetup | null> {
	if (!encoder?.isConfigSupported) return null;
	for (const setup of videoEncoderSetupCandidates(preferences, scalabilityModes, order)) {
		try {
			const support = await encoder.isConfigSupported(configFor(setup));
			if (support.supported === true) return setup;
		} catch {}
	}
	return null;
}

export async function videoEncoderSupported(
	encoder: VideoEncoderSupportProbe | undefined,
	configFor: (kind: VideoEncoderKind) => VideoEncoderConfig,
): Promise<boolean> {
	return (await supportedVideoEncoderSetup(encoder, VIDEO_ENCODER_HARDWARE_PREFERENCES, [null], configFor)) != null;
}

export interface VideoDecoderSupportProbe {
	readonly isConfigSupported: (config: VideoDecoderConfig) => Promise<VideoDecoderSupport>;
}

export async function supportedVideoDecoderPreference(
	decoder: VideoDecoderSupportProbe,
	codec: VoiceVideoCodecInternalName,
): Promise<VideoEncoderHardwarePreference | null> {
	for (const hardwareAcceleration of VIDEO_ENCODER_HARDWARE_PREFERENCES) {
		try {
			const support = await decoder.isConfigSupported(webVideoDecoderConfig(codec, hardwareAcceleration));
			if (support.supported === true) return hardwareAcceleration;
		} catch {}
	}
	return null;
}

export async function videoDecoderDecodesInSoftware(
	decoder: VideoDecoderSupportProbe,
	codec: VoiceVideoCodecInternalName,
): Promise<boolean> {
	try {
		const support = await decoder.isConfigSupported(webVideoDecoderConfig(codec, 'prefer-software'));
		return support.supported === true;
	} catch {
		return false;
	}
}

const TEMPORAL_SCALABILITY_MODES: Readonly<
	Record<MediaEngineVideoScalabilityMode, ReadonlyArray<MediaEngineVideoScalabilityMode>>
> = Object.freeze({
	[MediaEngineVideoScalabilityMode.L1_T3]: [
		MediaEngineVideoScalabilityMode.L1_T3,
		MediaEngineVideoScalabilityMode.L1_T2,
	],
	[MediaEngineVideoScalabilityMode.L1_T2]: [MediaEngineVideoScalabilityMode.L1_T2],
	[MediaEngineVideoScalabilityMode.L1_T1]: [],
});

function singleLayerScalabilityMode(codec: VoiceVideoCodecInternalName): MediaEngineVideoScalabilityMode | null {
	return codec === VoiceVideoCodecInternalName.AV1 ? MediaEngineVideoScalabilityMode.L1_T1 : null;
}

export function videoEncoderScalabilityModes(
	codec: VoiceVideoCodecInternalName,
	requested: MediaEngineVideoScalabilityMode | null,
): ReadonlyArray<MediaEngineVideoScalabilityMode | null> {
	const single = singleLayerScalabilityMode(codec);
	const temporal = TEMPORAL_SCALABILITY_MODES[requested ?? MediaEngineVideoScalabilityMode.L1_T3];
	return [...temporal, single];
}

export function videoEncoderContentHint(
	source: MediaEngineVideoSource,
	requested: MediaEngineVideoContentHint | null,
): MediaEngineVideoContentHint | null {
	if (requested != null) {
		return requested;
	}
	return source === MediaEngineVideoSource.SCREEN ? MediaEngineVideoContentHint.DETAIL : null;
}

export function videoContentHintOf(
	track: Pick<MediaStreamTrack, 'contentHint'> | null,
): MediaEngineVideoContentHint | null {
	const hint = track?.contentHint;
	return hint === MediaEngineVideoContentHint.MOTION ||
		hint === MediaEngineVideoContentHint.DETAIL ||
		hint === MediaEngineVideoContentHint.TEXT
		? hint
		: null;
}

const SCALABILITY_TEMPORAL_LAYERS: Readonly<Record<MediaEngineVideoScalabilityMode, number>> = Object.freeze({
	[MediaEngineVideoScalabilityMode.L1_T1]: 1,
	[MediaEngineVideoScalabilityMode.L1_T2]: 2,
	[MediaEngineVideoScalabilityMode.L1_T3]: 3,
});

export interface EncodedTemporalLayer {
	readonly temporalId: number;
	readonly temporalLayers: number;
}

export const SINGLE_TEMPORAL_LAYER: EncodedTemporalLayer = Object.freeze({temporalId: 0, temporalLayers: 1});

export function encodedTemporalLayer(
	mode: MediaEngineVideoScalabilityMode | null,
	metadata: EncodedVideoChunkMetadata | undefined,
): EncodedTemporalLayer {
	const temporalLayers = mode == null ? 1 : SCALABILITY_TEMPORAL_LAYERS[mode];
	const temporalId = metadata?.svc?.temporalLayerId;
	if (
		temporalLayers <= 1 ||
		temporalId == null ||
		!Number.isInteger(temporalId) ||
		temporalId < 0 ||
		temporalId >= temporalLayers
	) {
		return SINGLE_TEMPORAL_LAYER;
	}
	return {temporalId, temporalLayers};
}

export function videoScalabilityModeOf(value: string | undefined): MediaEngineVideoScalabilityMode | null {
	return value === MediaEngineVideoScalabilityMode.L1_T1 ||
		value === MediaEngineVideoScalabilityMode.L1_T2 ||
		value === MediaEngineVideoScalabilityMode.L1_T3
		? value
		: null;
}

export function webVideoEncoderConfig(settings: WebVideoEncoderSettings): WebCodecsVideoEncoderConfig {
	const bounded = fitWithinPixelBudget(settings.width, settings.height);
	const framerate = clampVideoFrameRate(settings.framerate);
	const ceiling = settings.levelCeiling;
	const level =
		ceiling == null
			? {width: bounded.width, height: bounded.height, framerate}
			: {
					...fitWithinPixelBudget(Math.max(ceiling.width, bounded.width), Math.max(ceiling.height, bounded.height)),
					framerate: clampVideoFrameRate(Math.max(ceiling.framerate, framerate)),
				};
	const config: WebCodecsVideoEncoderConfig = {
		codec: webCodecsVideoCodecString(settings.codec, level),
		width: bounded.width,
		height: bounded.height,
		bitrate: settings.bitrateBps,
		framerate,
		bitrateMode: settings.bitrateMode,
		latencyMode: 'realtime',
		hardwareAcceleration: settings.hardwareAcceleration,
	};
	if (settings.scalabilityMode != null) {
		config.scalabilityMode = settings.scalabilityMode;
	}
	if (settings.contentHint != null) {
		config.contentHint = settings.contentHint;
	}
	if (settings.codec === VoiceVideoCodecInternalName.H264) {
		config.avc = {format: WebCodecsBitstreamFormat.ANNEX_B};
	}
	if (settings.codec === VoiceVideoCodecInternalName.H265) {
		return {...config, hevc: {format: WebCodecsBitstreamFormat.ANNEX_B}};
	}
	return config;
}

export function webVideoDecoderConfig(
	codec: VoiceVideoCodecInternalName,
	hardwareAcceleration: HardwareAcceleration,
): VideoDecoderConfig {
	return {
		codec: webCodecsVideoCodecString(codec, WEB_VIDEO_DECODER_LEVEL_INPUT),
		optimizeForLatency: true,
		hardwareAcceleration,
	};
}

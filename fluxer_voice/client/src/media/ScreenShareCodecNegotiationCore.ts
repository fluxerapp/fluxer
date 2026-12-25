// SPDX-License-Identifier: AGPL-3.0-or-later

import invariant from 'tiny-invariant';
import {findConfirmedCodecBackendRow} from '../internal/HardwareEncoderCapabilities';
import {
	type CodecBackendCapability,
	HardwareConfidence,
	type MediaEngineHardwareEncoderCapabilities,
	MediaEngineVideoPublishDegradationPreference,
	MediaEngineVideoScalabilityMode,
	MediaEngineVideoSource,
	NativeVideoInputKind,
	VideoCapabilityPolicy,
	VideoCopyMode,
	VideoEncoderBackend,
	VoiceMediaKind,
} from '../internal/MediaBridgeProtocolTypes';
import {
	CAMERA_MAX_DIMENSIONS,
	clampVideoFrameRate,
	fitWithinDimensions,
	fitWithinPixelBudget,
	fitWithinSizeLimit,
	type VideoCaptureDimensions,
	type VideoSizeLimit,
} from '../internal/VideoCaptureLimits';
import {
	type AudioCodecParameters,
	buildVoiceVideoCodecParameters,
	type VideoCodecParameters,
	voiceVideoCodecFromInternalName,
	voiceVideoCodecFromName,
} from '../protocol/VoiceCodecConfig';
import {
	RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID,
	type VOICE_OPUS_CODEC_PARAMETERS,
	VoiceVideoCodecInternalName,
	type VoiceVideoCodecProtocolName,
} from '../protocol/VoiceCodecContract.generated';
import {VoiceCameraCodecContract} from '../protocol/VoiceOpcode.generated';

export const ScreenShareEncoderMode = Object.freeze({
	AUTO: 'auto',
	HARDWARE: 'hardware',
	SOFTWARE: 'software',
} as const);

export type ScreenShareEncoderMode = (typeof ScreenShareEncoderMode)[keyof typeof ScreenShareEncoderMode];

class VoiceVideoCodecPublicationProfile {
	private static readonly DEFAULT = Object.freeze(new VoiceVideoCodecPublicationProfile(null, null));

	private static readonly AV1 = Object.freeze(
		new VoiceVideoCodecPublicationProfile(
			RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID,
			MediaEngineVideoScalabilityMode.L1_T1,
		),
	);

	private constructor(
		readonly dependencyDescriptorExtensionId: number | null,
		readonly scalabilityMode: MediaEngineVideoScalabilityMode | null,
	) {}

	static resolve(codec: VoiceVideoCodecInternalName): VoiceVideoCodecPublicationProfile {
		if (codec === VoiceVideoCodecInternalName.AV1) {
			return VoiceVideoCodecPublicationProfile.AV1;
		}
		return VoiceVideoCodecPublicationProfile.DEFAULT;
	}
}

const BASELINE_VIDEO_CODEC = VoiceVideoCodecInternalName.VP8;
const DEFAULT_VIDEO_PLAN_WIDTH = 1280;
const DEFAULT_VIDEO_PLAN_HEIGHT = 720;
const DEFAULT_VIDEO_PLAN_BITRATE_BPS = 1_500_000;
const DEFAULT_VIDEO_PLAN_FRAMERATE = 30;
const DEFAULT_VIDEO_PLAN_KEYFRAME_INTERVAL_MS = 2_000;

export function canonicalVideoCodec(value: string | null): VoiceVideoCodecInternalName | null {
	if (value == null) {
		return null;
	}
	const internalName = voiceVideoCodecFromInternalName(value);
	if (internalName != null) {
		return internalName;
	}
	return voiceVideoCodecFromName(value);
}

export interface FluxerAudioCodecAdvertisement extends AudioCodecParameters {
	readonly name: typeof VOICE_OPUS_CODEC_PARAMETERS.name;
}

export interface FluxerVideoCodecAdvertisement extends VideoCodecParameters {
	readonly name: VoiceVideoCodecProtocolName;
}

export type FluxerCodecAdvertisement = FluxerAudioCodecAdvertisement | FluxerVideoCodecAdvertisement;

export interface VideoPublishPlan {
	readonly trackId: string;
	readonly source: MediaEngineVideoSource;
	readonly ssrc: number;
	readonly codec: VoiceVideoCodecInternalName;
	readonly backend: VideoEncoderBackend;
	readonly hardwareConfidence: HardwareConfidence;
	readonly hardwareEncoding: VideoCapabilityPolicy;
	readonly frameRoute: VideoCapabilityPolicy;
	readonly copyMode: VideoCopyMode;
	readonly bitrateBps: number;
	readonly framerate: number;
	readonly width: number;
	readonly height: number;
	readonly keyframeIntervalMs: number;
	readonly degradationPreference: MediaEngineVideoPublishDegradationPreference;
	readonly dependencyDescriptorExtId: number | null;
	readonly scalabilityMode: MediaEngineVideoScalabilityMode | null;
}

export interface VideoPublishPlanInput {
	readonly trackId: string;
	readonly source: MediaEngineVideoSource;
	readonly ssrc: number;
	readonly codec: VoiceVideoCodecInternalName | null;
	readonly defaultCodec: VoiceVideoCodecInternalName | null;
	readonly localCodecs: ReadonlyArray<FluxerCodecAdvertisement>;
	readonly codecPreference: ReadonlyArray<VoiceVideoCodecInternalName>;
	readonly hardwareCapabilities: MediaEngineHardwareEncoderCapabilities | null;
	readonly width: number | null;
	readonly height: number | null;
	readonly bitrateBps: number | null;
	readonly framerate: number | null;
	readonly keyframeIntervalMs: number | null;
	readonly degradationPreference: MediaEngineVideoPublishDegradationPreference | null;
	readonly encoderMode: ScreenShareEncoderMode | null;
}

export function buildVideoCodecAdvertisement(
	codec: VoiceVideoCodecInternalName,
	encodeCaps: Record<VoiceVideoCodecInternalName, boolean>,
	decodeCaps: Record<VoiceVideoCodecInternalName, boolean>,
): FluxerVideoCodecAdvertisement {
	return buildVoiceVideoCodecParameters({codec, encode: encodeCaps[codec], decode: decodeCaps[codec]});
}

export function getEncodeSet(codecs: ReadonlyArray<FluxerCodecAdvertisement>): Set<VoiceVideoCodecInternalName> {
	const result = new Set<VoiceVideoCodecInternalName>();
	for (const codec of codecs) {
		if (codec.type !== VoiceMediaKind.VIDEO) {
			continue;
		}
		if (codec.encode !== true) {
			continue;
		}
		const mapped = voiceVideoCodecFromName(codec.name);
		if (mapped != null) {
			result.add(mapped);
		}
	}
	return result;
}

function positiveIntegerOrDefault(value: number | null, fallback: number): number {
	if (value == null) {
		return fallback;
	}
	if (!Number.isFinite(value)) {
		return fallback;
	}
	const rounded = Math.round(value);
	if (rounded <= 0) {
		return fallback;
	}
	return rounded;
}

function selectLocallyEncodableCodec(input: VideoPublishPlanInput): VoiceVideoCodecInternalName {
	const localEncode = getEncodeSet(input.localCodecs);
	for (const codec of input.codecPreference) {
		if (localEncode.has(codec)) {
			return codec;
		}
	}
	throw new Error('video publish requires a locally encodable codec');
}

function selectPlanCodec(input: VideoPublishPlanInput): VoiceVideoCodecInternalName {
	if (input.codec != null) {
		if (input.localCodecs.length > 0) {
			invariant(
				getEncodeSet(input.localCodecs).has(input.codec),
				`video publish codec is not locally encodable: ${input.codec}`,
			);
		}
		return input.codec;
	}
	if (input.localCodecs.length > 0) {
		return selectLocallyEncodableCodec(input);
	}
	if (input.defaultCodec != null) {
		return input.defaultCodec;
	}
	return BASELINE_VIDEO_CODEC;
}

interface ResolveVideoPublishEncoderRouteArgs {
	readonly codec: VoiceVideoCodecInternalName;
	readonly source: MediaEngineVideoSource;
	readonly encoderMode: ScreenShareEncoderMode | null;
	readonly capabilityRow: CodecBackendCapability | null;
}

interface VideoPublishEncoderRoute {
	readonly backend: VideoEncoderBackend;
	readonly hardwareConfidence: HardwareConfidence;
	readonly hardwareEncoding: VideoCapabilityPolicy;
	readonly frameRoute: VideoCapabilityPolicy;
	readonly copyMode: VideoCopyMode;
}

const SOFTWARE_VIDEO_PUBLISH_ENCODER_ROUTE: VideoPublishEncoderRoute = Object.freeze({
	backend: VideoEncoderBackend.SOFTWARE_FFMPEG,
	hardwareConfidence: HardwareConfidence.NONE,
	hardwareEncoding: VideoCapabilityPolicy.DISABLED,
	frameRoute: VideoCapabilityPolicy.DISABLED,
	copyMode: VideoCopyMode.SOFTWARE_ENCODE,
});

class VideoPublishEncoderRouteResolver {
	resolve(args: ResolveVideoPublishEncoderRouteArgs): VideoPublishEncoderRoute {
		const nativeCopyMode = this.nativeCopyMode(args.capabilityRow);
		const encoderMode = this.screenEncoderMode(args.source, args.encoderMode);
		if (encoderMode === ScreenShareEncoderMode.HARDWARE) {
			if (nativeCopyMode !== VideoCopyMode.HARDWARE_FRAME) {
				throw new Error(`hardware publish requires copyMode=hwframe for codec=${args.codec}`);
			}
		}
		if (encoderMode === ScreenShareEncoderMode.SOFTWARE) {
			return SOFTWARE_VIDEO_PUBLISH_ENCODER_ROUTE;
		}
		if (nativeCopyMode === VideoCopyMode.SOFTWARE_ENCODE) {
			return SOFTWARE_VIDEO_PUBLISH_ENCODER_ROUTE;
		}
		return this.hardwareRoute(args.codec, args.capabilityRow, nativeCopyMode);
	}

	private nativeCopyMode(capabilityRow: CodecBackendCapability | null): VideoCopyMode {
		if (capabilityRow == null) {
			return VideoCopyMode.SOFTWARE_ENCODE;
		}
		return capabilityRow.copyMode;
	}

	private screenEncoderMode(
		source: MediaEngineVideoSource,
		encoderMode: ScreenShareEncoderMode | null,
	): ScreenShareEncoderMode | null {
		if (source !== MediaEngineVideoSource.SCREEN) {
			return null;
		}
		return encoderMode;
	}

	private hardwareRoute(
		codec: VoiceVideoCodecInternalName,
		capabilityRow: CodecBackendCapability | null,
		copyMode: VideoCopyMode,
	): VideoPublishEncoderRoute {
		invariant(capabilityRow != null, `hardware publish requires a confirmed capability row for codec=${codec}`);
		invariant(
			copyMode === VideoCopyMode.HARDWARE_FRAME,
			`hardware publish requires copyMode=hwframe for codec=${codec}`,
		);
		const inputKind = capabilityRow.inputKinds[0];
		invariant(inputKind != null, `hardware publish requires a native input kind for codec=${codec}`);
		invariant(
			inputKind !== NativeVideoInputKind.CPU_POOLED,
			`hardware publish requires a hardware input kind for codec=${codec}`,
		);
		invariant(capabilityRow.formats.length > 0, `hardware publish requires a native pixel format for codec=${codec}`);
		invariant(
			capabilityRow.backend !== VideoEncoderBackend.NONE,
			`hardware publish requires an encoder for codec=${codec}`,
		);
		return Object.freeze({
			backend: capabilityRow.backend,
			hardwareConfidence: capabilityRow.hardware,
			hardwareEncoding: VideoCapabilityPolicy.PREFERRED,
			frameRoute: VideoCapabilityPolicy.REQUIRED,
			copyMode,
		});
	}
}

const VIDEO_PUBLISH_ENCODER_ROUTE_RESOLVER = Object.freeze(new VideoPublishEncoderRouteResolver());

interface ClampedPlanVideo {
	readonly width: number;
	readonly height: number;
	readonly framerate: number;
}

export function fitVideoToSourceLimits(
	source: MediaEngineVideoSource,
	width: number,
	height: number,
	grant: VideoSizeLimit | null = null,
): VideoCaptureDimensions {
	const fitted =
		source === MediaEngineVideoSource.CAMERA
			? fitWithinDimensions(width, height, CAMERA_MAX_DIMENSIONS)
			: fitWithinPixelBudget(width, height);
	return grant == null ? fitted : fitWithinSizeLimit(fitted.width, fitted.height, grant);
}

interface ClampPlanVideoToEncoderRequest {
	readonly framerate: number;
	readonly height: number;
	readonly source: MediaEngineVideoSource;
	readonly width: number;
}

function clampPlanVideoToEncoder({source, width, height, framerate}: ClampPlanVideoToEncoderRequest): ClampedPlanVideo {
	const fitted = fitVideoToSourceLimits(source, width, height);
	return {width: fitted.width, height: fitted.height, framerate: clampVideoFrameRate(framerate)};
}

function confirmedCodecBackendRow(
	hardwareCapabilities: MediaEngineHardwareEncoderCapabilities | null,
	codec: VoiceVideoCodecInternalName,
): CodecBackendCapability | null {
	const row = findConfirmedCodecBackendRow(hardwareCapabilities, codec);
	if (row == null) {
		return null;
	}
	return row;
}

export function planVideoPublish(input: VideoPublishPlanInput): VideoPublishPlan {
	const codec = selectPlanCodec(input);
	const capabilityRow = confirmedCodecBackendRow(input.hardwareCapabilities, codec);
	const encoderRoute = VIDEO_PUBLISH_ENCODER_ROUTE_RESOLVER.resolve({
		codec,
		source: input.source,
		encoderMode: input.encoderMode,
		capabilityRow,
	});
	const clampedVideo = clampPlanVideoToEncoder({
		source: input.source,
		width: positiveIntegerOrDefault(input.width, DEFAULT_VIDEO_PLAN_WIDTH),
		height: positiveIntegerOrDefault(input.height, DEFAULT_VIDEO_PLAN_HEIGHT),
		framerate: positiveIntegerOrDefault(input.framerate, DEFAULT_VIDEO_PLAN_FRAMERATE),
	});
	const publicationProfile = VoiceVideoCodecPublicationProfile.resolve(codec);
	return {
		trackId: input.trackId,
		source: input.source,
		ssrc: input.ssrc,
		codec,
		backend: encoderRoute.backend,
		hardwareConfidence: encoderRoute.hardwareConfidence,
		hardwareEncoding: encoderRoute.hardwareEncoding,
		frameRoute: encoderRoute.frameRoute,
		copyMode: encoderRoute.copyMode,
		bitrateBps: positiveIntegerOrDefault(input.bitrateBps, DEFAULT_VIDEO_PLAN_BITRATE_BPS),
		framerate: clampedVideo.framerate,
		width: clampedVideo.width,
		height: clampedVideo.height,
		keyframeIntervalMs: positiveIntegerOrDefault(input.keyframeIntervalMs, DEFAULT_VIDEO_PLAN_KEYFRAME_INTERVAL_MS),
		degradationPreference: resolveVideoPublishDegradationPreference(input),
		dependencyDescriptorExtId: publicationProfile.dependencyDescriptorExtensionId,
		scalabilityMode: publicationProfile.scalabilityMode,
	};
}

function resolveVideoPublishDegradationPreference(
	input: VideoPublishPlanInput,
): MediaEngineVideoPublishDegradationPreference {
	if (input.degradationPreference != null) {
		return input.degradationPreference;
	}
	if (input.source === MediaEngineVideoSource.SCREEN) {
		return MediaEngineVideoPublishDegradationPreference.MAINTAIN_RESOLUTION;
	}
	return MediaEngineVideoPublishDegradationPreference.MAINTAIN_FRAMERATE;
}

export const SimulcastLayerRID = Object.freeze({
	PRIMARY: '100',
	SECONDARY: '50',
	TERTIARY: '25',
} as const);

export type SimulcastLayerRID = (typeof SimulcastLayerRID)[keyof typeof SimulcastLayerRID];

export const ScreenLayerRID = Object.freeze({
	PRIMARY: 's100',
} as const);

export interface SimulcastLadderLayer {
	readonly rid: string;
	readonly quality: number;
	readonly active: boolean;
	readonly scaleResolutionDownBy: number;
}

export type SimulcastLadder = ReadonlyArray<SimulcastLadderLayer>;

const CAMERA_SIMULCAST_LADDER: SimulcastLadder = Object.freeze([
	Object.freeze({rid: SimulcastLayerRID.PRIMARY, quality: 100, active: true, scaleResolutionDownBy: 1}),
	Object.freeze({rid: SimulcastLayerRID.SECONDARY, quality: 50, active: true, scaleResolutionDownBy: 2}),
	Object.freeze({rid: SimulcastLayerRID.TERTIARY, quality: 25, active: true, scaleResolutionDownBy: 4}),
]);

const SCREEN_SIMULCAST_LADDER: SimulcastLadder = Object.freeze([
	Object.freeze({rid: ScreenLayerRID.PRIMARY, quality: 100, active: true, scaleResolutionDownBy: 1}),
]);

export function cameraSimulcastLadder(): SimulcastLadder {
	return CAMERA_SIMULCAST_LADDER;
}

export function screenSimulcastLadder(): SimulcastLadder {
	return SCREEN_SIMULCAST_LADDER;
}

export function simulcastLayerForRid(ladder: SimulcastLadder, rid: string): number | null {
	const rung = ladder.findIndex((layer) => layer.rid === rid);
	return rung === -1 ? null : ladder.length - 1 - rung;
}

export const CAMERA_BACKUP_LAYER = CAMERA_SIMULCAST_LADDER.length;

export interface CameraBackupRung {
	readonly layer: number;
	readonly rung: SimulcastLadderLayer;
}

export function cameraBackupRung(quality: number): CameraBackupRung {
	const highestWithin = CAMERA_SIMULCAST_LADDER.findIndex((layer) => layer.quality <= quality);
	const index = highestWithin === -1 ? CAMERA_SIMULCAST_LADDER.length - 1 : highestWithin;
	const rung = CAMERA_SIMULCAST_LADDER[index];
	invariant(rung != null, 'the camera ladder contains the rung the backup copies');
	return {layer: CAMERA_SIMULCAST_LADDER.length - 1 - index, rung};
}

export function isCameraBackupRid(rid: string): boolean {
	return rid === VoiceCameraCodecContract.CAMERA_BACKUP_RID;
}

// SPDX-License-Identifier: AGPL-3.0-or-later

export const FLUXER_VOICE_CHANNELS = Object.freeze({
	requestPort: 'fluxer-voice:request-port',
	prewarm: 'fluxer-voice:prewarm',
	enableNative: 'fluxer-voice:enable-native',
	port: 'fluxer-voice:port',
	hostExited: 'fluxer-voice:host-exited',
} as const);

export const FLUXER_VOICE_WINDOW_PORT_MESSAGE_TYPE = 'fluxer-voice:port';

export const FLUXER_VOICE_PORT_DELIVERY_TIMEOUT_MS = 5_000;

export const FLUXER_VOICE_NATIVE_GRANT_STORAGE_KEY = 'fluxer_voice.native_desktop_grant';

export const FLUXER_VOICE_PREVIEW_SURFACES_MESSAGE_TYPE = 'fluxer-voice:preview-surfaces';

export const FluxerVoicePreviewSurfaceRequestKind = Object.freeze({
	FRAME: 'frame',
	RETIRE: 'retire',
	CLEAR: 'clear',
} as const);

export type FluxerVoicePreviewSurfaceRequest =
	| {
			readonly type: typeof FluxerVoicePreviewSurfaceRequestKind.FRAME;
			readonly id: number;
			readonly portId: number;
			readonly slot: number;
			readonly timestampUs: number;
	  }
	| {readonly type: typeof FluxerVoicePreviewSurfaceRequestKind.RETIRE; readonly portId: number; readonly slot: number}
	| {readonly type: typeof FluxerVoicePreviewSurfaceRequestKind.CLEAR; readonly portId: number};

export interface FluxerVoicePreviewSurfaceReply<TFrame> {
	readonly type: typeof FluxerVoicePreviewSurfaceRequestKind.FRAME;
	readonly id: number;
	readonly frame: TFrame | null;
}

export interface FluxerVoicePreviewSurfacesWindowMessage {
	readonly type: typeof FLUXER_VOICE_PREVIEW_SURFACES_MESSAGE_TYPE;
}

export const FluxerVoicePortRefusal = Object.freeze({
	UNAVAILABLE: 'unavailable',
	RESTART_BUDGET_SPENT: 'restart_budget_spent',
	NOT_MAIN_WINDOW: 'not_main_window',
	STALE_DOCUMENT: 'stale_document',
	FORK_FAILED: 'fork_failed',
	HOST_LIMIT: 'host_limit',
	SHUTTING_DOWN: 'shutting_down',
	DELIVERY_TIMEOUT: 'delivery_timeout',
	IPC_FAILED: 'ipc_failed',
	VIRTUAL_AUDIO_UNAVAILABLE: 'virtual_audio_unavailable',
} as const);
export type FluxerVoicePortRefusal = (typeof FluxerVoicePortRefusal)[keyof typeof FluxerVoicePortRefusal];

export type FluxerVoicePortResult =
	| {readonly ok: true; readonly portId: number}
	| {readonly ok: false; readonly reason: FluxerVoicePortRefusal};

export interface FluxerVoicePortDelivery {
	readonly portId: number;
}

export interface FluxerVoiceWindowPortMessage {
	readonly type: typeof FLUXER_VOICE_WINDOW_PORT_MESSAGE_TYPE;
	readonly portId: number;
}

export const FluxerVoiceHostExitCode = Object.freeze({
	CLEAN: 0,
	UNCAUGHT: 70,
	LOAD_FAILED: 71,
} as const);

export const FluxerVoiceHostExitClass = Object.freeze({
	CLEAN: 'clean',
	UNCAUGHT: 'uncaught',
	LOAD_FAILED: 'load_failed',
	ABNORMAL: 'abnormal',
} as const);

export type FluxerVoiceHostExitClass = (typeof FluxerVoiceHostExitClass)[keyof typeof FluxerVoiceHostExitClass];

export function fluxerVoiceHostExitClass(code: number): FluxerVoiceHostExitClass {
	switch (code) {
		case FluxerVoiceHostExitCode.CLEAN:
			return FluxerVoiceHostExitClass.CLEAN;
		case FluxerVoiceHostExitCode.UNCAUGHT:
			return FluxerVoiceHostExitClass.UNCAUGHT;
		case FluxerVoiceHostExitCode.LOAD_FAILED:
			return FluxerVoiceHostExitClass.LOAD_FAILED;
		default:
			return FluxerVoiceHostExitClass.ABNORMAL;
	}
}

export interface FluxerVoiceHostExit {
	readonly portId: number;
	readonly code: number;
	readonly restartable: boolean;
}

export const FLUXER_VOICE_NATIVE_SCREEN_CODECS = Object.freeze(['av1', 'h265', 'h264', 'vp9', 'vp8'] as const);

export type FluxerVoiceNativeScreenCodec = (typeof FLUXER_VOICE_NATIVE_SCREEN_CODECS)[number];

export interface FluxerVoiceNativeScreenEncoder {
	readonly codec: FluxerVoiceNativeScreenCodec;
	readonly hardware: boolean;
	readonly software: boolean;
}

export interface FluxerVoiceNativeHardwareEncoder {
	readonly encoder: string;
	readonly backend: string;
	readonly codec: string;
	readonly compiled: boolean | null;
	readonly device: boolean | null;
	readonly confirmed: boolean;
}

export const FluxerVoiceHardwareProbe = Object.freeze({
	READY: 'ready',
	PENDING: 'pending',
	CACHED: 'cached',
} as const);
export type FluxerVoiceHardwareProbe = (typeof FluxerVoiceHardwareProbe)[keyof typeof FluxerVoiceHardwareProbe];

export const FluxerVoiceHostStart = Object.freeze({
	WARM: 'warm',
	COLD: 'cold',
} as const);
export type FluxerVoiceHostStart = (typeof FluxerVoiceHostStart)[keyof typeof FluxerVoiceHostStart];

export const FluxerVoiceEnhancedNoise = Object.freeze({
	AVAILABLE: 'available',
	UNAVAILABLE: 'unavailable',
	PENDING: 'pending',
} as const);
export type FluxerVoiceEnhancedNoise = (typeof FluxerVoiceEnhancedNoise)[keyof typeof FluxerVoiceEnhancedNoise];

function isEnhancedNoise(value: unknown): value is FluxerVoiceEnhancedNoise {
	return (Object.values(FluxerVoiceEnhancedNoise) as ReadonlyArray<unknown>).includes(value);
}

export interface FluxerVoiceNativeCapabilities {
	readonly engine: 'native';
	readonly native: true;
	readonly daveProtocolVersion: number;
	readonly daveReady: boolean;
	readonly enhancedNoise: FluxerVoiceEnhancedNoise;
	readonly screenEncoders: ReadonlyArray<FluxerVoiceNativeScreenEncoder>;
	readonly hardwareEncoders?: ReadonlyArray<FluxerVoiceNativeHardwareEncoder>;
	readonly hardwareProbe?: FluxerVoiceHardwareProbe;
	readonly hostStart?: FluxerVoiceHostStart;
	readonly direct?: boolean;
}

function isNativeScreenCodec(value: unknown): value is FluxerVoiceNativeScreenCodec {
	return (FLUXER_VOICE_NATIVE_SCREEN_CODECS as ReadonlyArray<unknown>).includes(value);
}

function parseNativeScreenEncoders(value: unknown): ReadonlyArray<FluxerVoiceNativeScreenEncoder> | null {
	if (!Array.isArray(value)) {
		return null;
	}
	const encoders: Array<FluxerVoiceNativeScreenEncoder> = [];
	for (const entry of value as ReadonlyArray<unknown>) {
		if (typeof entry !== 'object' || entry === null) {
			return null;
		}
		const {codec, hardware, software} = entry as Record<string, unknown>;
		if (typeof hardware !== 'boolean' || (software !== undefined && typeof software !== 'boolean')) {
			return null;
		}
		if (isNativeScreenCodec(codec) && !encoders.some((known) => known.codec === codec)) {
			encoders.push(Object.freeze({codec, hardware, software: software ?? !hardware}));
		}
	}
	return Object.freeze(encoders);
}

function parseNativeHardwareEncoders(value: unknown): ReadonlyArray<FluxerVoiceNativeHardwareEncoder> | undefined {
	if (!Array.isArray(value)) {
		return undefined;
	}
	const rows: Array<FluxerVoiceNativeHardwareEncoder> = [];
	for (const entry of value as ReadonlyArray<unknown>) {
		if (typeof entry !== 'object' || entry === null) {
			continue;
		}
		const {encoder, backend, codec, compiled, device, confirmed} = entry as Record<string, unknown>;
		if (typeof encoder !== 'string' || typeof backend !== 'string' || typeof codec !== 'string') {
			continue;
		}
		if (typeof confirmed !== 'boolean') {
			continue;
		}
		rows.push(
			Object.freeze({
				encoder,
				backend,
				codec,
				compiled: typeof compiled === 'boolean' ? compiled : null,
				device: typeof device === 'boolean' ? device : null,
				confirmed,
			}),
		);
	}
	return Object.freeze(rows);
}

export function parseFluxerVoiceNativeCapabilities(value: unknown): FluxerVoiceNativeCapabilities | null {
	if (typeof value !== 'object' || value === null) {
		return null;
	}
	const record = value as Record<string, unknown>;
	if (
		record.engine !== 'native' ||
		record.native !== true ||
		typeof record.daveProtocolVersion !== 'number' ||
		!Number.isInteger(record.daveProtocolVersion) ||
		record.daveProtocolVersion < 1 ||
		typeof record.daveReady !== 'boolean' ||
		!isEnhancedNoise(record.enhancedNoise)
	) {
		return null;
	}
	const screenEncoders = parseNativeScreenEncoders(record.screenEncoders);
	if (
		screenEncoders === null ||
		!optionalMember(FluxerVoiceHardwareProbe, record.hardwareProbe) ||
		!optionalMember(FluxerVoiceHostStart, record.hostStart)
	) {
		return null;
	}
	const hardwareEncoders = parseNativeHardwareEncoders(record.hardwareEncoders);
	return {
		...record,
		engine: 'native',
		native: true,
		daveProtocolVersion: record.daveProtocolVersion,
		daveReady: record.daveReady,
		enhancedNoise: record.enhancedNoise,
		screenEncoders,
		...(hardwareEncoders === undefined ? {} : {hardwareEncoders}),
		direct: record.direct === true,
	};
}

function optionalMember(values: Readonly<Record<string, string>>, value: unknown): boolean {
	return value === undefined || Object.values(values).includes(value as string);
}

export function fluxerVoiceCapabilitiesWithCachedHardware(
	live: FluxerVoiceNativeCapabilities,
	cached: FluxerVoiceNativeCapabilities | null,
): FluxerVoiceNativeCapabilities {
	if (
		live.hardwareProbe !== FluxerVoiceHardwareProbe.PENDING ||
		cached === null ||
		cached.hardwareProbe === FluxerVoiceHardwareProbe.PENDING
	) {
		return live;
	}
	const {hardwareEncoders} = cached;
	return {
		...live,
		...(hardwareEncoders === undefined ? {} : {hardwareEncoders}),
		screenEncoders: screenEncodersWithLiveSoftware(live.screenEncoders, cached.screenEncoders),
		hardwareProbe: FluxerVoiceHardwareProbe.CACHED,
	};
}

function screenEncodersWithLiveSoftware(
	live: ReadonlyArray<FluxerVoiceNativeScreenEncoder>,
	cached: ReadonlyArray<FluxerVoiceNativeScreenEncoder>,
): ReadonlyArray<FluxerVoiceNativeScreenEncoder> {
	const merged = cached.map((entry) =>
		Object.freeze({
			codec: entry.codec,
			hardware: entry.hardware,
			software: live.some((known) => known.codec === entry.codec && known.software),
		}),
	);
	for (const entry of live) {
		if (entry.software && !cached.some((known) => known.codec === entry.codec)) {
			merged.push(Object.freeze({codec: entry.codec, hardware: false, software: true}));
		}
	}
	return Object.freeze(merged);
}

export const FluxerVoiceHostMessageKind = Object.freeze({
	READY: 'hostReady',
	FAILED: 'hostFailed',
	COMMAND_REJECTED: 'hostCommandRejected',
	PERMISSION_DENIED: 'hostPermissionDenied',
} as const);

export const FluxerVoiceHostFailureStage = Object.freeze({
	LOAD: 'load',
	CAPABILITIES: 'capabilities',
} as const);
export type FluxerVoiceHostFailureStage =
	(typeof FluxerVoiceHostFailureStage)[keyof typeof FluxerVoiceHostFailureStage];

export const FluxerVoiceCommandRejection = Object.freeze({
	MALFORMED: 'malformed',
	TRANSFERRED_PORT: 'transferred_port',
	ENGINE_THREW: 'engine_threw',
} as const);
export type FluxerVoiceCommandRejection =
	(typeof FluxerVoiceCommandRejection)[keyof typeof FluxerVoiceCommandRejection];

export type FluxerVoiceMicrophoneDenial = 'denied' | 'restricted';

export type FluxerVoiceHostMessage =
	| {
			readonly kind: typeof FluxerVoiceHostMessageKind.READY;
			readonly capabilities: FluxerVoiceNativeCapabilities;
	  }
	| {
			readonly kind: typeof FluxerVoiceHostMessageKind.FAILED;
			readonly stage: FluxerVoiceHostFailureStage;
			readonly message: string;
	  }
	| {
			readonly kind: typeof FluxerVoiceHostMessageKind.COMMAND_REJECTED;
			readonly commandKind: string | null;
			readonly reason: FluxerVoiceCommandRejection;
			readonly message: string;
	  }
	| {
			readonly kind: typeof FluxerVoiceHostMessageKind.PERMISSION_DENIED;
			readonly media: 'microphone';
			readonly status: FluxerVoiceMicrophoneDenial;
			readonly generation: number | null;
			readonly commandKind: string;
	  };

export const FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND = 'pushEncodedVideo';

export type FluxerVoiceEncodedVideoTrack = 'camera' | 'screen';

export interface FluxerVoiceEncodedVideoMeta {
	readonly track: FluxerVoiceEncodedVideoTrack;
	readonly layer: number;
	readonly codec: number;
	readonly keyframe: boolean;
	readonly rtpTimestamp: number;
	readonly generation: number;
	readonly temporalId?: number;
	readonly temporalLayers?: number;
}

export interface FluxerVoicePushEncodedVideo {
	readonly kind: typeof FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND;
	readonly data: Uint8Array;
	readonly meta: FluxerVoiceEncodedVideoMeta;
}

function isUint32(value: unknown): value is number {
	return typeof value === 'number' && Number.isInteger(value) && value >= 0 && value <= 0xffff_ffff;
}

export function parseFluxerVoicePushEncodedVideo(value: unknown): FluxerVoicePushEncodedVideo | null {
	if (typeof value !== 'object' || value === null) {
		return null;
	}
	const record = value as Record<string, unknown>;
	const meta = record.meta;
	if (
		record.kind !== FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND ||
		!(record.data instanceof Uint8Array) ||
		typeof meta !== 'object' ||
		meta === null
	) {
		return null;
	}
	const fields = meta as Record<string, unknown>;
	if (
		(fields.track !== 'camera' && fields.track !== 'screen') ||
		!isUint32(fields.layer) ||
		!isUint32(fields.codec) ||
		typeof fields.keyframe !== 'boolean' ||
		!isUint32(fields.rtpTimestamp) ||
		typeof fields.generation !== 'number' ||
		!Number.isSafeInteger(fields.generation) ||
		fields.generation <= 0 ||
		(fields.temporalId === undefined) !== (fields.temporalLayers === undefined) ||
		(fields.temporalId !== undefined && !isUint32(fields.temporalId)) ||
		(fields.temporalLayers !== undefined && !isUint32(fields.temporalLayers))
	) {
		return null;
	}
	return {
		kind: FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND,
		data: record.data,
		meta: {
			track: fields.track,
			layer: fields.layer,
			codec: fields.codec,
			keyframe: fields.keyframe,
			rtpTimestamp: fields.rtpTimestamp,
			generation: fields.generation,
			...(isUint32(fields.temporalId) && isUint32(fields.temporalLayers)
				? {temporalId: fields.temporalId, temporalLayers: fields.temporalLayers}
				: {}),
		},
	};
}

export const FLUXER_VOICE_PUSH_SCREEN_AUDIO_PCM_KIND = 'pushScreenAudioPcm';
export const FLUXER_VOICE_SCREEN_AUDIO_SAMPLE_RATE_HZ = 48_000;
export const FLUXER_VOICE_SCREEN_AUDIO_CHANNELS_MAX = 2;
export const FLUXER_VOICE_SCREEN_AUDIO_CHUNK_FRAMES_MAX = FLUXER_VOICE_SCREEN_AUDIO_SAMPLE_RATE_HZ;

export interface FluxerVoicePushScreenAudioPcm {
	readonly kind: typeof FLUXER_VOICE_PUSH_SCREEN_AUDIO_PCM_KIND;
	readonly generation: number;
	readonly samples: Float32Array;
	readonly sampleRate: number;
	readonly channels: number;
}

export function parseFluxerVoicePushScreenAudioPcm(value: unknown): FluxerVoicePushScreenAudioPcm | null {
	if (typeof value !== 'object' || value === null) {
		return null;
	}
	const record = value as Record<string, unknown>;
	const {generation, samples, sampleRate, channels} = record;
	if (
		record.kind !== FLUXER_VOICE_PUSH_SCREEN_AUDIO_PCM_KIND ||
		!(samples instanceof Float32Array) ||
		typeof generation !== 'number' ||
		!Number.isSafeInteger(generation) ||
		generation <= 0 ||
		sampleRate !== FLUXER_VOICE_SCREEN_AUDIO_SAMPLE_RATE_HZ ||
		typeof channels !== 'number' ||
		!Number.isInteger(channels) ||
		channels < 1 ||
		channels > FLUXER_VOICE_SCREEN_AUDIO_CHANNELS_MAX ||
		samples.length === 0 ||
		samples.length % channels !== 0 ||
		samples.length / channels > FLUXER_VOICE_SCREEN_AUDIO_CHUNK_FRAMES_MAX
	) {
		return null;
	}
	return {kind: FLUXER_VOICE_PUSH_SCREEN_AUDIO_PCM_KIND, generation, samples, sampleRate, channels};
}

export interface FluxerVoiceRendererCapabilities {
	readonly native: boolean;
}

export interface FluxerVoiceRendererAPI {
	readonly capabilities: FluxerVoiceRendererCapabilities;
	requestPort(): Promise<FluxerVoicePortResult>;
	prewarm(): Promise<boolean>;
	enableNative(): Promise<boolean>;
	onHostExit(listener: (exit: FluxerVoiceHostExit) => void): () => void;
	openPreviewSurfaces(): boolean;
}

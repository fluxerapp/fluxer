// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';

const MediaEngineVideoCodec = Object.freeze({
	UNSPECIFIED: '',
} as const);

type MediaEngineVideoCodec = (typeof MediaEngineVideoCodec)[keyof typeof MediaEngineVideoCodec];

export type MediaEngineVideoCodecSelection = MediaEngineVideoCodec | VoiceVideoCodecInternalName;

export const MediaEngineVideoSource = Object.freeze({
	CAMERA: 'camera',
	SCREEN: 'screen',
} as const);

export type MediaEngineVideoSource = (typeof MediaEngineVideoSource)[keyof typeof MediaEngineVideoSource];

export const MediaEngineAudioSource = Object.freeze({
	MICROPHONE: 'microphone',
	SCREEN_AUDIO: 'screenAudio',
} as const);

export type MediaEngineAudioSource = (typeof MediaEngineAudioSource)[keyof typeof MediaEngineAudioSource];

export const MediaEngineSinkSource = Object.freeze({
	CAMERA: 'camera',
	SCREEN: 'screen',
	SCREEN_AUDIO: 'screenAudio',
} as const);

export type MediaEngineSinkSource = (typeof MediaEngineSinkSource)[keyof typeof MediaEngineSinkSource];

export const LocalSendStreamType = Object.freeze({
	VIDEO: 'video',
	SCREEN: 'screen',
} as const);

export type LocalSendStreamType = (typeof LocalSendStreamType)[keyof typeof LocalSendStreamType];

export const MediaEngineTrackDirection = Object.freeze({
	SEND: 'send',
	RECEIVE: 'recv',
} as const);

export type MediaEngineTrackDirection = (typeof MediaEngineTrackDirection)[keyof typeof MediaEngineTrackDirection];

export const VoiceMediaKind = Object.freeze({
	AUDIO: 'audio',
	VIDEO: 'video',
} as const);

export type VoiceMediaKind = (typeof VoiceMediaKind)[keyof typeof VoiceMediaKind];

export const MediaEngineTrackSource = Object.freeze({
	MICROPHONE: 'microphone',
	CAMERA: 'camera',
	SCREEN_SHARE: 'screen_share',
	SCREEN_SHARE_AUDIO: 'screen_share_audio',
} as const);

export type MediaEngineTrackSource = (typeof MediaEngineTrackSource)[keyof typeof MediaEngineTrackSource];

export const MediaEngineVideoPublishDegradationPreference = Object.freeze({
	BALANCED: 'balanced',
	MAINTAIN_FRAMERATE: 'maintain-framerate',
	MAINTAIN_RESOLUTION: 'maintain-resolution',
} as const);

export type MediaEngineVideoPublishDegradationPreference =
	(typeof MediaEngineVideoPublishDegradationPreference)[keyof typeof MediaEngineVideoPublishDegradationPreference];

export const MediaEngineVideoScalabilityMode = Object.freeze({
	L1_T1: 'L1T1',
	L1_T2: 'L1T2',
	L1_T3: 'L1T3',
} as const);

export type MediaEngineVideoScalabilityMode =
	(typeof MediaEngineVideoScalabilityMode)[keyof typeof MediaEngineVideoScalabilityMode];

export const MediaEngineVideoContentHint = Object.freeze({
	MOTION: 'motion',
	DETAIL: 'detail',
	TEXT: 'text',
} as const);

export type MediaEngineVideoContentHint =
	(typeof MediaEngineVideoContentHint)[keyof typeof MediaEngineVideoContentHint];

export const HardwareConfidence = Object.freeze({
	CONFIRMED: 'confirmed',
	PROBABLE: 'probable',
	NONE: 'none',
} as const);

export type HardwareConfidence = (typeof HardwareConfidence)[keyof typeof HardwareConfidence];

export const NativeVideoInputKind = Object.freeze({
	CV_PIXEL_BUFFER: 'cvPixelBuffer',
	IO_SURFACE: 'ioSurface',
	D3_D11_TEXTURE: 'd3d11Texture',
	DMA_BUF: 'dmabuf',
	VULKAN_IMAGE: 'vulkanImage',
	CPU_POOLED: 'cpuPooled',
} as const);

export type NativeVideoInputKind = (typeof NativeVideoInputKind)[keyof typeof NativeVideoInputKind];

export const VideoCopyMode = Object.freeze({
	HARDWARE_FRAME: 'hwframe',
	HARDWARE_COPY: 'hwcopy',
	SOFTWARE_FRAME: 'swframe',
	SOFTWARE_ENCODE: 'swenc',
} as const);

export type VideoCopyMode = (typeof VideoCopyMode)[keyof typeof VideoCopyMode];

export const VideoEncoderBackend = Object.freeze({
	VIDEO_TOOLBOX: 'videotoolbox',
	NVENC: 'nvenc',
	QSV: 'qsv',
	AMF: 'amf',
	MEDIA_FOUNDATION: 'mediaFoundation',
	VAAPI: 'vaapi',
	SOFTWARE_FFMPEG: 'softwareFfmpeg',
	NONE: 'none',
} as const);

export type VideoEncoderBackend = (typeof VideoEncoderBackend)[keyof typeof VideoEncoderBackend];

export const VideoCapabilityPolicy = Object.freeze({
	REQUIRED: 'required',
	PREFERRED: 'preferred',
	DISABLED: 'disabled',
} as const);

export type VideoCapabilityPolicy = (typeof VideoCapabilityPolicy)[keyof typeof VideoCapabilityPolicy];

export interface CodecBackendCapability {
	readonly codec: MediaEngineVideoCodecSelection;
	readonly backend: VideoEncoderBackend;
	readonly hardware: HardwareConfidence;
	readonly inputKinds: ReadonlyArray<NativeVideoInputKind>;
	readonly formats: ReadonlyArray<string>;
	readonly copyMode: VideoCopyMode;
	readonly probeMethod: string | null;
	readonly failureReason: string | null;
}

export interface MediaEngineHardwareEncoderCapabilities {
	readonly available: boolean;
	readonly backend: VideoEncoderBackend;
	readonly compiled: boolean | null;
	readonly runtime: boolean | null;
	readonly codecs: ReadonlyArray<MediaEngineVideoCodecSelection>;
	readonly nativeInputs: ReadonlyArray<NativeVideoInputKind>;
	readonly rows: ReadonlyArray<CodecBackendCapability> | null;
	readonly disabledBackends: ReadonlyArray<VideoEncoderBackend> | null;
	readonly reason: string | null;
	readonly detail: string | null;
}

export const MediaEngineTransportProtocol = Object.freeze({
	QUIC: 'quic',
} as const);

export type MediaEngineTransportProtocol =
	(typeof MediaEngineTransportProtocol)[keyof typeof MediaEngineTransportProtocol];

export const MediaEngineTransportImplementation = Object.freeze({
	QUINN: 'quinn',
	WEBTRANSPORT: 'webtransport',
} as const);

export type MediaEngineTransportImplementation =
	(typeof MediaEngineTransportImplementation)[keyof typeof MediaEngineTransportImplementation];

export const MediaEngineE2EEImplementation = Object.freeze({
	NATIVE: 'native',
	WASM: 'wasm',
} as const);

export type MediaEngineE2EEImplementation =
	(typeof MediaEngineE2EEImplementation)[keyof typeof MediaEngineE2EEImplementation];

export const MediaEngineE2EEScope = Object.freeze({
	CALL: 'call',
	TRANSPORT: 'transport',
} as const);

export type MediaEngineE2EEScope = (typeof MediaEngineE2EEScope)[keyof typeof MediaEngineE2EEScope];

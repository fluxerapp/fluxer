// SPDX-License-Identifier: AGPL-3.0-or-later

export interface NativeCapabilities {
	engine: 'native';
	native: true;
	daveProtocolVersion: number;
	daveReady: boolean;
	enhancedNoise: 'available' | 'unavailable' | 'pending';
	hardwareEncoders: Array<NativeHardwareEncoder>;
	screenEncoders: Array<NativeScreenEncoder>;
	hardwareProbe: 'ready' | 'pending';
	virtualAudio: boolean;
	audioBackend: NativeAudioBackends;
	direct: boolean;
}

export interface NativeAudioBackends {
	input: 'system' | 'virtual';
	output: 'system' | 'virtual';
	screenAudio: 'system' | 'unavailable';
	detail?: string | null;
}

export type NativeVideoCodecName = 'av1' | 'h265' | 'h264' | 'vp8' | 'vp9';

export interface NativeHardwareEncoder {
	encoder: string;
	backend: string;
	codec: NativeVideoCodecName;
	compiled: boolean;
	device: boolean;
	confirmed: boolean;
}

export interface NativeScreenEncoder {
	codec: NativeVideoCodecName;
	hardware: boolean;
	software: boolean;
}

export interface NativeScreenSource {
	id: string;
	name: string;
}

export interface NativeAudioDevice {
	id: string;
	name: string;
	direction: 'input' | 'output';
	isDefault: boolean;
}

export interface NativePumpCommand {
	readonly kind: string;
}

export interface NativeStartScreenCommand extends NativePumpCommand {
	readonly kind: 'startScreenNative';
	readonly generation: number;
	readonly sourceId: string;
	readonly fps: number;
	readonly maxBitrate: number;
	readonly codecs: ReadonlyArray<NativeVideoCodecName>;
	readonly maxWidth?: number;
	readonly maxHeight?: number;
	readonly parentWindow?: string;
	readonly restoreToken?: string;
	readonly cursor?: 'always' | 'never' | 'auto';
	readonly encoderMode?: 'auto' | 'hardware' | 'software';
}

export type NativeMediaProtection = 'dave' | 'transport';

export interface NativeSessionOptions {
	readonly mediaProtection: NativeMediaProtection;
	readonly receiveOnly: boolean;
	readonly publishGeneration: number;
	readonly packetPriority?: boolean;
}

export interface NativeSetReceiveOnlyCommand extends NativePumpCommand {
	readonly kind: 'setReceiveOnly';
	readonly receiveOnly: boolean;
	readonly generation: number;
}

export interface NativeDirectPayloadCommand extends NativePumpCommand {
	readonly kind:
		| 'directPrepare'
		| 'directRemoteOffer'
		| 'directRemoteCandidate'
		| 'directIceServers'
		| 'directGrant'
		| 'directSwitch'
		| 'directEnd'
		| 'directWants';
	readonly payload: string;
}

export interface NativeDirectConsentCommand extends NativePumpCommand {
	readonly kind: 'directConsent';
	readonly consent: boolean;
	readonly relayOnly: boolean;
}

export interface NativeDirectCloseCommand extends NativePumpCommand {
	readonly kind: 'directClose';
	readonly directId: string;
	readonly generation: number;
}

export interface NativeDirectPayloadEvent extends NativePumpEvent {
	readonly kind: 'directLocalOffer' | 'directLocalCandidate' | 'directStatus';
	readonly payload: string;
}

export interface NativeDirectSupportedEvent extends NativePumpEvent {
	readonly kind: 'directSupported';
	readonly supported: boolean;
}

export interface NativePumpEvent {
	readonly kind: string;
	readonly [field: string]: unknown;
}

export interface NativeEncodedVideoMeta {
	track: 'camera' | 'screen';
	layer: number;
	codec: number;
	keyframe: boolean;
	rtpTimestamp: number;
	generation: number;
	temporalId?: number;
	temporalLayers?: number;
}

export interface FluxerVoiceNativeBinding {
	getCapabilities(): NativeCapabilities;
	getSettledCapabilities(): NativeCapabilities;
	listScreenSources(): Array<NativeScreenSource>;
	listAudioDevices(): Array<NativeAudioDevice>;
	onEvent(callback: (event: NativePumpEvent) => void): void;
	command(command: NativePumpCommand): boolean;
	pushEncodedVideo(buffer: Uint8Array, meta: NativeEncodedVideoMeta): boolean;
	pushScreenAudioPcm(samples: Float32Array, sampleRate: number, channels: number, generation?: number): boolean;
	shutdown(): void;
}

export interface NativeTakenSurface {
	readonly ioSurface: Buffer | null;
	readonly ntHandle: Buffer | null;
	readonly fds: Array<number> | null;
}

export interface FluxerVoiceSurfaceReceiverBinding {
	readonly endpoint: string;
	readonly held: number;
	setPeer(peerPid: number): void;
	take(slot: number, ntHandle: number | null): NativeTakenSurface;
	release(slot: number): void;
	close(): void;
}

export declare const FluxerVoiceNative: (new () => FluxerVoiceNativeBinding) | null;
export declare const FluxerVoiceSurfaceReceiver: (new (peerPid: number) => FluxerVoiceSurfaceReceiverBinding) | null;
export declare const moveProof: ((resumeCredential: Uint8Array, moveId: string) => string) | null;
export declare const discardPreviewHandle: ((ntHandle: number) => void) | null;
export declare const discardRemotePreviewHandle: ((endpoint: string, ntHandle: number) => void) | null;
export declare const loadError: Error | null;

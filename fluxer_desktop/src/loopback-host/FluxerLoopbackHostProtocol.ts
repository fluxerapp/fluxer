// SPDX-License-Identifier: AGPL-3.0-or-later

export const FLUXER_LOOPBACK_HOST_SERVICE_NAME = 'Fluxer Audio Capture';

export const FLUXER_LOOPBACK_HOST_OUTPUT_FILE_NAME = 'FluxerLoopbackHost.cjs';

const FLUXER_LOOPBACK_HOST_SCREEN_AUDIO_SAMPLE_RATE = 48_000;

const FLUXER_LOOPBACK_HOST_SCREEN_AUDIO_CHANNELS_MAX = 2;

export const FLUXER_LOOPBACK_HOST_SINK_REFUSED = 'voice-host-refused-frame';

export type FluxerLoopbackCaptureScope = 'process' | 'system' | 'session-mixer';

export interface FluxerLoopbackCaptureOptions {
	readonly includeProcessTree: boolean;
	readonly captureScope: FluxerLoopbackCaptureScope;
	readonly endpoints?: Array<string>;
	readonly ownerPid: number;
}

export interface FluxerLoopbackBackendInfo {
	readonly supported: boolean;
	readonly reason?: string;
	readonly processSupported?: boolean;
	readonly systemSupported?: boolean;
	readonly systemExcludesSelf?: boolean;
	readonly processIncludeSupported?: boolean;
	readonly processExcludeSupported?: boolean;
	readonly sessionMixerSupported?: boolean;
	readonly systemLoopbackMode?: string;
	readonly minWindowsBuild?: number;
	readonly minWindowsVersionLabel?: string;
	readonly detectedWindowsBuild?: number;
}

export type FluxerLoopbackDescription =
	| {
			readonly loaded: true;
			readonly isSupported: boolean;
			readonly backendInfo: FluxerLoopbackBackendInfo | null;
	  }
	| {readonly loaded: false; readonly notInstalled: boolean; readonly detail: string};

export interface FluxerLoopbackPlaybackDevice {
	readonly id: string;
	readonly name: string;
	readonly isDefault: boolean;
	readonly sessions: ReadonlyArray<{
		readonly pid: number;
		readonly rootPid: number;
		readonly exe: string;
		readonly state: 'active' | 'inactive';
		readonly excluded: boolean;
	}>;
}

export type FluxerLoopbackRequest =
	| {readonly type: 'describe'}
	| {readonly type: 'pidFromHwnd'; readonly hwnd: bigint}
	| {readonly type: 'resolveAudioRootPid'; readonly pid: number; readonly ownerPid: number}
	| {readonly type: 'listPlaybackDevices'; readonly ownerPid: number}
	| {readonly type: 'setEndpoints'; readonly captureId: string; readonly endpoints: Array<string>};

export type MainToFluxerLoopbackHostMessage =
	| (FluxerLoopbackRequest & {readonly requestId: number})
	| {
			readonly type: 'start';
			readonly captureId: string;
			readonly pid: number;
			readonly options: FluxerLoopbackCaptureOptions;
	  }
	| {readonly type: 'stop'; readonly captureId: string}
	| {readonly type: 'shutdown'};

export interface FluxerLoopbackFrame {
	readonly sampleRate: number;
	readonly channels: number;
	readonly timestampUs: number | bigint;
	readonly samples: Float32Array;
}

export type FluxerLoopbackHostToMainMessage =
	| {readonly type: 'reply'; readonly requestId: number; readonly ok: true; readonly value: unknown}
	| {readonly type: 'reply'; readonly requestId: number; readonly ok: false; readonly error: string}
	| {readonly type: 'started'; readonly captureId: string}
	| ({readonly type: 'frame'; readonly captureId: string} & FluxerLoopbackFrame)
	| {readonly type: 'error'; readonly captureId: string; readonly message: string}
	| {readonly type: 'refused'; readonly captureId: string}
	| {readonly type: 'closed'; readonly captureId: string};

export function isFluxerLoopbackScreenAudioFormat(sampleRate: number, channels: number): boolean {
	return (
		sampleRate === FLUXER_LOOPBACK_HOST_SCREEN_AUDIO_SAMPLE_RATE &&
		Number.isInteger(channels) &&
		channels >= 1 &&
		channels <= FLUXER_LOOPBACK_HOST_SCREEN_AUDIO_CHANNELS_MAX
	);
}

export function readFluxerLoopbackHostMessage(message: unknown): FluxerLoopbackHostToMainMessage | null {
	if (typeof message !== 'object' || message === null) {
		return null;
	}
	const record = message as Record<string, unknown>;
	if (record.type === 'reply') {
		return typeof record.requestId === 'number' && typeof record.ok === 'boolean'
			? (record as unknown as FluxerLoopbackHostToMainMessage)
			: null;
	}
	if (typeof record.captureId !== 'string') {
		return null;
	}
	switch (record.type) {
		case 'started':
		case 'refused':
		case 'closed':
			return record as unknown as FluxerLoopbackHostToMainMessage;
		case 'error':
			return typeof record.message === 'string' ? (record as unknown as FluxerLoopbackHostToMainMessage) : null;
		case 'frame':
			return record.samples instanceof Float32Array ? (record as unknown as FluxerLoopbackHostToMainMessage) : null;
		default:
			return null;
	}
}

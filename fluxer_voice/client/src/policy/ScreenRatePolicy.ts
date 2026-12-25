// SPDX-License-Identifier: AGPL-3.0-or-later

import {type VideoEncoderSupportProbe, videoEncoderSupported} from '../media/WebCodecsVideoConfig';

const FLUXER_VOICE_SCREEN_FRAME_RATES = [15, 30, 60, 120] as const;

export type FluxerVoiceScreenFrameRate = (typeof FLUXER_VOICE_SCREEN_FRAME_RATES)[number];

export type FluxerVoiceScreenCodec = 'h264' | 'vp8' | 'vp9' | 'av1' | 'h265';

export const FluxerVoiceScreenRateBlock = Object.freeze({
	LEVEL: 'level',
	PROBING: 'probing',
	ENCODER: 'encoder',
	DISPLAY: 'display',
} as const);

export type FluxerVoiceScreenRateBlock = (typeof FluxerVoiceScreenRateBlock)[keyof typeof FluxerVoiceScreenRateBlock];

export interface FluxerVoiceScreenSize {
	readonly width: number;
	readonly height: number;
}

interface FluxerVoiceScreenRateCaps {
	readonly screen_max_framerate: number;
}

interface FluxerVoiceScreenRateInput {
	readonly caps: FluxerVoiceScreenRateCaps;
	readonly codec: FluxerVoiceScreenCodec | null;
	readonly size: FluxerVoiceScreenSize;
	readonly probe: boolean | null;
	readonly displayFrameRate: number | null;
}

export interface FluxerVoiceScreenRateOption {
	readonly frameRate: FluxerVoiceScreenFrameRate;
	readonly blocked: FluxerVoiceScreenRateBlock | null;
}

export const FLUXER_VOICE_HIGH_FRAME_RATE = 120;
const DISPLAY_LIMITED_FRAME_RATE = 60;
const MACROBLOCK_SIZE = 16;
const H264_LEVEL_5_2_MAX_MACROBLOCKS_PER_SECOND = 2_073_600;

function macroblocksPerSecond(size: FluxerVoiceScreenSize, frameRate: number): number {
	return Math.ceil(size.width / MACROBLOCK_SIZE) * Math.ceil(size.height / MACROBLOCK_SIZE) * frameRate;
}

function levelAllows(codec: FluxerVoiceScreenCodec | null, size: FluxerVoiceScreenSize, frameRate: number): boolean {
	if (codec !== null && codec !== 'h264' && codec !== 'vp8') return true;
	return macroblocksPerSecond(size, frameRate) <= H264_LEVEL_5_2_MAX_MACROBLOCKS_PER_SECOND;
}

function blockFor(
	input: FluxerVoiceScreenRateInput,
	frameRate: FluxerVoiceScreenFrameRate,
): FluxerVoiceScreenRateBlock | null {
	if (!levelAllows(input.codec, input.size, frameRate)) return FluxerVoiceScreenRateBlock.LEVEL;
	if (frameRate < FLUXER_VOICE_HIGH_FRAME_RATE) return null;
	if (input.probe === null) return FluxerVoiceScreenRateBlock.PROBING;
	if (!input.probe) return FluxerVoiceScreenRateBlock.ENCODER;
	if (input.displayFrameRate !== null && input.displayFrameRate <= DISPLAY_LIMITED_FRAME_RATE) {
		return FluxerVoiceScreenRateBlock.DISPLAY;
	}
	return null;
}

export function fluxerVoiceScreenRateOptions(
	input: FluxerVoiceScreenRateInput,
): ReadonlyArray<FluxerVoiceScreenRateOption> {
	return FLUXER_VOICE_SCREEN_FRAME_RATES.filter((frameRate) => frameRate <= input.caps.screen_max_framerate).map(
		(frameRate) => ({frameRate, blocked: blockFor(input, frameRate)}),
	);
}

export const FluxerVoiceScreenEncoder = Object.freeze({
	WEB: 'web',
	NATIVE: 'native',
} as const);

export type FluxerVoiceScreenEncoder = (typeof FluxerVoiceScreenEncoder)[keyof typeof FluxerVoiceScreenEncoder];

export function fluxerVoiceSoftwareH264Clamped(
	codec: FluxerVoiceScreenCodec | null,
	h264HardwareEncode: boolean | null,
	encoder: FluxerVoiceScreenEncoder = FluxerVoiceScreenEncoder.WEB,
): boolean {
	if (encoder === FluxerVoiceScreenEncoder.NATIVE) return false;
	return (codec === null || codec === 'h264') && h264HardwareEncode !== true;
}

export interface FluxerVoiceCommittedScreenClamp {
	readonly softwareEncoderClamped: boolean;
	readonly screenRateCodec: FluxerVoiceScreenCodec | null;
}

export function fluxerVoiceScreenClampStale(
	committed: FluxerVoiceCommittedScreenClamp,
	codec: FluxerVoiceScreenCodec | null,
	h264HardwareEncode: boolean | null,
	encoder: FluxerVoiceScreenEncoder = FluxerVoiceScreenEncoder.WEB,
): boolean {
	return (
		committed.screenRateCodec !== codec ||
		committed.softwareEncoderClamped !== fluxerVoiceSoftwareH264Clamped(codec, h264HardwareEncode, encoder)
	);
}

export function fluxerVoiceScreenRateSelectable(blocked: FluxerVoiceScreenRateBlock | null): boolean {
	return blocked === null || blocked === FluxerVoiceScreenRateBlock.DISPLAY;
}

export function capFluxerVoiceScreenFrameRate<R extends number>(
	frameRate: R,
	options: ReadonlyArray<FluxerVoiceScreenRateOption>,
): R | FluxerVoiceScreenFrameRate {
	let capped: FluxerVoiceScreenFrameRate | null = null;
	for (const option of options) {
		if (fluxerVoiceScreenRateSelectable(option.blocked) && option.frameRate <= frameRate) capped = option.frameRate;
	}
	return capped ?? frameRate;
}

export interface FluxerVoiceDisplayRate {
	readonly targetFrameRate: number | null;
	readonly source: string | null;
	readonly frameRate: number | null;
}

export const EMPTY_FLUXER_VOICE_DISPLAY_RATE: FluxerVoiceDisplayRate = Object.freeze({
	targetFrameRate: null,
	source: null,
	frameRate: null,
});

export function retargetFluxerVoiceDisplayRate(
	state: FluxerVoiceDisplayRate,
	targetFrameRate: number | null,
	source: string | null,
): FluxerVoiceDisplayRate {
	if (state.targetFrameRate === targetFrameRate && state.source === source) return state;
	return {targetFrameRate, source, frameRate: null};
}

export function sampleFluxerVoiceDisplayRate(
	state: FluxerVoiceDisplayRate,
	requestedFrameRate: number | null,
	reportedFrameRate: number | undefined,
): FluxerVoiceDisplayRate {
	if (state.targetFrameRate !== FLUXER_VOICE_HIGH_FRAME_RATE) return state;
	if (requestedFrameRate === null || requestedFrameRate < FLUXER_VOICE_HIGH_FRAME_RATE) return state;
	if (reportedFrameRate === undefined || !Number.isFinite(reportedFrameRate)) return state;
	if (state.frameRate === reportedFrameRate) return state;
	return {...state, frameRate: reportedFrameRate};
}

const PROBE_CODEC_STRINGS: Readonly<Record<FluxerVoiceScreenCodec, string>> = Object.freeze({
	h264: 'avc1.640034',
	vp8: 'vp8',
	vp9: 'vp09.00.52.08',
	av1: 'av01.0.16M.08',
	h265: 'hvc1.1.6.L156.B0',
});

const probeResults = new Map<string, boolean>();
const pendingProbes = new Map<string, Promise<boolean>>();

function probeKey(codec: FluxerVoiceScreenCodec, size: FluxerVoiceScreenSize): string {
	return `${codec}:${size.width}x${size.height}`;
}

export function fluxerVoiceScreenRateProbeResult(
	codec: FluxerVoiceScreenCodec,
	size: FluxerVoiceScreenSize,
): boolean | null {
	return probeResults.get(probeKey(codec, size)) ?? null;
}

async function runProbe(
	encoder: VideoEncoderSupportProbe | undefined,
	codec: FluxerVoiceScreenCodec,
	size: FluxerVoiceScreenSize,
	bitrate: number,
): Promise<boolean> {
	return videoEncoderSupported(encoder, ({hardwareAcceleration, bitrateMode}) => ({
		codec: PROBE_CODEC_STRINGS[codec],
		width: size.width,
		height: size.height,
		framerate: FLUXER_VOICE_HIGH_FRAME_RATE,
		bitrate,
		bitrateMode,
		hardwareAcceleration,
	}));
}

export function probeFluxerVoiceScreenRate(
	codec: FluxerVoiceScreenCodec,
	size: FluxerVoiceScreenSize,
	bitrate: number,
): Promise<boolean> {
	const key = probeKey(codec, size);
	const cached = probeResults.get(key);
	if (cached !== undefined) return Promise.resolve(cached);
	const pending = pendingProbes.get(key);
	if (pending) return pending;
	const encoder = (globalThis as {VideoEncoder?: VideoEncoderSupportProbe}).VideoEncoder;
	const promise = runProbe(encoder, codec, size, bitrate)
		.then((supported) => {
			probeResults.set(key, supported);
			return supported;
		})
		.finally(() => {
			pendingProbes.delete(key);
		});
	pendingProbes.set(key, promise);
	return promise;
}

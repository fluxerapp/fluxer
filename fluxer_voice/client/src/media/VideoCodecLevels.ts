// SPDX-License-Identifier: AGPL-3.0-or-later

import {MAX_VIDEO_FRAME_RATE, SCREEN_SHARE_PRESET_MAX_DIMENSIONS} from '../internal/VideoCaptureLimits';
import {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';

export interface VideoCodecLevelInput {
	readonly width: number;
	readonly height: number;
	readonly framerate: number;
}

interface H264Level {
	readonly levelIdc: number;
	readonly maxMacroblocksPerSecond: number;
	readonly maxFrameMacroblocks: number;
}

const H264_LEVELS: ReadonlyArray<H264Level> = Object.freeze([
	{levelIdc: 31, maxMacroblocksPerSecond: 108000, maxFrameMacroblocks: 3600},
	{levelIdc: 32, maxMacroblocksPerSecond: 216000, maxFrameMacroblocks: 5120},
	{levelIdc: 40, maxMacroblocksPerSecond: 245760, maxFrameMacroblocks: 8192},
	{levelIdc: 41, maxMacroblocksPerSecond: 245760, maxFrameMacroblocks: 8192},
	{levelIdc: 42, maxMacroblocksPerSecond: 522240, maxFrameMacroblocks: 8704},
	{levelIdc: 50, maxMacroblocksPerSecond: 589824, maxFrameMacroblocks: 22080},
	{levelIdc: 51, maxMacroblocksPerSecond: 983040, maxFrameMacroblocks: 36864},
	{levelIdc: 52, maxMacroblocksPerSecond: 2073600, maxFrameMacroblocks: 36864},
	{levelIdc: 60, maxMacroblocksPerSecond: 4177920, maxFrameMacroblocks: 139264},
	{levelIdc: 61, maxMacroblocksPerSecond: 8355840, maxFrameMacroblocks: 139264},
	{levelIdc: 62, maxMacroblocksPerSecond: 16711680, maxFrameMacroblocks: 139264},
]);

interface H265Level {
	readonly generalLevelIdc: number;
	readonly maxLumaPictureSize: number;
	readonly maxLumaSampleRate: number;
}

const H265_MAIN_TIER_LEVELS: ReadonlyArray<H265Level> = Object.freeze([
	{generalLevelIdc: 93, maxLumaPictureSize: 983040, maxLumaSampleRate: 33177600},
	{generalLevelIdc: 120, maxLumaPictureSize: 2228224, maxLumaSampleRate: 66846720},
	{generalLevelIdc: 123, maxLumaPictureSize: 2228224, maxLumaSampleRate: 133693440},
	{generalLevelIdc: 150, maxLumaPictureSize: 8912896, maxLumaSampleRate: 267386880},
	{generalLevelIdc: 153, maxLumaPictureSize: 8912896, maxLumaSampleRate: 534773760},
	{generalLevelIdc: 156, maxLumaPictureSize: 8912896, maxLumaSampleRate: 1069547520},
	{generalLevelIdc: 180, maxLumaPictureSize: 35651584, maxLumaSampleRate: 1069547520},
	{generalLevelIdc: 183, maxLumaPictureSize: 35651584, maxLumaSampleRate: 2139095040},
	{generalLevelIdc: 186, maxLumaPictureSize: 35651584, maxLumaSampleRate: 4278190080},
]);

interface VP9Level {
	readonly level: number;
	readonly maxLumaSampleRate: number;
	readonly maxLumaPictureSize: number;
	readonly maxDimension: number;
}

const VP9_LEVELS: ReadonlyArray<VP9Level> = Object.freeze([
	{level: 10, maxLumaSampleRate: 829440, maxLumaPictureSize: 36864, maxDimension: 512},
	{level: 11, maxLumaSampleRate: 2764800, maxLumaPictureSize: 73728, maxDimension: 768},
	{level: 20, maxLumaSampleRate: 4608000, maxLumaPictureSize: 122880, maxDimension: 960},
	{level: 21, maxLumaSampleRate: 9216000, maxLumaPictureSize: 245760, maxDimension: 1344},
	{level: 30, maxLumaSampleRate: 20736000, maxLumaPictureSize: 552960, maxDimension: 2048},
	{level: 31, maxLumaSampleRate: 36864000, maxLumaPictureSize: 983040, maxDimension: 2752},
	{level: 40, maxLumaSampleRate: 83558400, maxLumaPictureSize: 2228224, maxDimension: 4160},
	{level: 41, maxLumaSampleRate: 160432128, maxLumaPictureSize: 2228224, maxDimension: 4160},
	{level: 50, maxLumaSampleRate: 311951360, maxLumaPictureSize: 8912896, maxDimension: 8384},
	{level: 51, maxLumaSampleRate: 588251136, maxLumaPictureSize: 8912896, maxDimension: 8384},
	{level: 52, maxLumaSampleRate: 1176502272, maxLumaPictureSize: 8912896, maxDimension: 8384},
	{level: 60, maxLumaSampleRate: 1176502272, maxLumaPictureSize: 35651584, maxDimension: 16832},
	{level: 61, maxLumaSampleRate: 2353004544, maxLumaPictureSize: 35651584, maxDimension: 16832},
	{level: 62, maxLumaSampleRate: 4706009088, maxLumaPictureSize: 35651584, maxDimension: 16832},
]);

interface AV1Level {
	readonly seqLevelIdx: number;
	readonly maxPictureSize: number;
	readonly maxHorizontalSize: number;
	readonly maxVerticalSize: number;
	readonly maxDisplayRate: number;
	readonly maxDecodeRate: number;
}

const AV1_LEVELS: ReadonlyArray<AV1Level> = Object.freeze([
	{
		seqLevelIdx: 4,
		maxPictureSize: 665856,
		maxHorizontalSize: 4352,
		maxVerticalSize: 2448,
		maxDisplayRate: 19975680,
		maxDecodeRate: 24969600,
	},
	{
		seqLevelIdx: 5,
		maxPictureSize: 1065024,
		maxHorizontalSize: 5504,
		maxVerticalSize: 3096,
		maxDisplayRate: 31950720,
		maxDecodeRate: 39938400,
	},
	{
		seqLevelIdx: 8,
		maxPictureSize: 2359296,
		maxHorizontalSize: 6144,
		maxVerticalSize: 3456,
		maxDisplayRate: 70778880,
		maxDecodeRate: 77856768,
	},
	{
		seqLevelIdx: 9,
		maxPictureSize: 2359296,
		maxHorizontalSize: 6144,
		maxVerticalSize: 3456,
		maxDisplayRate: 141557760,
		maxDecodeRate: 155713536,
	},
	{
		seqLevelIdx: 12,
		maxPictureSize: 8912896,
		maxHorizontalSize: 8192,
		maxVerticalSize: 4352,
		maxDisplayRate: 267386880,
		maxDecodeRate: 273715200,
	},
	{
		seqLevelIdx: 13,
		maxPictureSize: 8912896,
		maxHorizontalSize: 8192,
		maxVerticalSize: 4352,
		maxDisplayRate: 534773760,
		maxDecodeRate: 547430400,
	},
	{
		seqLevelIdx: 14,
		maxPictureSize: 8912896,
		maxHorizontalSize: 8192,
		maxVerticalSize: 4352,
		maxDisplayRate: 1069547520,
		maxDecodeRate: 1094860800,
	},
	{
		seqLevelIdx: 15,
		maxPictureSize: 8912896,
		maxHorizontalSize: 8192,
		maxVerticalSize: 4352,
		maxDisplayRate: 1069547520,
		maxDecodeRate: 1176502272,
	},
	{
		seqLevelIdx: 16,
		maxPictureSize: 35651584,
		maxHorizontalSize: 16384,
		maxVerticalSize: 8704,
		maxDisplayRate: 1069547520,
		maxDecodeRate: 1176502272,
	},
	{
		seqLevelIdx: 17,
		maxPictureSize: 35651584,
		maxHorizontalSize: 16384,
		maxVerticalSize: 8704,
		maxDisplayRate: 2139095040,
		maxDecodeRate: 2189721600,
	},
	{
		seqLevelIdx: 18,
		maxPictureSize: 35651584,
		maxHorizontalSize: 16384,
		maxVerticalSize: 8704,
		maxDisplayRate: 4278190080,
		maxDecodeRate: 4379443200,
	},
	{
		seqLevelIdx: 19,
		maxPictureSize: 35651584,
		maxHorizontalSize: 16384,
		maxVerticalSize: 8704,
		maxDisplayRate: 4278190080,
		maxDecodeRate: 4706009088,
	},
]);

function firstFitting<T>(levels: ReadonlyArray<T>, fits: (level: T) => boolean): T {
	return levels.find(fits) ?? levels[levels.length - 1];
}

function h264LevelIdc({width, height, framerate}: VideoCodecLevelInput): number {
	const widthMacroblocks = Math.ceil(width / 16);
	const heightMacroblocks = Math.ceil(height / 16);
	const frameMacroblocks = widthMacroblocks * heightMacroblocks;
	return firstFitting(H264_LEVELS, (level) => {
		const maxEdgeMacroblocks = Math.sqrt(level.maxFrameMacroblocks * 8);
		return (
			frameMacroblocks <= level.maxFrameMacroblocks &&
			frameMacroblocks * framerate <= level.maxMacroblocksPerSecond &&
			widthMacroblocks <= maxEdgeMacroblocks &&
			heightMacroblocks <= maxEdgeMacroblocks
		);
	}).levelIdc;
}

function h265GeneralLevelIdc({width, height, framerate}: VideoCodecLevelInput): number {
	const pictureSize = width * height;
	return firstFitting(H265_MAIN_TIER_LEVELS, (level) => {
		const maxEdge = Math.sqrt(level.maxLumaPictureSize * 8);
		return (
			pictureSize <= level.maxLumaPictureSize &&
			pictureSize * framerate <= level.maxLumaSampleRate &&
			width <= maxEdge &&
			height <= maxEdge
		);
	}).generalLevelIdc;
}

function vp9Level({width, height, framerate}: VideoCodecLevelInput): number {
	const pictureSize = width * height;
	return firstFitting(
		VP9_LEVELS,
		(level) =>
			pictureSize <= level.maxLumaPictureSize &&
			pictureSize * framerate <= level.maxLumaSampleRate &&
			Math.max(width, height) <= level.maxDimension,
	).level;
}

function av1SeqLevelIdx({width, height, framerate}: VideoCodecLevelInput): number {
	const pictureSize = width * height;
	return firstFitting(
		AV1_LEVELS,
		(level) =>
			pictureSize <= level.maxPictureSize &&
			width <= level.maxHorizontalSize &&
			height <= level.maxVerticalSize &&
			pictureSize * framerate <= level.maxDisplayRate &&
			pictureSize * framerate <= level.maxDecodeRate,
	).seqLevelIdx;
}

function twoDigits(value: number): string {
	return value.toString().padStart(2, '0');
}

export function webCodecsVideoCodecString(codec: VoiceVideoCodecInternalName, input: VideoCodecLevelInput): string {
	switch (codec) {
		case VoiceVideoCodecInternalName.VP8:
			return 'vp8';
		case VoiceVideoCodecInternalName.VP9:
			return `vp09.00.${twoDigits(vp9Level(input))}.08`;
		case VoiceVideoCodecInternalName.H264:
			return `avc1.4200${h264LevelIdc(input).toString(16).padStart(2, '0')}`;
		case VoiceVideoCodecInternalName.H265:
			return `hev1.1.6.L${h265GeneralLevelIdc(input)}.B0`;
		case VoiceVideoCodecInternalName.AV1:
			return `av01.0.${twoDigits(av1SeqLevelIdx(input))}M.08`;
	}
}

export const WEB_VIDEO_DECODER_LEVEL_INPUT: VideoCodecLevelInput = Object.freeze({
	width: SCREEN_SHARE_PRESET_MAX_DIMENSIONS.width,
	height: SCREEN_SHARE_PRESET_MAX_DIMENSIONS.height,
	framerate: MAX_VIDEO_FRAME_RATE,
});

// SPDX-License-Identifier: AGPL-3.0-or-later

import {errorMessage} from '@electron/common/ErrorMessage';
import {readFluxerVoicePreviewSlot} from '@electron/voice-host/FluxerVoiceHostProtocol';

const FLUXER_VOICE_PREVIEW_PIXEL_FORMATS = Object.freeze(['nv12', 'bgra', 'rgba'] as const);
type FluxerVoicePreviewPixelFormat = (typeof FLUXER_VOICE_PREVIEW_PIXEL_FORMATS)[number];

const PREVIEW_DIMENSION_MAX = 16_384;
const PREVIEW_PLANES_MAX = 4;
const COLOR_FIELD_PATTERN = /^[a-z0-9-]{1,24}$/;
const MODIFIER_PATTERN = /^[0-9]{1,20}$/;

interface FluxerVoicePreviewColorSpace {
	readonly primaries: string;
	readonly transfer: string;
	readonly matrix: string;
	readonly range: string;
}

interface FluxerVoicePreviewRect {
	readonly x: number;
	readonly y: number;
	readonly width: number;
	readonly height: number;
}

interface FluxerVoicePreviewPlane {
	readonly fdIndex: number;
	readonly offset: number;
	readonly stride: number;
	readonly size: number;
}

interface FluxerVoicePreviewSurfaceExport {
	readonly slot: number;
	readonly pixelFormat: FluxerVoicePreviewPixelFormat;
	readonly width: number;
	readonly height: number;
	readonly visibleRect: FluxerVoicePreviewRect;
	readonly colorSpace: FluxerVoicePreviewColorSpace;
	readonly ntHandle: number | null;
	readonly modifier: string | null;
	readonly planes: ReadonlyArray<FluxerVoicePreviewPlane>;
}

interface FluxerVoiceTakenSurface {
	readonly ioSurface?: Buffer | null;
	readonly ntHandle?: Buffer | null;
	readonly fds?: ReadonlyArray<number> | null;
}

export interface FluxerVoiceSurfaceReceiver {
	readonly endpoint: string;
	setPeer(peerPid: number): void;
	take(slot: number, ntHandle: number | null): FluxerVoiceTakenSurface;
	release(slot: number): void;
	close(): void;
}

export interface FluxerVoicePreviewTextureInfo {
	readonly pixelFormat: FluxerVoicePreviewPixelFormat;
	readonly codedSize: {readonly width: number; readonly height: number};
	readonly visibleRect: FluxerVoicePreviewRect;
	readonly colorSpace: FluxerVoicePreviewColorSpace;
	readonly handle:
		| {readonly ioSurface: Buffer}
		| {readonly ntHandle: Buffer}
		| {
				readonly nativePixmap: {
					readonly planes: ReadonlyArray<{
						readonly stride: number;
						readonly offset: number;
						readonly size: number;
						readonly fd: number;
					}>;
					readonly modifier: string;
					readonly supportsZeroCopyWebGpuImport: boolean;
				};
		  };
}

export interface FluxerVoiceImportedPreviewTexture {
	release(): void;
}

export interface FluxerVoicePreviewSurfaceDependencies {
	readonly receiver: (hostPid: number) => FluxerVoiceSurfaceReceiver | null;
	readonly importTexture: (info: FluxerVoicePreviewTextureInfo) => FluxerVoiceImportedPreviewTexture;
	readonly discardHandle: (ntHandle: number) => void;
	readonly log: (message: string, detail?: unknown) => void;
}

function isUint32(value: unknown): value is number {
	return typeof value === 'number' && Number.isInteger(value) && value >= 0 && value <= 0xffff_ffff;
}

function isDimension(value: unknown): value is number {
	return isUint32(value) && value >= 2 && value <= PREVIEW_DIMENSION_MAX;
}

function readVisibleRect(value: unknown, width: number, height: number): FluxerVoicePreviewRect | null {
	if (typeof value !== 'object' || value === null) {
		return null;
	}
	const rect = value as Record<string, unknown>;
	if (
		!isUint32(rect.x) ||
		!isUint32(rect.y) ||
		!isUint32(rect.width) ||
		!isUint32(rect.height) ||
		rect.width === 0 ||
		rect.height === 0 ||
		rect.x + rect.width > width ||
		rect.y + rect.height > height
	) {
		return null;
	}
	return {x: rect.x, y: rect.y, width: rect.width, height: rect.height};
}

function readColorSpace(value: unknown): FluxerVoicePreviewColorSpace | null {
	if (typeof value !== 'object' || value === null) {
		return null;
	}
	const record = value as Record<string, unknown>;
	const fields = [record.primaries, record.transfer, record.matrix, record.range];
	if (!fields.every((field) => typeof field === 'string' && COLOR_FIELD_PATTERN.test(field))) {
		return null;
	}
	return {
		primaries: record.primaries as string,
		transfer: record.transfer as string,
		matrix: record.matrix as string,
		range: record.range as string,
	};
}

function readPlanes(value: unknown): ReadonlyArray<FluxerVoicePreviewPlane> | null {
	if (!Array.isArray(value) || value.length > PREVIEW_PLANES_MAX) {
		return null;
	}
	const planes: Array<FluxerVoicePreviewPlane> = [];
	for (const entry of value) {
		const plane = entry as Record<string, unknown> | null;
		if (
			plane === null ||
			typeof plane !== 'object' ||
			!isUint32(plane.fdIndex) ||
			plane.fdIndex >= PREVIEW_PLANES_MAX ||
			!isUint32(plane.offset) ||
			!isUint32(plane.stride) ||
			!isUint32(plane.size)
		) {
			return null;
		}
		planes.push({fdIndex: plane.fdIndex, offset: plane.offset, stride: plane.stride, size: plane.size});
	}
	return planes;
}

function parseFluxerVoicePreviewSurfaceExport(value: unknown): FluxerVoicePreviewSurfaceExport | null {
	if (typeof value !== 'object' || value === null) {
		return null;
	}
	const record = value as Record<string, unknown>;
	const slot = readFluxerVoicePreviewSlot(record.slot);
	const pixelFormat = FLUXER_VOICE_PREVIEW_PIXEL_FORMATS.find((format) => format === record.pixelFormat);
	const colorSpace = readColorSpace(record.colorSpace);
	const planes = readPlanes(record.planes ?? []);
	const ntHandle = record.ntHandle ?? null;
	const modifier = record.modifier ?? null;
	if (!isDimension(record.width) || !isDimension(record.height)) {
		return null;
	}
	const visibleRect = readVisibleRect(record.visibleRect, record.width, record.height);
	if (
		slot === null ||
		pixelFormat === undefined ||
		visibleRect === null ||
		colorSpace === null ||
		planes === null ||
		(ntHandle !== null && (typeof ntHandle !== 'number' || !Number.isSafeInteger(ntHandle) || ntHandle === 0)) ||
		(modifier !== null && (typeof modifier !== 'string' || !MODIFIER_PATTERN.test(modifier)))
	) {
		return null;
	}
	return {
		slot,
		pixelFormat,
		width: record.width,
		height: record.height,
		visibleRect,
		colorSpace,
		ntHandle: ntHandle as number | null,
		modifier: modifier as string | null,
		planes,
	};
}

function readFluxerVoicePreviewNtHandle(value: unknown): number | null {
	if (typeof value !== 'object' || value === null) {
		return null;
	}
	const ntHandle = (value as Record<string, unknown>).ntHandle;
	if (typeof ntHandle !== 'number' || !Number.isSafeInteger(ntHandle) || ntHandle === 0 || ntHandle === -1) {
		return null;
	}
	return ntHandle;
}

function discardFluxerVoicePreviewHandle(deps: FluxerVoicePreviewSurfaceDependencies, value: unknown): void {
	const ntHandle = readFluxerVoicePreviewNtHandle(value);
	if (ntHandle === null) {
		return;
	}
	try {
		deps.discardHandle(ntHandle);
	} catch (error) {
		deps.log('The preview surface handle could not be closed', {ntHandle, error: errorMessage(error)});
	}
}

function fluxerVoicePreviewTextureInfo(
	surface: FluxerVoicePreviewSurfaceExport,
	taken: FluxerVoiceTakenSurface,
): FluxerVoicePreviewTextureInfo | null {
	const base = {
		pixelFormat: surface.pixelFormat,
		codedSize: {width: surface.width, height: surface.height},
		visibleRect: surface.visibleRect,
		colorSpace: surface.colorSpace,
	};
	if (taken.ioSurface instanceof Buffer) {
		return {...base, handle: {ioSurface: taken.ioSurface}};
	}
	if (taken.ntHandle instanceof Buffer) {
		return {...base, handle: {ntHandle: taken.ntHandle}};
	}
	const fds = taken.fds;
	if (fds == null || surface.planes.length === 0 || surface.modifier === null) {
		return null;
	}
	const planes = [];
	for (const plane of surface.planes) {
		const fd = fds[plane.fdIndex];
		if (fd === undefined || !Number.isInteger(fd) || fd < 0) {
			return null;
		}
		planes.push({stride: plane.stride, offset: plane.offset, size: plane.size, fd});
	}
	return {
		...base,
		handle: {nativePixmap: {planes, modifier: surface.modifier, supportsZeroCopyWebGpuImport: false}},
	};
}

class FluxerVoicePreviewSurfaceHost {
	private readonly deps: FluxerVoicePreviewSurfaceDependencies;
	private receiver: FluxerVoiceSurfaceReceiver | null;
	readonly endpoint: string;

	constructor(deps: FluxerVoicePreviewSurfaceDependencies, receiver: FluxerVoiceSurfaceReceiver) {
		this.deps = deps;
		this.receiver = receiver;
		this.endpoint = receiver.endpoint;
	}

	async deliver(
		hostPid: number | null,
		value: unknown,
		send: (texture: FluxerVoiceImportedPreviewTexture, slot: number) => Promise<void>,
	): Promise<boolean> {
		const receiver = this.receiver;
		const surface = parseFluxerVoicePreviewSurfaceExport(value);
		if (receiver === null || surface === null || hostPid === null) {
			discardFluxerVoicePreviewHandle(this.deps, value);
			return false;
		}
		let texture: FluxerVoiceImportedPreviewTexture;
		try {
			receiver.setPeer(hostPid);
			const info = fluxerVoicePreviewTextureInfo(surface, receiver.take(surface.slot, surface.ntHandle));
			if (info === null) {
				return false;
			}
			texture = this.deps.importTexture(info);
		} catch (error) {
			this.deps.log('The preview surface could not be imported', {slot: surface.slot, error: errorMessage(error)});
			return false;
		} finally {
			receiver.release(surface.slot);
		}
		try {
			await send(texture, surface.slot);
			return true;
		} catch (error) {
			this.deps.log('The preview surface did not reach the renderer', {slot: surface.slot, error: errorMessage(error)});
			return false;
		} finally {
			texture.release();
		}
	}

	close(): void {
		const receiver = this.receiver;
		if (receiver === null) {
			return;
		}
		this.receiver = null;
		try {
			receiver.close();
		} catch (error) {
			this.deps.log('The preview surface receiver did not close', errorMessage(error));
		}
	}
}

export class FluxerVoicePreviewSurfaces {
	private readonly deps: FluxerVoicePreviewSurfaceDependencies;

	constructor(deps: FluxerVoicePreviewSurfaceDependencies) {
		this.deps = deps;
	}

	discard(value: unknown): void {
		discardFluxerVoicePreviewHandle(this.deps, value);
	}

	open(hostPid: number | null): FluxerVoicePreviewSurfaceHost | null {
		let receiver: FluxerVoiceSurfaceReceiver | null;
		try {
			receiver = this.deps.receiver(hostPid ?? 0);
		} catch (error) {
			this.deps.log('The preview surface receiver is unavailable', errorMessage(error));
			return null;
		}
		return receiver === null ? null : new FluxerVoicePreviewSurfaceHost(this.deps, receiver);
	}
}

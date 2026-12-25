// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FluxerVoiceNativeScreenEncoder} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';
import {
	VoiceVideoCodecInternalName,
	type VoiceVideoCodecInternalName as VoiceVideoCodecInternalNameValue,
} from '../protocol/VoiceCodecContract.generated';

export const NATIVE_SCREEN_SNAPSHOT_MAX_EDGE = 640;
export const NATIVE_SCREEN_SELF_VIEW_FPS = 5;
export const NATIVE_SCREEN_SNAPSHOT_TIMEOUT_MS = 2_000;
export const NATIVE_SCREEN_START_TIMEOUT_MS = 15_000;
export const NATIVE_SCREEN_PORTAL_START_TIMEOUT_MS = 300_000;
export const NATIVE_SCREEN_SURFACE_STALE_MS = 2_500;

const NATIVE_SCREEN_SELF_VIEW_INTERVAL_MS = Math.round(1_000 / NATIVE_SCREEN_SELF_VIEW_FPS);
const NATIVE_SCREEN_PLACEHOLDER_WIDTH = 640;
const NATIVE_SCREEN_PLACEHOLDER_HEIGHT = 360;
const NATIVE_SCREEN_PORTAL_SOURCE_PATTERN = /^portal:(monitor|window|any):0$/;
const NATIVE_SCREEN_GAMESCOPE_SOURCE_ID = 'pipewire:gamescope:0';
const NATIVE_SCREEN_DESKTOP_SOURCE_PATTERN = /^(screen|window):(0x[0-9a-fA-F]+|[0-9]+):[0-9]+$/;
const NATIVE_SCREEN_SOURCE_LENGTH_MAX = 64;
const NATIVE_SCREEN_TIER_ASPECT = 16 / 9;

const NATIVE_SCREEN_CODEC_ORDER: ReadonlyArray<VoiceVideoCodecInternalNameValue> = [
	VoiceVideoCodecInternalName.AV1,
	VoiceVideoCodecInternalName.H265,
	VoiceVideoCodecInternalName.H264,
	VoiceVideoCodecInternalName.VP9,
	VoiceVideoCodecInternalName.VP8,
];

export const NativeScreenPortalSurface = Object.freeze({
	MONITOR: 'monitor',
	WINDOW: 'window',
	ANY: 'any',
} as const);

export type NativeScreenPortalSurface = (typeof NativeScreenPortalSurface)[keyof typeof NativeScreenPortalSurface];

export const NativeScreenStartErrorKind = Object.freeze({
	CANCELLED: 'cancelled',
	PERMISSION_DENIED: 'permissionDenied',
	PORTAL_UNAVAILABLE: 'portalUnavailable',
	SOURCE_UNAVAILABLE: 'sourceUnavailable',
	FAILED: 'failed',
	TIMEOUT: 'timeout',
	STOPPED: 'stopped',
	SUPERSEDED: 'superseded',
} as const);

export type NativeScreenStartErrorKind = (typeof NativeScreenStartErrorKind)[keyof typeof NativeScreenStartErrorKind];

export const NativeScreenCursor = Object.freeze({
	ALWAYS: 'always',
	NEVER: 'never',
	AUTO: 'auto',
} as const);

export type NativeScreenCursor = (typeof NativeScreenCursor)[keyof typeof NativeScreenCursor];

export const NativeScreenCaptureNotice = Object.freeze({
	FULLSCREEN_EXCLUSIVE_STALL: 'fullscreenExclusiveStall',
	WINDOW_MINIMIZED: 'windowMinimized',
} as const);

export type NativeScreenCaptureNotice = (typeof NativeScreenCaptureNotice)[keyof typeof NativeScreenCaptureNotice];

const NATIVE_SCREEN_CAPTURE_NOTICES: ReadonlySet<string> = new Set(Object.values(NativeScreenCaptureNotice));

export function isNativeScreenCaptureNotice(value: unknown): value is NativeScreenCaptureNotice {
	return typeof value === 'string' && NATIVE_SCREEN_CAPTURE_NOTICES.has(value);
}

const NATIVE_SCREEN_START_ERROR_KINDS: ReadonlySet<string> = new Set(Object.values(NativeScreenStartErrorKind));

export function isNativeScreenStartErrorKind(value: unknown): value is NativeScreenStartErrorKind {
	return typeof value === 'string' && NATIVE_SCREEN_START_ERROR_KINDS.has(value);
}

function isNativeScreenStartCancellation(kind: NativeScreenStartErrorKind): boolean {
	return (
		kind === NativeScreenStartErrorKind.CANCELLED ||
		kind === NativeScreenStartErrorKind.STOPPED ||
		kind === NativeScreenStartErrorKind.SUPERSEDED
	);
}

export class NativeScreenShareStartError extends Error {
	constructor(
		readonly kind: NativeScreenStartErrorKind,
		detail: string | null,
	) {
		super(
			detail === null
				? `Native screen capture did not start: ${kind}`
				: `Native screen capture did not start: ${kind}: ${detail}`,
		);
		this.name = isNativeScreenStartCancellation(kind) ? 'AbortError' : 'NativeScreenShareStartError';
	}
}

export const NativeScreenEncoderMode = Object.freeze({
	AUTO: 'auto',
	HARDWARE: 'hardware',
	SOFTWARE: 'software',
} as const);

export type NativeScreenEncoderMode = (typeof NativeScreenEncoderMode)[keyof typeof NativeScreenEncoderMode];

export function nativeScreenEncodersForMode(
	encoders: ReadonlyArray<FluxerVoiceNativeScreenEncoder>,
	mode: NativeScreenEncoderMode,
): ReadonlyArray<FluxerVoiceNativeScreenEncoder> {
	switch (mode) {
		case NativeScreenEncoderMode.SOFTWARE:
			return encoders.filter((encoder) => encoder.software).map((encoder) => ({...encoder, hardware: false}));
		case NativeScreenEncoderMode.HARDWARE: {
			const hardware = encoders.filter((encoder) => encoder.hardware);
			return hardware.length > 0 ? hardware : encoders;
		}
		case NativeScreenEncoderMode.AUTO:
			return encoders;
	}
}

export interface NativeScreenShareRequest {
	readonly sourceId: string;
	readonly fps: number;
	readonly maxBitrate: number;
	readonly maxWidth: number;
	readonly maxHeight: number;
	readonly codecs: ReadonlyArray<VoiceVideoCodecInternalNameValue>;
	readonly cursor?: NativeScreenCursor;
	readonly encoderMode?: NativeScreenEncoderMode;
}

export interface NativeScreenShareTarget {
	readonly fps: number;
	readonly maxBitrate: number;
	readonly maxWidth: number;
	readonly maxHeight: number;
}

export interface NativeScreenTier {
	readonly screen_max_bitrate_bps: number;
	readonly screen_max_framerate: number;
	readonly screen_max_height: number;
}

function positiveInteger(value: number): number {
	return Number.isFinite(value) && value >= 1 ? Math.floor(value) : 1;
}

function floorEven(value: number): number {
	return Math.max(2, Math.floor(value / 2) * 2);
}

export function nativeScreenTierPixels(maxHeight: number): number {
	const height = positiveInteger(maxHeight);
	return Math.round(height * NATIVE_SCREEN_TIER_ASPECT) * height;
}

function sameNativeScreenTarget(a: NativeScreenShareRequest, b: NativeScreenShareRequest): boolean {
	return a.fps === b.fps && a.maxBitrate === b.maxBitrate && a.maxWidth === b.maxWidth && a.maxHeight === b.maxHeight;
}

export function nativeScreenShareRequest(
	request: NativeScreenShareRequest,
	tier: NativeScreenTier,
): NativeScreenShareRequest {
	const width = floorEven(positiveInteger(request.maxWidth));
	const height = floorEven(positiveInteger(request.maxHeight));
	const budget = nativeScreenTierPixels(tier.screen_max_height);
	const scale = width * height > budget ? Math.sqrt(budget / (width * height)) : 1;
	return {
		sourceId: request.sourceId,
		fps: Math.min(positiveInteger(request.fps), positiveInteger(tier.screen_max_framerate)),
		maxBitrate: Math.min(positiveInteger(request.maxBitrate), positiveInteger(tier.screen_max_bitrate_bps)),
		maxWidth: scale < 1 ? floorEven(width * scale) : width,
		maxHeight: scale < 1 ? floorEven(height * scale) : height,
		codecs: request.codecs,
		...(request.cursor === undefined ? {} : {cursor: request.cursor}),
		...(request.encoderMode === undefined ? {} : {encoderMode: request.encoderMode}),
	};
}

export interface NativeScreenSnapshot {
	readonly width: number;
	readonly height: number;
	readonly rgba: Uint8Array<ArrayBuffer>;
}

export interface NativeScreenCaptureSource {
	snapshotScreenFrame(maxEdge: number): Promise<NativeScreenSnapshot | null>;
	retargetNativeScreen(share: NativeScreenShare): void;
	setScreenPreviewSurfaces?(share: NativeScreenShare, enabled: boolean): void;
}

export interface NativeScreenSelfViewTrack {
	readonly attachedElements: ReadonlyArray<HTMLMediaElement>;
	onElementsChanged(listener: () => void): () => void;
}

export interface NativeScreenElementVisibility {
	observe(element: HTMLMediaElement, onChange: (visible: boolean) => void): () => void;
}

export interface NativeScreenWindowShown {
	hosts(element: HTMLMediaElement): boolean;
	shown(): boolean;
	subscribe(listener: () => void): () => void;
}

export interface NativeScreenSurface {
	readonly track: MediaStreamTrack;
	paint(snapshot: NativeScreenSnapshot): void;
	present(frame: VideoFrame): Promise<void>;
	dispose(): void;
}

export interface NativeScreenTimers {
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
	now(): number;
}

export interface NativeScreenShareEnvironment {
	readonly createSurface: () => NativeScreenSurface;
	readonly createAudioTrack: () => MediaStreamTrack;
	readonly timers: NativeScreenTimers;
	readonly visibility: NativeScreenElementVisibility;
}

export interface NativeScreenAudioFailure {
	readonly reason: string;
	readonly detail: string | null;
}

export const NATIVE_SCREEN_AUDIO_PUBLICATION_ENDED = 'publication-ended';

export interface NativeScreenAudioCapture {
	stop(): void;
	onFailed?(listener: (failure: NativeScreenAudioFailure) => void): () => void;
	publicationEnded?(): void;
	hold?(): void;
	rebind?(): void;
}

export function nativeScreenPortalSourceId(surface: NativeScreenPortalSurface): string {
	return `portal:${surface}:0`;
}

export function isNativeScreenSourceId(sourceId: string): boolean {
	return (
		sourceId.length <= NATIVE_SCREEN_SOURCE_LENGTH_MAX &&
		(NATIVE_SCREEN_PORTAL_SOURCE_PATTERN.test(sourceId) ||
			NATIVE_SCREEN_DESKTOP_SOURCE_PATTERN.test(sourceId) ||
			sourceId === NATIVE_SCREEN_GAMESCOPE_SOURCE_ID)
	);
}

export function orderNativeScreenCodecs(
	preferred: VoiceVideoCodecInternalNameValue | null,
): ReadonlyArray<VoiceVideoCodecInternalNameValue> {
	if (preferred === null) {
		return NATIVE_SCREEN_CODEC_ORDER;
	}
	return [preferred, ...NATIVE_SCREEN_CODEC_ORDER.filter((codec) => codec !== preferred)];
}

class CanvasNativeScreenSurface implements NativeScreenSurface {
	readonly track: MediaStreamTrack;
	private readonly canvas: HTMLCanvasElement;
	private readonly context: CanvasRenderingContext2D;

	constructor() {
		this.canvas = document.createElement('canvas');
		this.canvas.width = NATIVE_SCREEN_PLACEHOLDER_WIDTH;
		this.canvas.height = NATIVE_SCREEN_PLACEHOLDER_HEIGHT;
		const context = this.canvas.getContext('2d', {alpha: false});
		if (context === null) {
			throw new Error('The native screen share self-view has no 2D canvas');
		}
		this.context = context;
		this.context.fillStyle = '#000';
		this.context.fillRect(0, 0, this.canvas.width, this.canvas.height);
		const [track] = this.canvas.captureStream(0).getVideoTracks();
		if (track === undefined) {
			throw new Error('The native screen share self-view canvas produced no track');
		}
		track.contentHint = 'detail';
		this.track = track;
		this.requestFrame();
	}

	paint(snapshot: NativeScreenSnapshot): void {
		if (this.canvas.width !== snapshot.width || this.canvas.height !== snapshot.height) {
			this.canvas.width = snapshot.width;
			this.canvas.height = snapshot.height;
		}
		const pixels = new Uint8ClampedArray(snapshot.rgba.buffer, snapshot.rgba.byteOffset, snapshot.rgba.byteLength);
		this.context.putImageData(new ImageData(pixels, snapshot.width, snapshot.height), 0, 0);
		this.requestFrame();
	}

	present(frame: VideoFrame): Promise<void> {
		if (this.canvas.width !== frame.displayWidth || this.canvas.height !== frame.displayHeight) {
			this.canvas.width = frame.displayWidth;
			this.canvas.height = frame.displayHeight;
		}
		this.context.drawImage(frame, 0, 0);
		frame.close();
		this.requestFrame();
		return Promise.resolve();
	}

	dispose(): void {
		this.track.stop();
		this.canvas.width = 0;
		this.canvas.height = 0;
	}

	private requestFrame(): void {
		(this.track as MediaStreamTrack & {requestFrame?: () => void}).requestFrame?.();
	}
}

interface VideoTrackGenerator extends MediaStreamTrack {
	readonly writable: WritableStream<VideoFrame>;
}

type VideoTrackGeneratorConstructor = new (init: {readonly kind: 'video'}) => VideoTrackGenerator;

export class GeneratorNativeScreenSurface implements NativeScreenSurface {
	readonly track: MediaStreamTrack;
	private writer: WritableStreamDefaultWriter<VideoFrame> | null;
	private inFlight: VideoFrame | null = null;
	private timestampUs = 0;

	constructor(Generator: VideoTrackGeneratorConstructor) {
		const generator = new Generator({kind: 'video'});
		generator.contentHint = 'detail';
		this.track = generator;
		this.writer = generator.writable.getWriter();
		void this.write(
			new VideoFrame(new Uint8Array(NATIVE_SCREEN_PLACEHOLDER_WIDTH * NATIVE_SCREEN_PLACEHOLDER_HEIGHT * 4), {
				format: 'RGBX',
				codedWidth: NATIVE_SCREEN_PLACEHOLDER_WIDTH,
				codedHeight: NATIVE_SCREEN_PLACEHOLDER_HEIGHT,
				timestamp: 0,
			}),
		);
	}

	paint(snapshot: NativeScreenSnapshot): void {
		if (this.writer === null || this.inFlight !== null) {
			return;
		}
		void this.write(
			new VideoFrame(snapshot.rgba, {
				format: 'RGBX',
				codedWidth: snapshot.width,
				codedHeight: snapshot.height,
				timestamp: this.timestampUs + 1,
			}),
		);
	}

	present(frame: VideoFrame): Promise<void> {
		return this.write(frame);
	}

	dispose(): void {
		const writer = this.writer;
		this.writer = null;
		writer?.abort().catch(() => {});
		this.inFlight?.close();
		this.inFlight = null;
		this.track.stop();
	}

	private write(frame: VideoFrame): Promise<void> {
		const writer = this.writer;
		if (writer === null || this.inFlight !== null) {
			frame.close();
			return Promise.resolve();
		}
		this.inFlight = frame;
		this.timestampUs = Math.max(this.timestampUs + 1, frame.timestamp);
		return writer.write(frame).then(
			() => this.settle(frame),
			() => {
				this.settle(frame);
				if (this.writer === writer) {
					this.writer = null;
					writer.abort().catch(() => {});
				}
			},
		);
	}

	private settle(frame: VideoFrame): void {
		frame.close();
		if (this.inFlight === frame) {
			this.inFlight = null;
		}
	}
}

function createNativeScreenSurface(): NativeScreenSurface {
	const Generator = (globalThis as {MediaStreamTrackGenerator?: VideoTrackGeneratorConstructor})
		.MediaStreamTrackGenerator;
	return Generator === undefined ? new CanvasNativeScreenSurface() : new GeneratorNativeScreenSurface(Generator);
}

type AudioTrackGenerator = new (init: {readonly kind: 'audio'}) => MediaStreamTrack;

function createGeneratedAudioTrack(): MediaStreamTrack {
	const Generator = (globalThis as {MediaStreamTrackGenerator?: AudioTrackGenerator}).MediaStreamTrackGenerator;
	if (Generator === undefined) {
		throw new Error('The native screen share audio publication needs MediaStreamTrackGenerator');
	}
	return new Generator({kind: 'audio'});
}

function observeElementVisibility(element: HTMLMediaElement, onChange: (visible: boolean) => void): () => void {
	const document = element.ownerDocument;
	const Observer = document.defaultView?.IntersectionObserver ?? globalThis.IntersectionObserver;
	let intersecting = Observer === undefined;
	const report = (): void => onChange(intersecting && document.visibilityState === 'visible');
	const observer =
		Observer === undefined
			? null
			: new Observer((entries) => {
					const entry = entries.at(-1);
					if (entry !== undefined) {
						intersecting = entry.isIntersecting;
						report();
					}
				});
	observer?.observe(element);
	document.addEventListener('visibilitychange', report);
	report();
	return () => {
		observer?.disconnect();
		document.removeEventListener('visibilitychange', report);
	};
}

export const BROWSER_NATIVE_SCREEN_ENVIRONMENT: NativeScreenShareEnvironment = Object.freeze({
	createSurface: createNativeScreenSurface,
	createAudioTrack: createGeneratedAudioTrack,
	timers: {
		setTimeout: (callback: () => void, delayMs: number) => globalThis.setTimeout(callback, delayMs),
		clearTimeout: (handle: unknown) => globalThis.clearTimeout(handle as ReturnType<typeof setTimeout>),
		now: () => globalThis.performance.now(),
	},
	visibility: {observe: observeElementVisibility},
});

export function windowShownNativeScreenEnvironment(
	shell: NativeScreenWindowShown,
	base: NativeScreenShareEnvironment = BROWSER_NATIVE_SCREEN_ENVIRONMENT,
): NativeScreenShareEnvironment {
	const observe = (element: HTMLMediaElement, onChange: (visible: boolean) => void): (() => void) => {
		const hosted = shell.hosts(element);
		let elementVisible = false;
		let reported: boolean | null = null;
		const report = (): void => {
			const visible = elementVisible && (!hosted || shell.shown());
			if (visible === reported) return;
			reported = visible;
			onChange(visible);
		};
		const stopElement = base.visibility.observe(element, (visible) => {
			elementVisible = visible;
			report();
		});
		const stopWindow = hosted ? shell.subscribe(report) : () => {};
		return () => {
			stopWindow();
			stopElement();
		};
	};
	return Object.freeze({...base, visibility: Object.freeze({observe})});
}

export interface NativeScreenHandOver {
	readonly videoTrack: MediaStreamTrack;
	readonly audioTrack: MediaStreamTrack | null;
}

export class NativeScreenShare {
	private requested: NativeScreenShareRequest;
	private requestValue: NativeScreenShareRequest;
	private surface: NativeScreenSurface;
	private readonly retired = new Map<MediaStreamTrack, () => void>();
	private source: NativeScreenCaptureSource | null = null;
	private timer: unknown = null;
	private attachment = 0;
	private refreshing = false;
	private lastSnapshotAt: number | null = null;
	private selfViewTrack: NativeScreenSelfViewTrack | null = null;
	private stopSelfView: () => void = () => {};
	private selfViewVisible = false;
	private surfacesRequested = false;
	private lastSurfaceAt: number | null = null;
	private surfaceFrames = 0;
	private disposed = false;
	private readonly startResult: Promise<void>;
	private resolveStart: () => void = () => {};
	private rejectStart: (error: NativeScreenShareStartError) => void = () => {};
	private startTimer: unknown = null;
	private startSettled = false;
	private startErrorValue: NativeScreenShareStartError | null = null;
	private audioTrackValue: MediaStreamTrack | null = null;
	private audioCaptureValue: NativeScreenAudioCapture | null = null;
	private stopAudioFailure: () => void = () => {};
	private hostEnded = false;
	private handedOver = false;
	private captureNoticeValue: NativeScreenCaptureNotice | null = null;
	private readonly captureNoticeListeners = new Set<(notice: NativeScreenCaptureNotice | null) => void>();

	constructor(
		request: NativeScreenShareRequest,
		private readonly environment: NativeScreenShareEnvironment,
		private tier: NativeScreenTier | null = null,
	) {
		if (!isNativeScreenSourceId(request.sourceId)) {
			throw new Error(`Not a native screen source: ${request.sourceId.slice(0, NATIVE_SCREEN_SOURCE_LENGTH_MAX)}`);
		}
		this.requested = request;
		this.requestValue = tier === null ? request : nativeScreenShareRequest(request, tier);
		this.startResult = new Promise<void>((resolve, reject) => {
			this.resolveStart = resolve;
			this.rejectStart = reject;
		});
		this.startResult.catch(() => {});
		this.surface = this.adoptSurface(environment.createSurface());
		liveNativeScreenShares.add(this);
		this.startTimer = environment.timers.setTimeout(() => {
			this.startTimer = null;
			this.settleStart(NativeScreenStartErrorKind.TIMEOUT, null);
		}, this.startTimeoutMs);
	}

	get track(): MediaStreamTrack {
		return this.surface.track;
	}

	get request(): NativeScreenShareRequest {
		return this.requestValue;
	}

	get capturing(): boolean {
		return this.source !== null;
	}

	snapshotPreview(): Promise<NativeScreenSnapshot | null> {
		const source = this.source;
		if (this.disposed || source === null) {
			return Promise.resolve(null);
		}
		return source.snapshotScreenFrame(NATIVE_SCREEN_SNAPSHOT_MAX_EDGE).catch(() => null);
	}

	retarget(target: NativeScreenShareTarget, tier?: NativeScreenTier): boolean {
		if (this.disposed) {
			return false;
		}
		this.requested = {...this.requested, ...target};
		if (tier !== undefined) {
			this.tier = tier;
		}
		const next = this.tier === null ? this.requested : nativeScreenShareRequest(this.requested, this.tier);
		if (sameNativeScreenTarget(next, this.requestValue)) {
			return false;
		}
		this.requestValue = next;
		this.source?.retargetNativeScreen(this);
		return true;
	}

	observeSelfView(view: NativeScreenSelfViewTrack): void {
		if (this.disposed || view === this.selfViewTrack) {
			return;
		}
		this.stopSelfView();
		this.selfViewTrack = view;
		const watched = new Map<HTMLMediaElement, {visible: boolean; stop: () => void}>();
		const update = (): void => {
			let visible = false;
			for (const entry of watched.values()) {
				visible ||= entry.visible;
			}
			this.selfViewVisible = visible;
			this.reschedule();
		};
		const sync = (): void => {
			const attached = new Set(view.attachedElements);
			for (const [element, entry] of watched) {
				if (!attached.has(element)) {
					watched.delete(element);
					entry.stop();
				}
			}
			for (const element of attached) {
				if (!watched.has(element)) {
					const entry = {visible: false, stop: () => {}};
					watched.set(element, entry);
					entry.stop = this.environment.visibility.observe(element, (visible) => {
						entry.visible = visible;
						if (watched.get(element) === entry) {
							update();
						}
					});
				}
			}
			update();
		};
		const stopElements = view.onElementsChanged(sync);
		this.stopSelfView = () => {
			stopElements();
			for (const entry of watched.values()) {
				entry.stop();
			}
			watched.clear();
			this.selfViewTrack = null;
			this.selfViewVisible = false;
			this.stopSelfView = () => {};
		};
		sync();
	}

	get audioTrack(): MediaStreamTrack | null {
		return this.audioTrackValue;
	}

	get audioCapture(): NativeScreenAudioCapture | null {
		return this.audioCaptureValue;
	}

	attachAudio(capture: NativeScreenAudioCapture): MediaStreamTrack | null {
		if (this.disposed || this.audioCaptureValue !== null) {
			capture.stop();
			return null;
		}
		let track: MediaStreamTrack;
		try {
			track = this.environment.createAudioTrack();
		} catch (error) {
			capture.stop();
			throw error;
		}
		this.audioCaptureValue = capture;
		this.adoptAudioTrack(track);
		this.stopAudioFailure =
			capture.onFailed?.(() => {
				if (this.audioCaptureValue === capture) this.audioTrackValue?.stop();
			}) ?? (() => {});
		return track;
	}

	handOver(): NativeScreenHandOver | null {
		if (this.disposed) {
			return null;
		}
		const surface = this.environment.createSurface();
		let audioTrack: MediaStreamTrack | null = null;
		if (this.audioCaptureValue !== null && this.audioTrackValue !== null) {
			try {
				audioTrack = this.environment.createAudioTrack();
			} catch (error) {
				surface.dispose();
				throw error;
			}
		}
		this.stopSelfView();
		const retiredSurface = this.surface;
		this.retire(retiredSurface.track, () => retiredSurface.dispose());
		this.surface = this.adoptSurface(surface);
		this.lastSnapshotAt = null;
		this.lastSurfaceAt = null;
		const retiredAudio = this.audioTrackValue;
		if (audioTrack !== null && retiredAudio !== null) {
			this.retire(retiredAudio, () => {});
			this.adoptAudioTrack(audioTrack);
			this.audioCaptureValue?.hold?.();
		}
		this.handedOver = true;
		this.reschedule();
		return {videoTrack: this.track, audioTrack};
	}

	private adoptSurface(surface: NativeScreenSurface): NativeScreenSurface {
		const track = surface.track;
		const stopTrack = track.stop.bind(track);
		track.stop = () => {
			stopTrack();
			if (this.surface === surface) {
				this.dispose();
			} else {
				this.releaseRetired(track);
			}
		};
		nativeScreenShares.set(track, this);
		return surface;
	}

	private adoptAudioTrack(track: MediaStreamTrack): void {
		this.audioTrackValue = track;
		nativeScreenAudioTracks.set(track, this);
		const stopTrack = track.stop.bind(track);
		track.stop = () => {
			stopTrack();
			if (this.audioTrackValue === track) {
				this.stopAudio();
			} else {
				this.releaseRetired(track);
			}
		};
	}

	private retire(track: MediaStreamTrack, release: () => void): void {
		nativeScreenShares.delete(track);
		nativeScreenAudioTracks.delete(track);
		this.retired.set(track, release);
	}

	private releaseRetired(track: MediaStreamTrack): void {
		const release = this.retired.get(track);
		if (release === undefined) {
			return;
		}
		this.retired.delete(track);
		release();
	}

	audioEndedByHost(): boolean {
		const capture = this.audioCaptureValue;
		if (this.disposed || capture === null) {
			return false;
		}
		capture.publicationEnded?.();
		this.audioTrackValue?.stop();
		return true;
	}

	endedByHost(): boolean {
		if (this.disposed || this.hostEnded || !this.started) {
			return false;
		}
		this.hostEnded = true;
		this.track.stop();
		this.track.dispatchEvent(new Event('ended'));
		return true;
	}

	get captureNotice(): NativeScreenCaptureNotice | null {
		return this.captureNoticeValue;
	}

	onCaptureNotice(listener: (notice: NativeScreenCaptureNotice | null) => void): () => void {
		if (this.disposed) {
			return () => {};
		}
		this.captureNoticeListeners.add(listener);
		return () => {
			this.captureNoticeListeners.delete(listener);
		};
	}

	setCaptureNotice(notice: NativeScreenCaptureNotice | null): void {
		if (this.disposed || notice === this.captureNoticeValue) {
			return;
		}
		this.captureNoticeValue = notice;
		for (const listener of [...this.captureNoticeListeners]) {
			listener(notice);
		}
	}

	get startError(): NativeScreenShareStartError | null {
		return this.startErrorValue;
	}

	get started(): boolean {
		return this.startSettled && this.startErrorValue === null;
	}

	whenStarted(): Promise<void> {
		return this.startResult;
	}

	get startTimeoutMs(): number {
		return this.requestValue.sourceId.startsWith('portal:')
			? NATIVE_SCREEN_PORTAL_START_TIMEOUT_MS
			: NATIVE_SCREEN_START_TIMEOUT_MS;
	}

	settleStart(kind: NativeScreenStartErrorKind | null, detail: string | null): void {
		if (this.startSettled) {
			return;
		}
		this.startSettled = true;
		if (this.startTimer !== null) {
			this.environment.timers.clearTimeout(this.startTimer);
			this.startTimer = null;
		}
		if (kind === null) {
			this.resolveStart();
			return;
		}
		const error = new NativeScreenShareStartError(kind, detail);
		this.startErrorValue = error;
		this.rejectStart(error);
	}

	attach(source: NativeScreenCaptureSource): () => void {
		if (this.disposed) {
			return () => {};
		}
		this.detachSource();
		this.lastSurfaceAt = null;
		this.attachment += 1;
		const attachment = this.attachment;
		this.source = source;
		if (this.handedOver) {
			this.handedOver = false;
			this.audioCaptureValue?.rebind?.();
		}
		this.reschedule();
		return () => {
			if (this.attachment === attachment) {
				this.detachSource();
			}
		};
	}

	dispose(): void {
		if (this.disposed) {
			return;
		}
		this.setCaptureNotice(null);
		this.disposed = true;
		this.captureNoticeListeners.clear();
		this.settleStart(NativeScreenStartErrorKind.STOPPED, null);
		this.stopSelfView();
		this.detachSource();
		nativeScreenShares.delete(this.track);
		liveNativeScreenShares.delete(this);
		this.surface.dispose();
		this.audioTrackValue?.stop();
		for (const track of [...this.retired.keys()]) {
			track.stop();
		}
	}

	private stopAudio(): void {
		const capture = this.audioCaptureValue;
		this.audioCaptureValue = null;
		this.stopAudioFailure();
		this.stopAudioFailure = () => {};
		capture?.stop();
	}

	get previewSurfaceFrames(): number {
		return this.surfaceFrames;
	}

	presentSurfaceFrame(frame: VideoFrame): Promise<void> {
		if (this.disposed || this.source === null) {
			frame.close();
			return Promise.resolve();
		}
		const first = this.lastSurfaceAt === null;
		this.lastSurfaceAt = this.environment.timers.now();
		this.surfaceFrames += 1;
		if (first) {
			this.reschedule();
		}
		return this.surface.present(frame);
	}

	private requestSurfaces(): void {
		const enabled = this.source !== null && this.selfViewVisible;
		if (enabled === this.surfacesRequested) {
			return;
		}
		this.surfacesRequested = enabled;
		this.source?.setScreenPreviewSurfaces?.(this, enabled);
	}

	private surfacesLive(now: number): boolean {
		return this.lastSurfaceAt !== null && now - this.lastSurfaceAt < NATIVE_SCREEN_SURFACE_STALE_MS;
	}

	private detachSource(): void {
		if (this.surfacesRequested) {
			this.surfacesRequested = false;
			this.source?.setScreenPreviewSurfaces?.(this, false);
		}
		this.attachment += 1;
		this.source = null;
		this.refreshing = false;
		this.clearTimer();
	}

	private clearTimer(): void {
		if (this.timer !== null) {
			this.environment.timers.clearTimeout(this.timer);
			this.timer = null;
		}
	}

	private reschedule(): void {
		this.clearTimer();
		this.requestSurfaces();
		if (this.source === null || this.refreshing) {
			return;
		}
		const now = this.environment.timers.now();
		if (this.selfViewVisible && this.surfacesLive(now)) {
			const attachment = this.attachment;
			const lastSurfaceAt = this.lastSurfaceAt ?? now;
			this.timer = this.environment.timers.setTimeout(
				() => {
					this.timer = null;
					if (attachment === this.attachment) {
						this.reschedule();
					}
				},
				Math.max(0, lastSurfaceAt + NATIVE_SCREEN_SURFACE_STALE_MS - now),
			);
			return;
		}
		if (!this.selfViewVisible) {
			return;
		}
		const last = this.lastSnapshotAt;
		const delayMs = last === null ? 0 : Math.max(0, last + NATIVE_SCREEN_SELF_VIEW_INTERVAL_MS - now);
		const attachment = this.attachment;
		this.timer = this.environment.timers.setTimeout(() => {
			this.timer = null;
			void this.refresh(attachment);
		}, delayMs);
	}

	private async refresh(attachment: number): Promise<void> {
		const source = this.source;
		if (source === null || attachment !== this.attachment) {
			return;
		}
		this.refreshing = true;
		this.lastSnapshotAt = this.environment.timers.now();
		const snapshot = await source.snapshotScreenFrame(NATIVE_SCREEN_SNAPSHOT_MAX_EDGE).catch(() => null);
		if (attachment !== this.attachment) {
			return;
		}
		this.refreshing = false;
		if (snapshot !== null && !this.surfacesLive(this.environment.timers.now())) {
			this.surface.paint(snapshot);
		}
		this.reschedule();
	}
}

const nativeScreenShares = new WeakMap<MediaStreamTrack, NativeScreenShare>();
const nativeScreenAudioTracks = new WeakMap<MediaStreamTrack, NativeScreenShare>();
const liveNativeScreenShares = new Set<NativeScreenShare>();

export function nativeScreenShareOf(track: MediaStreamTrack): NativeScreenShare | null {
	return nativeScreenShares.get(track) ?? null;
}

export function nativeScreenShareOfAudio(track: MediaStreamTrack): NativeScreenShare | null {
	return nativeScreenAudioTracks.get(track) ?? null;
}

export function isNativeScreenAudioTrack(track: MediaStreamTrack): boolean {
	return nativeScreenAudioTracks.has(track);
}

export function screenShareCaptureSize(track: MediaStreamTrack | null): {width: number; height: number} | null {
	if (track === null || nativeScreenShares.has(track)) {
		return null;
	}
	const {width, height} = track.getSettings();
	return width && height ? {width, height} : null;
}

export interface NativeScreenShareFactory {
	create(request: NativeScreenShareRequest, tier: NativeScreenTier | null): NativeScreenShare;
	portalSourceId(surface: NativeScreenPortalSurface): string;
	orderCodecs(preferred: VoiceVideoCodecInternalNameValue | null): ReadonlyArray<VoiceVideoCodecInternalNameValue>;
	encodes(codec: VoiceVideoCodecInternalNameValue | null): boolean;
}

export function createNativeScreenShare(
	request: NativeScreenShareRequest,
	environment: NativeScreenShareEnvironment = BROWSER_NATIVE_SCREEN_ENVIRONMENT,
	tier: NativeScreenTier | null = null,
): NativeScreenShare {
	return new NativeScreenShare(request, environment, tier);
}

export function nativeScreenShareFactory(
	encoders: ReadonlyArray<FluxerVoiceNativeScreenEncoder>,
	environment: NativeScreenShareEnvironment = BROWSER_NATIVE_SCREEN_ENVIRONMENT,
	encoderMode: NativeScreenEncoderMode = NativeScreenEncoderMode.AUTO,
): NativeScreenShareFactory {
	const offered = nativeScreenEncodersForMode(encoders, encoderMode);
	const encodable: ReadonlySet<VoiceVideoCodecInternalNameValue> = new Set(offered.map(({codec}) => codec));
	const hardware: ReadonlySet<VoiceVideoCodecInternalNameValue> = new Set(
		offered.filter((encoder) => encoder.hardware).map(({codec}) => codec),
	);
	const ordered = orderNativeScreenCodecs(null)
		.filter((codec) => encodable.has(codec))
		.sort((a, b) => Number(hardware.has(b)) - Number(hardware.has(a)));
	return Object.freeze({
		create: (request: NativeScreenShareRequest, tier: NativeScreenTier | null) =>
			createNativeScreenShare({...request, encoderMode}, environment, tier),
		portalSourceId: nativeScreenPortalSourceId,
		orderCodecs: (preferred: VoiceVideoCodecInternalNameValue | null) =>
			preferred !== null && encodable.has(preferred)
				? [preferred, ...ordered.filter((codec) => codec !== preferred)]
				: ordered,
		encodes: (codec: VoiceVideoCodecInternalNameValue | null) =>
			codec === null ? encodable.size > 0 : encodable.has(codec),
	});
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';

export const VOICE_INPUT_SAMPLE_RATE_HZ = 48_000;
export const VOICE_AUDIO_CONTEXT_IDLE_SUSPEND_MS = 500;
export const VOICE_AUDIO_CONTEXT_IDLE_CLOSE_MS = 60_000;
export const VOICE_AUDIO_CONTEXT_START_WAIT_MS = 250;
const RATE_KEYED_CANDIDATE_RATES_HZ: ReadonlyArray<number> = Object.freeze([48_000, 44_100, 32_000, 24_000, 16_000]);
const RESUME_GESTURE_EVENTS = ['pointerdown', 'keydown'] as const;
const INAUDIBLE_OUTPUT_OFFSET = 1e-6;

export interface VoiceAudioContextLease {
	readonly context: AudioContext;
	release(): void;
}

export interface VoiceInputSourceLease {
	readonly lease: VoiceAudioContextLease;
	readonly source: MediaStreamAudioSourceNode;
}

export interface VoiceInputContexts {
	acquire(): VoiceAudioContextLease | null;
	acquireSource(track: MediaStreamTrack): VoiceInputSourceLease | null;
}

export type VoiceAudioContextFactory = (options: AudioContextOptions) => AudioContext | null;

type BrowserAudioContextConstructor = new (options?: AudioContextOptions) => AudioContext;

function browserAudioContextConstructor(): BrowserAudioContextConstructor | null {
	if (typeof window === 'undefined') return null;
	const scope = window as typeof window & {webkitAudioContext?: BrowserAudioContextConstructor};
	return scope.AudioContext ?? scope.webkitAudioContext ?? null;
}

export function createBrowserAudioContext(options: AudioContextOptions): AudioContext | null {
	const AudioContextConstructor = browserAudioContextConstructor();
	return AudioContextConstructor === null ? null : new AudioContextConstructor(options);
}

interface ContextEntry {
	readonly context: AudioContext;
	readonly resumeOnGesture: () => void;
	holders: number;
	sourceHolders: number;
	suspendTimer: ReturnType<typeof setTimeout> | null;
	closeTimer: ReturnType<typeof setTimeout> | null;
	suspending: boolean;
}

function needsResume(entry: ContextEntry): boolean {
	return entry.holders > 0 && entry.context.state !== 'running' && entry.context.state !== 'closed';
}

function clearEntryTimers(entry: ContextEntry): void {
	if (entry.suspendTimer !== null) clearTimeout(entry.suspendTimer);
	if (entry.closeTimer !== null) clearTimeout(entry.closeTimer);
	entry.suspendTimer = null;
	entry.closeTimer = null;
}

class LeasedContexts {
	constructor(
		private readonly logger: VoiceClientLogger,
		private readonly onIdleClosed: (entry: ContextEntry) => void,
	) {}

	entry(context: AudioContext): ContextEntry {
		const entry: ContextEntry = {
			context,
			holders: 0,
			sourceHolders: 0,
			suspendTimer: null,
			closeTimer: null,
			suspending: false,
			resumeOnGesture: () => this.resume(entry),
		};
		context.addEventListener('statechange', () => {
			if (context.state === 'closed') {
				clearEntryTimers(entry);
				this.onIdleClosed(entry);
			}
			this.syncResume(entry);
		});
		return entry;
	}

	lease(entry: ContextEntry, holdsSource: boolean, onRelease: () => void): VoiceAudioContextLease {
		clearEntryTimers(entry);
		entry.holders += 1;
		if (holdsSource) entry.sourceHolders += 1;
		if (entry.holders === 1) this.syncResume(entry);
		let released = false;
		return Object.freeze({
			context: entry.context,
			release: () => {
				if (released) return;
				released = true;
				entry.holders -= 1;
				if (holdsSource) entry.sourceHolders -= 1;
				if (entry.holders > 0) return;
				this.syncResume(entry);
				onRelease();
			},
		});
	}

	idle(entry: ContextEntry): void {
		if (entry.holders > 0 || entry.context.state === 'closed') return;
		clearEntryTimers(entry);
		entry.suspendTimer = setTimeout(() => this.suspendIdle(entry), VOICE_AUDIO_CONTEXT_IDLE_SUSPEND_MS);
	}

	idleIfUnheld(entry: ContextEntry): void {
		if (entry.suspendTimer !== null || entry.closeTimer !== null || entry.suspending) return;
		this.idle(entry);
	}

	close(entry: ContextEntry): void {
		clearEntryTimers(entry);
		this.onIdleClosed(entry);
		if (entry.context.state === 'closed') return;
		entry.context.close().catch((error: unknown) => {
			this.logger.debug('voice.audio_context.close_failed', {error});
		});
	}

	private suspendIdle(entry: ContextEntry): void {
		entry.suspendTimer = null;
		if (entry.holders > 0 || entry.context.state === 'closed') return;
		entry.suspending = true;
		entry.context
			.suspend()
			.catch((error: unknown) => {
				this.logger.debug('voice.audio_context.suspend_failed', {error});
			})
			.finally(() => {
				entry.suspending = false;
				if (entry.holders > 0 || entry.context.state === 'closed') return;
				if (entry.closeTimer !== null) clearTimeout(entry.closeTimer);
				entry.closeTimer = setTimeout(() => {
					entry.closeTimer = null;
					if (entry.holders === 0) this.close(entry);
				}, VOICE_AUDIO_CONTEXT_IDLE_CLOSE_MS);
			});
	}

	private resume(entry: ContextEntry): void {
		if (!needsResume(entry) && !(entry.holders > 0 && entry.suspending)) return;
		entry.context.resume().catch((error: unknown) => {
			this.logger.debug('voice.audio_context.resume_failed', {error});
		});
	}

	private syncResume(entry: ContextEntry): void {
		const armGesture = needsResume(entry);
		if (typeof window !== 'undefined' && typeof window.addEventListener === 'function') {
			for (const type of RESUME_GESTURE_EVENTS) {
				if (armGesture) window.addEventListener(type, entry.resumeOnGesture, {capture: true});
				else window.removeEventListener(type, entry.resumeOnGesture, {capture: true});
			}
		}
		this.resume(entry);
	}
}

function readTrackSampleRate(track: MediaStreamTrack): number | null {
	const sampleRate = track.getSettings().sampleRate;
	return typeof sampleRate === 'number' && Number.isFinite(sampleRate) && sampleRate > 0 ? sampleRate : null;
}

function isUnsupportedRateError(error: unknown): boolean {
	return error instanceof DOMException && error.name === 'NotSupportedError';
}

function keepOutputOnAudioDevice(context: AudioContext): void {
	if (typeof ConstantSourceNode !== 'function') return;
	const source = new ConstantSourceNode(context, {offset: INAUDIBLE_OUTPUT_OFFSET});
	source.connect(context.destination);
	source.start();
}

export interface VoiceInputAudioContextPoolOptions {
	readonly logger: VoiceClientLogger;
	readonly create?: VoiceAudioContextFactory;
	readonly onSharedRate?: (sampleRate: number) => void;
}

export class VoiceInputAudioContextPool implements VoiceInputContexts {
	private rateKeyed = false;
	private readonly shared = new Set<ContextEntry>();
	private readonly contexts: LeasedContexts;
	private readonly create: VoiceAudioContextFactory;

	constructor(private readonly options: VoiceInputAudioContextPoolOptions) {
		this.create = options.create ?? createBrowserAudioContext;
		this.contexts = new LeasedContexts(options.logger, (entry) => this.shared.delete(entry));
	}

	acquire(): VoiceAudioContextLease | null {
		const entry = this.resolveShared();
		return entry === null ? null : this.lease(entry, false);
	}

	acquireIdle(): VoiceAudioContextLease | null {
		return this.sourceLive() ? null : this.acquire();
	}

	acquireSource(track: MediaStreamTrack): VoiceInputSourceLease | null {
		return this.acquireSourceIn(track, true);
	}

	acquireIdleSource(track: MediaStreamTrack): VoiceInputSourceLease | null {
		return this.acquireSourceIn(track, !this.sourceLive());
	}

	sourceLive(): boolean {
		for (const entry of this.shared) {
			if (entry.sourceHolders > 0) return true;
		}
		return false;
	}

	discard(context: AudioContext): void {
		for (const entry of this.shared) {
			if (entry.context !== context) continue;
			this.shared.delete(entry);
			if (entry.holders === 0) this.contexts.close(entry);
			return;
		}
	}

	private createEntry(options: AudioContextOptions, shared: boolean): ContextEntry | null {
		let context: AudioContext | null;
		try {
			context = this.create({latencyHint: 'interactive', ...options});
		} catch (error) {
			this.options.logger.warn('voice.input_audio_context.create_failed', {error});
			return null;
		}
		if (context === null) return null;
		keepOutputOnAudioDevice(context);
		const entry = this.contexts.entry(context);
		if (shared) this.shared.add(entry);
		return entry;
	}

	private resolveShared(): ContextEntry | null {
		for (const entry of this.shared) return entry;
		return this.createEntry(this.rateKeyed ? {} : {sampleRate: VOICE_INPUT_SAMPLE_RATE_HZ}, true);
	}

	private lease(entry: ContextEntry, holdsSource: boolean): VoiceAudioContextLease {
		if (this.shared.has(entry)) this.options.onSharedRate?.(entry.context.sampleRate);
		return this.contexts.lease(entry, holdsSource, () => {
			if (this.shared.has(entry)) this.contexts.idle(entry);
			else this.contexts.close(entry);
		});
	}

	private createSource(entry: ContextEntry, track: MediaStreamTrack): MediaStreamAudioSourceNode | null {
		try {
			return entry.context.createMediaStreamSource(new MediaStream([track]));
		} catch (error) {
			if (!isUnsupportedRateError(error)) throw error;
			return null;
		}
	}

	private acquireRateKeyedSource(track: MediaStreamTrack, shared: boolean): VoiceInputSourceLease | null {
		const trackRate = readTrackSampleRate(track);
		for (const rate of trackRate === null ? RATE_KEYED_CANDIDATE_RATES_HZ : [trackRate]) {
			const existing = shared ? [...this.shared].find((entry) => entry.context.sampleRate === rate) : undefined;
			const entry = existing ?? this.createEntry({sampleRate: rate}, shared);
			if (entry === null) continue;
			const source = this.createSource(entry, track);
			if (source !== null) return {lease: this.lease(entry, true), source};
			if (existing === undefined) this.contexts.close(entry);
		}
		return null;
	}

	private acquireSourceIn(track: MediaStreamTrack, shared: boolean): VoiceInputSourceLease | null {
		if (this.rateKeyed) return this.acquireRateKeyedSource(track, shared);
		const entry = shared ? this.resolveShared() : this.createEntry({sampleRate: VOICE_INPUT_SAMPLE_RATE_HZ}, false);
		if (entry === null) return null;
		const source = this.createSource(entry, track);
		if (source !== null) return {lease: this.lease(entry, true), source};
		this.options.logger.debug('voice.input_audio_context.rate_keyed', {
			sampleRate: entry.context.sampleRate,
		});
		this.rateKeyed = true;
		this.shared.delete(entry);
		if (entry.holders === 0) this.contexts.close(entry);
		return this.acquireRateKeyedSource(track, shared);
	}
}

export function whenAudioContextStarted(
	context: BaseAudioContext,
	maxWaitMs: number = VOICE_AUDIO_CONTEXT_START_WAIT_MS,
): Promise<void> {
	if (context.state !== 'suspended') return Promise.resolve();
	return new Promise<void>((resolve) => {
		const finish = (): void => {
			clearTimeout(timer);
			context.removeEventListener('statechange', onStateChange);
			resolve();
		};
		const onStateChange = (): void => {
			if (context.state !== 'suspended') finish();
		};
		const timer = setTimeout(finish, maxWaitMs);
		context.addEventListener('statechange', onStateChange);
	});
}

export interface VoiceOutputAudioContextOptions {
	readonly logger: VoiceClientLogger;
	readonly create: () => AudioContext | null;
}

export class VoiceOutputAudioContext {
	private current: ContextEntry | null = null;
	private readonly contexts: LeasedContexts;
	private readonly ownerLeases = new WeakMap<object, VoiceAudioContextLease>();

	constructor(private readonly options: VoiceOutputAudioContextOptions) {
		this.contexts = new LeasedContexts(options.logger, (entry) => {
			if (this.current === entry) this.current = null;
		});
	}

	get(): AudioContext | null {
		const entry = this.resolve();
		if (entry === null) return null;
		this.contexts.idleIfUnheld(entry);
		return entry.context;
	}

	acquire(): VoiceAudioContextLease | null {
		const entry = this.resolve();
		return entry === null ? null : this.contexts.lease(entry, false, () => this.contexts.idle(entry));
	}

	own(owner: object): VoiceAudioContextLease | null {
		const held = this.ownerLeases.get(owner);
		if (held !== undefined) return held;
		const lease = this.acquire();
		if (lease !== null) this.ownerLeases.set(owner, lease);
		return lease;
	}

	disown(owner: object): void {
		const lease = this.ownerLeases.get(owner);
		if (lease === undefined) return;
		this.ownerLeases.delete(owner);
		lease.release();
	}

	private resolve(): ContextEntry | null {
		const current = this.current;
		if (current !== null && current.context.state !== 'closed') return current;
		let context: AudioContext | null;
		try {
			context = this.options.create();
		} catch (error) {
			this.options.logger.warn('voice.output_audio_context.create_failed', {error});
			return null;
		}
		if (context === null) return null;
		this.current = this.contexts.entry(context);
		return this.current;
	}
}

export const VoiceAudioDeviceWarmState = Object.freeze({
	COLD: 'cold',
	SCHEDULED: 'scheduled',
	WARMING: 'warming',
	WARM: 'warm',
} as const);

export type VoiceAudioDeviceWarmState = (typeof VoiceAudioDeviceWarmState)[keyof typeof VoiceAudioDeviceWarmState];

export interface VoiceAudioDeviceWarmupOptions {
	readonly logger: VoiceClientLogger;
	readonly enumerate: () => Promise<unknown>;
	readonly whenIdle: (run: () => void) => () => void;
}

export class VoiceAudioDeviceWarmup {
	private current: VoiceAudioDeviceWarmState = VoiceAudioDeviceWarmState.COLD;
	private cancelIdle: (() => void) | null = null;

	constructor(private readonly options: VoiceAudioDeviceWarmupOptions) {}

	get state(): VoiceAudioDeviceWarmState {
		return this.current;
	}

	request(): void {
		if (this.current !== VoiceAudioDeviceWarmState.COLD) return;
		this.current = VoiceAudioDeviceWarmState.SCHEDULED;
		this.cancelIdle = this.options.whenIdle(() => this.run());
	}

	cancel(): void {
		if (this.current !== VoiceAudioDeviceWarmState.SCHEDULED) return;
		this.cancelIdle?.();
		this.cancelIdle = null;
		this.current = VoiceAudioDeviceWarmState.COLD;
	}

	private run(): void {
		this.cancelIdle = null;
		if (this.current !== VoiceAudioDeviceWarmState.SCHEDULED) return;
		this.current = VoiceAudioDeviceWarmState.WARMING;
		let enumerated: Promise<unknown>;
		try {
			enumerated = this.options.enumerate();
		} catch (error) {
			this.failed(error);
			return;
		}
		enumerated.then(
			() => {
				this.current = VoiceAudioDeviceWarmState.WARM;
			},
			(error: unknown) => this.failed(error),
		);
	}

	private failed(error: unknown): void {
		this.current = VoiceAudioDeviceWarmState.COLD;
		this.options.logger.debug('voice.audio_device_warmup.failed', {error});
	}
}

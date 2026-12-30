// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	FLUXER_VOICE_NATIVE_GRANT_STORAGE_KEY,
	FLUXER_VOICE_WINDOW_PORT_MESSAGE_TYPE,
	type FluxerVoiceHostExit,
	FluxerVoiceHostStart,
	type FluxerVoiceNativeCapabilities,
	FluxerVoicePortRefusal,
	type FluxerVoicePortResult,
} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {
	fluxerVoiceNativeBridgePresent,
	fluxerVoiceNativeDesktopAvailable,
	fluxerVoiceNativeProbePassed,
	fluxerVoiceNativeRequired,
} from '../support/FluxerVoicePrewarmPolicy';
import type {MediaPumpChannel} from './MediaPumpProtocol';
import {
	type NativePreviewSurfaceSource,
	NativePreviewSurfaces,
	type NativePreviewSurfaceWindow,
} from './NativePreviewSurfaces';
import {
	createNativeVideoWorker,
	NativeHostConnection,
	NativeHostStartError,
	NativeHostStartFailure,
	type NativeHostStop,
	NativePumpPort,
	type NativeVideoChannel,
} from './NativePumpPort';
import type {TimeoutScheduler} from './PromiseTimeout';

export const FLUXER_VOICE_NATIVE_CAPABILITIES_TIMEOUT_MS = 5_000;
export const FLUXER_VOICE_NATIVE_OPEN_RETRY_BASE_MS = 250;
export const FLUXER_VOICE_NATIVE_OPEN_RETRY_MAX_MS = 2_000;
export const FLUXER_VOICE_NATIVE_REQUIRED_JOIN_OPEN_ATTEMPTS = 3;
const FLUXER_VOICE_NATIVE_LATE_GRANT_WAIT_MS = 3_000;
const FLUXER_VOICE_NATIVE_LATE_GRANT_DETAIL = 'late';

export const FluxerVoiceEngineKind = Object.freeze({
	NATIVE: 'native',
	WEB: 'web',
} as const);

export type FluxerVoiceEngineKind = (typeof FluxerVoiceEngineKind)[keyof typeof FluxerVoiceEngineKind];

export const FluxerVoiceNativeUnavailableReason = Object.freeze({
	OLD_SHELL: 'old_shell',
	PROBE_FAILED: 'probe_failed',
	NOT_GRANTED: 'not_granted',
	HOST_REFUSED: 'host_refused',
	HOST_TIMEOUT: 'host_timeout',
	HOST_FAILED: 'host_failed',
	CAPABILITIES_INVALID: 'capabilities_invalid',
	DAVE_UNAVAILABLE: 'dave_unavailable',
	ENGINE_STOPPED: 'engine_stopped',
} as const);

export type FluxerVoiceNativeUnavailableReason =
	(typeof FluxerVoiceNativeUnavailableReason)[keyof typeof FluxerVoiceNativeUnavailableReason];

export interface FluxerVoiceNativeUnavailable {
	readonly reason: FluxerVoiceNativeUnavailableReason;
	readonly detail: string | null;
	readonly stop: NativeHostStop | null;
}

export const FluxerVoiceNativeHostOrigin = Object.freeze({
	WARM: 'warm',
	COLD: 'cold',
	REUSED: 'reused',
} as const);

export type FluxerVoiceNativeHostOrigin =
	(typeof FluxerVoiceNativeHostOrigin)[keyof typeof FluxerVoiceNativeHostOrigin];

export const FluxerVoiceNativeHostMark = Object.freeze({
	PORT: 'port',
	READY: 'ready',
} as const);

export type FluxerVoiceNativeHostMark = (typeof FluxerVoiceNativeHostMark)[keyof typeof FluxerVoiceNativeHostMark];

export const FluxerVoicePrewarmPath = Object.freeze({
	NATIVE: 'native',
	WEB: 'web',
} as const);

export type FluxerVoicePrewarmPath = (typeof FluxerVoicePrewarmPath)[keyof typeof FluxerVoicePrewarmPath];

export interface FluxerVoiceNativeGrantStore {
	read(): boolean;
	write(granted: boolean): void;
}

export interface FluxerVoiceNativeHosts {
	createChannel(): MediaPumpChannel;
	release(): void;
}

export type FluxerVoiceEngineChoice =
	| {
			readonly kind: typeof FluxerVoiceEngineKind.NATIVE;
			readonly capabilities: FluxerVoiceNativeCapabilities;
			readonly hosts: FluxerVoiceNativeHosts;
			readonly origin: FluxerVoiceNativeHostOrigin;
	  }
	| {
			readonly kind: typeof FluxerVoiceEngineKind.WEB;
			readonly native: FluxerVoiceNativeUnavailable | null;
	  };

export interface FluxerVoiceEngineRequest {
	readonly electron: unknown;
	readonly connectionId: string;
	readonly nativeDesktop: boolean;
	readonly onNativeHost?: (mark: FluxerVoiceNativeHostMark) => void;
}

export interface FluxerVoiceNativeBridge {
	requestPort(): Promise<FluxerVoicePortResult>;
	onHostExit(listener: (exit: FluxerVoiceHostExit) => void): () => void;
	openPreviewSurfaces?(): boolean;
	prewarm?(): Promise<boolean>;
	enableNative?(): Promise<boolean>;
}

export interface FluxerVoicePortWindowMessage {
	readonly data: unknown;
	readonly ports: ReadonlyArray<MessagePort>;
	readonly source: unknown;
}

export interface FluxerVoicePortWindow {
	addEventListener(type: 'message', listener: (event: FluxerVoicePortWindowMessage) => void): void;
}

export interface FluxerVoiceEngineSelectorDependencies {
	readonly window: FluxerVoicePortWindow;
	readonly scheduler: TimeoutScheduler;
	readonly logger: VoiceClientLogger;
	readonly createVideoChannel: () => NativeVideoChannel;
	readonly grants: FluxerVoiceNativeGrantStore;
	readonly createPreviewSurfaces?: (bridge: FluxerVoiceNativeBridge) => NativePreviewSurfaceSource | null;
}

const FLUXER_VOICE_WEB_ENGINE: FluxerVoiceEngineChoice = Object.freeze({
	kind: FluxerVoiceEngineKind.WEB,
	native: null,
});

export function fluxerVoiceEngineDiagnostic(choice: FluxerVoiceEngineChoice): string {
	if (choice.kind === FluxerVoiceEngineKind.NATIVE) {
		return FluxerVoiceEngineKind.NATIVE;
	}
	const native = choice.native;
	if (native === null) {
		return FluxerVoiceEngineKind.WEB;
	}
	const reason = native.detail === null ? native.reason : `${native.reason}:${native.detail}`;
	return `${FluxerVoiceEngineKind.WEB} (native: ${reason})`;
}

function readBridge(electron: object): FluxerVoiceNativeBridge | null {
	if (!fluxerVoiceNativeBridgePresent(electron)) return null;
	return (electron as {fluxerVoice: FluxerVoiceNativeBridge}).fluxerVoice;
}

function unavailable(
	reason: FluxerVoiceNativeUnavailableReason,
	detail: string | null,
	stop: NativeHostStop | null = null,
): FluxerVoiceNativeUnavailable {
	return Object.freeze({reason, detail, stop});
}

function web(native: FluxerVoiceNativeUnavailable | null): FluxerVoiceEngineChoice {
	return native === null ? FLUXER_VOICE_WEB_ENGINE : Object.freeze({kind: FluxerVoiceEngineKind.WEB, native});
}

export class FluxerVoiceNativeRequiredError extends Error {
	readonly reason = FluxerVoicePortRefusal.VIRTUAL_AUDIO_UNAVAILABLE;

	constructor(readonly native: FluxerVoiceNativeUnavailable | null) {
		super(
			`The native voice engine is required on virtual audio devices and is unavailable: ${FluxerVoicePortRefusal.VIRTUAL_AUDIO_UNAVAILABLE} (${fluxerVoiceEngineDiagnostic(web(native))})`,
		);
		this.name = 'FluxerVoiceNativeRequiredError';
	}
}

function transientNativeFailure(native: FluxerVoiceNativeUnavailable): boolean {
	return (
		native.reason === FluxerVoiceNativeUnavailableReason.HOST_TIMEOUT ||
		(native.reason === FluxerVoiceNativeUnavailableReason.HOST_REFUSED &&
			(native.detail === FluxerVoicePortRefusal.DELIVERY_TIMEOUT ||
				native.detail === FluxerVoicePortRefusal.IPC_FAILED))
	);
}

function openRetryDelayMs(attempt: number): number {
	return Math.min(FLUXER_VOICE_NATIVE_OPEN_RETRY_BASE_MS * 2 ** (attempt - 1), FLUXER_VOICE_NATIVE_OPEN_RETRY_MAX_MS);
}

function refusedVirtualAudio(native: FluxerVoiceNativeUnavailable | null): boolean {
	return (
		native?.reason === FluxerVoiceNativeUnavailableReason.HOST_REFUSED &&
		native.detail === FluxerVoicePortRefusal.VIRTUAL_AUDIO_UNAVAILABLE
	);
}

class NativeHostOpenError extends Error {
	constructor(readonly unavailable: FluxerVoiceNativeUnavailable) {
		super(`The native voice engine is unavailable: ${unavailable.reason}`);
		this.name = 'NativeHostOpenError';
	}
}

function startFailureReason(error: unknown): FluxerVoiceNativeUnavailable {
	if (!(error instanceof NativeHostStartError)) {
		return unavailable(FluxerVoiceNativeUnavailableReason.HOST_FAILED, null);
	}
	switch (error.failure) {
		case NativeHostStartFailure.DAVE_UNAVAILABLE:
			return unavailable(FluxerVoiceNativeUnavailableReason.DAVE_UNAVAILABLE, null);
		case NativeHostStartFailure.CAPABILITIES:
			return unavailable(FluxerVoiceNativeUnavailableReason.CAPABILITIES_INVALID, null);
		case NativeHostStartFailure.HOST_FAILED:
		case NativeHostStartFailure.STOPPED:
			return unavailable(FluxerVoiceNativeUnavailableReason.HOST_FAILED, error.detail, error.stop);
	}
}

const DEADLINE_EXPIRED: unique symbol = Symbol('deadline expired');

interface Deadline {
	race<T>(promise: Promise<T>): Promise<T | typeof DEADLINE_EXPIRED>;
	clear(): void;
}

function startDeadline(scheduler: TimeoutScheduler, timeoutMs: number): Deadline {
	let timeout: number | null = null;
	const expired = new Promise<typeof DEADLINE_EXPIRED>((resolve) => {
		timeout = scheduler.setTimeout(() => resolve(DEADLINE_EXPIRED), timeoutMs);
	});
	return {
		race: (promise) => Promise.race([promise, expired]),
		clear: () => {
			if (timeout !== null) {
				scheduler.clearTimeout(timeout);
				timeout = null;
			}
		},
	};
}

interface PortWaiter {
	readonly resolve: (port: MessagePort) => void;
}

class NativePortInbox {
	private installed = false;
	private readonly delivered = new Map<number, MessagePort>();
	private readonly waiters = new Map<number, PortWaiter>();
	private readonly abandoned = new Set<number>();

	constructor(private readonly window: FluxerVoicePortWindow) {}

	install(): void {
		if (this.installed) {
			return;
		}
		this.installed = true;
		this.window.addEventListener('message', (event) => this.onMessage(event));
	}

	take(portId: number): Promise<MessagePort> {
		const ready = this.delivered.get(portId);
		if (ready !== undefined) {
			this.delivered.delete(portId);
			return Promise.resolve(ready);
		}
		return new Promise((resolve) => {
			this.waiters.set(portId, {resolve});
		});
	}

	abandon(portId: number): void {
		this.waiters.delete(portId);
		const ready = this.delivered.get(portId);
		if (ready !== undefined) {
			this.delivered.delete(portId);
			ready.close();
			return;
		}
		this.abandoned.add(portId);
	}

	private onMessage(event: FluxerVoicePortWindowMessage): void {
		const data = event.data as {type?: unknown; portId?: unknown} | null;
		if (data?.type !== FLUXER_VOICE_WINDOW_PORT_MESSAGE_TYPE || event.source !== this.window) {
			return;
		}
		const port = event.ports[0];
		const portId = data.portId;
		if (port === undefined) {
			return;
		}
		if (event.ports.length !== 1 || typeof portId !== 'number' || !Number.isSafeInteger(portId) || portId <= 0) {
			for (const extra of event.ports) {
				extra.close();
			}
			return;
		}
		if (this.abandoned.delete(portId)) {
			port.close();
			return;
		}
		for (const [staleId, stale] of this.delivered) {
			if (staleId <= portId) {
				this.delivered.delete(staleId);
				stale.close();
			}
		}
		const waiter = this.waiters.get(portId);
		if (waiter === undefined) {
			this.delivered.set(portId, port);
			return;
		}
		this.waiters.delete(portId);
		waiter.resolve(port);
	}
}

interface OpenedHost {
	readonly connection: NativeHostConnection;
	readonly capabilities: FluxerVoiceNativeCapabilities;
}

function hostOrigin(capabilities: FluxerVoiceNativeCapabilities): FluxerVoiceNativeHostOrigin {
	return capabilities.hostStart === FluxerVoiceHostStart.WARM
		? FluxerVoiceNativeHostOrigin.WARM
		: FluxerVoiceNativeHostOrigin.COLD;
}

interface JoinedEngine {
	readonly connectionId: string;
	readonly kind: FluxerVoiceEngineKind;
}

export class FluxerVoiceEngineSelector {
	private readonly deps: FluxerVoiceEngineSelectorDependencies;
	private readonly inbox: NativePortInbox;
	private failure: FluxerVoiceNativeUnavailable | null = null;
	private current: NativeHostConnection | null = null;
	private joined: JoinedEngine | null = null;
	private opening: Promise<unknown> = Promise.resolve();
	private previewSurfaces: NativePreviewSurfaceSource | null | undefined;
	private lateNative: Promise<boolean> | null = null;
	private lateNativeEnabled = false;

	constructor(deps: FluxerVoiceEngineSelectorDependencies) {
		this.deps = deps;
		this.inbox = new NativePortInbox(deps.window);
	}

	get nativeFailure(): FluxerVoiceNativeUnavailable | null {
		return this.failure;
	}

	willSelectNative(electron: unknown, nativeDesktop: boolean): boolean {
		return this.failure === null && nativeDesktop && this.nativeDesktopAvailable(electron);
	}

	private nativeDesktopAvailable(electron: unknown): boolean {
		return this.lateNativeEnabled || fluxerVoiceNativeDesktopAvailable(electron);
	}

	private enableLateNative(electron: unknown): Promise<boolean> | null {
		if (typeof electron !== 'object' || electron === null || fluxerVoiceNativeProbePassed(electron)) {
			return null;
		}
		const bridge = readBridge(electron);
		if (bridge?.enableNative === undefined) {
			return null;
		}
		this.lateNative ??= bridge.enableNative().then(
			(enabled) => {
				this.deps.logger.info('voice.fluxer_voice_native_engine.late_grant', {enabled});
				if (enabled) {
					this.lateNativeEnabled = true;
				} else {
					this.lateNative = null;
				}
				return enabled;
			},
			() => {
				this.lateNative = null;
				return false;
			},
		);
		return this.lateNative;
	}

	private async lateNativeWithin(electron: object): Promise<FluxerVoiceNativeUnavailable | null> {
		const enabling = this.enableLateNative(electron);
		if (enabling === null) {
			return unavailable(FluxerVoiceNativeUnavailableReason.PROBE_FAILED, null);
		}
		const deadline = startDeadline(this.deps.scheduler, FLUXER_VOICE_NATIVE_LATE_GRANT_WAIT_MS);
		try {
			const enabled = await deadline.race(enabling);
			if (enabled === DEADLINE_EXPIRED) {
				return unavailable(FluxerVoiceNativeUnavailableReason.NOT_GRANTED, FLUXER_VOICE_NATIVE_LATE_GRANT_DETAIL);
			}
			return enabled ? null : unavailable(FluxerVoiceNativeUnavailableReason.PROBE_FAILED, null);
		} finally {
			deadline.clear();
		}
	}

	prewarm(electron: unknown): FluxerVoicePrewarmPath {
		if (!this.willSelectNative(electron, this.deps.grants.read())) {
			return FluxerVoicePrewarmPath.WEB;
		}
		const bridge = readBridge(electron as object);
		if (bridge?.prewarm !== undefined) {
			bridge.prewarm().then(
				(started) => this.deps.logger.debug('voice.fluxer_voice_native_engine.prewarm', {started}),
				() => {},
			);
		}
		return FluxerVoicePrewarmPath.NATIVE;
	}

	noteGrant(electron: unknown, nativeDesktop: boolean): FluxerVoicePrewarmPath | null {
		this.deps.grants.write(nativeDesktop);
		if (!nativeDesktop) {
			return null;
		}
		if (!this.lateNativeEnabled) {
			void this.enableLateNative(electron)?.then((enabled) => {
				if (enabled) this.prewarm(electron);
			});
		}
		return this.prewarm(electron);
	}

	async select(request: FluxerVoiceEngineRequest): Promise<FluxerVoiceEngineChoice> {
		this.deps.grants.write(request.nativeDesktop);
		const choice = await this.choose(request);
		if (
			choice.kind === FluxerVoiceEngineKind.WEB &&
			(fluxerVoiceNativeRequired(request.electron) || refusedVirtualAudio(choice.native))
		) {
			const refused = new FluxerVoiceNativeRequiredError(choice.native);
			this.deps.logger.error('voice.fluxer_voice_engine.refused', {
				reason: refused.reason,
				engine: fluxerVoiceEngineDiagnostic(choice),
			});
			throw refused;
		}
		this.joined = {connectionId: request.connectionId, kind: choice.kind};
		this.deps.logger.info('voice.fluxer_voice_engine.selected', {
			engine: fluxerVoiceEngineDiagnostic(choice),
		});
		return choice;
	}

	async openMicTest(electron: unknown): Promise<FluxerVoiceEngineChoice> {
		if (!this.willSelectNative(electron, this.deps.grants.read())) {
			return FLUXER_VOICE_WEB_ENGINE;
		}
		const bridge = readBridge(electron as object);
		if (bridge === null) {
			return FLUXER_VOICE_WEB_ENGINE;
		}
		let opened: OpenedHost;
		try {
			opened = await this.open(bridge, null);
		} catch (error) {
			this.deps.logger.warn('voice.fluxer_voice_mic_test_host.failed', {error});
			return FLUXER_VOICE_WEB_ENGINE;
		}
		return Object.freeze({
			kind: FluxerVoiceEngineKind.NATIVE,
			capabilities: opened.capabilities,
			hosts: this.hosts(bridge, opened.connection),
			origin: hostOrigin(opened.capabilities),
		});
	}

	private async choose(request: FluxerVoiceEngineRequest): Promise<FluxerVoiceEngineChoice> {
		const electron = request.electron;
		if (typeof electron !== 'object' || electron === null) {
			return FLUXER_VOICE_WEB_ENGINE;
		}
		const bridge = readBridge(electron);
		if (bridge === null) {
			return web(unavailable(FluxerVoiceNativeUnavailableReason.OLD_SHELL, null));
		}
		const keptNative =
			this.joined?.connectionId === request.connectionId && this.joined.kind === FluxerVoiceEngineKind.NATIVE;
		if (!request.nativeDesktop && !keptNative) {
			return web(unavailable(FluxerVoiceNativeUnavailableReason.NOT_GRANTED, null));
		}
		if (!fluxerVoiceNativeProbePassed(electron) && !this.lateNativeEnabled) {
			const late = await this.lateNativeWithin(electron);
			if (late !== null) {
				return web(late);
			}
		}
		if (this.failure !== null) {
			return web(this.failure);
		}
		const current = this.current;
		if (keptNative && current?.live === true && current.capabilities !== null) {
			return Object.freeze({
				kind: FluxerVoiceEngineKind.NATIVE,
				capabilities: current.capabilities,
				hosts: this.hosts(bridge, null),
				origin: FluxerVoiceNativeHostOrigin.REUSED,
			});
		}
		const attempts = fluxerVoiceNativeRequired(electron) ? FLUXER_VOICE_NATIVE_REQUIRED_JOIN_OPEN_ATTEMPTS : 1;
		let opened: OpenedHost;
		try {
			opened = await this.openRetrying(bridge, request.onNativeHost ?? null, attempts, () => true);
		} catch (error) {
			return web(this.failure ?? this.openFailure(error));
		}
		return Object.freeze({
			kind: FluxerVoiceEngineKind.NATIVE,
			capabilities: opened.capabilities,
			hosts: this.hosts(bridge, opened.connection),
			origin: hostOrigin(opened.capabilities),
		});
	}

	private hosts(bridge: FluxerVoiceNativeBridge, initial: NativeHostConnection | null): FluxerVoiceNativeHosts {
		let unused: NativeHostConnection | null = initial;
		return {
			createChannel: () => {
				let channel: NativePumpPort | null = null;
				const host = unused === null ? this.reopen(bridge, () => channel?.running !== false) : Promise.resolve(unused);
				unused = null;
				channel = new NativePumpPort({
					host,
					video: this.deps.createVideoChannel(),
					logger: this.deps.logger,
					previewSurfaces: this.previewSurfacesFor(bridge),
				});
				return channel;
			},
			release: () => {
				unused?.close();
				unused = null;
			},
		};
	}

	private previewSurfacesFor(bridge: FluxerVoiceNativeBridge): NativePreviewSurfaceSource | null {
		if (this.previewSurfaces === undefined) {
			this.previewSurfaces = this.deps.createPreviewSurfaces?.(bridge) ?? null;
		}
		return this.previewSurfaces;
	}

	private reopen(bridge: FluxerVoiceNativeBridge, wanted: () => boolean): Promise<NativeHostConnection> {
		if (this.failure !== null) {
			return Promise.reject(new NativeHostOpenError(this.failure));
		}
		return this.openRetrying(bridge, null, Number.POSITIVE_INFINITY, wanted).then((opened) => opened.connection);
	}

	private async openRetrying(
		bridge: FluxerVoiceNativeBridge,
		onMark: ((mark: FluxerVoiceNativeHostMark) => void) | null,
		attempts: number,
		wanted: () => boolean,
	): Promise<OpenedHost> {
		for (let attempt = 1; ; attempt++) {
			try {
				return await this.open(bridge, onMark);
			} catch (error) {
				if (this.failure !== null) {
					throw error;
				}
				const native = this.fail(this.openFailure(error));
				if (!transientNativeFailure(native) || attempt >= attempts || !wanted()) {
					throw error;
				}
				await this.sleep(openRetryDelayMs(attempt));
				if (!wanted()) {
					throw error;
				}
			}
		}
	}

	private sleep(delayMs: number): Promise<void> {
		return new Promise((resolve) => {
			this.deps.scheduler.setTimeout(resolve, delayMs);
		});
	}

	private openFailure(error: unknown): FluxerVoiceNativeUnavailable {
		return error instanceof NativeHostOpenError ? error.unavailable : startFailureReason(error);
	}

	private fail(native: FluxerVoiceNativeUnavailable): FluxerVoiceNativeUnavailable {
		const transient = transientNativeFailure(native);
		this.deps.logger.warn('voice.fluxer_voice_native_engine.failed', {
			reason: native.reason,
			detail: native.detail,
			transient,
		});
		if (transient) {
			return native;
		}
		this.failure ??= native;
		return this.failure;
	}

	private open(
		bridge: FluxerVoiceNativeBridge,
		onMark: ((mark: FluxerVoiceNativeHostMark) => void) | null,
	): Promise<OpenedHost> {
		const opened = this.opening.then(() => this.openNow(bridge, onMark));
		this.opening = opened.catch(() => undefined);
		return opened;
	}

	private async openNow(
		bridge: FluxerVoiceNativeBridge,
		onMark: ((mark: FluxerVoiceNativeHostMark) => void) | null,
	): Promise<OpenedHost> {
		if (this.failure !== null) {
			throw new NativeHostOpenError(this.failure);
		}
		this.current = null;
		this.inbox.install();
		const deadline = startDeadline(this.deps.scheduler, FLUXER_VOICE_NATIVE_CAPABILITIES_TIMEOUT_MS);
		const timedOut = (): NativeHostOpenError =>
			new NativeHostOpenError(unavailable(FluxerVoiceNativeUnavailableReason.HOST_TIMEOUT, null));
		try {
			const requested = bridge
				.requestPort()
				.catch((): FluxerVoicePortResult => ({ok: false, reason: FluxerVoicePortRefusal.IPC_FAILED}));
			const result = await deadline.race(requested);
			if (result === DEADLINE_EXPIRED) {
				void requested.then((late) => {
					if (late.ok) {
						this.inbox.abandon(late.portId);
					}
				});
				throw timedOut();
			}
			if (!result.ok) {
				throw new NativeHostOpenError(unavailable(FluxerVoiceNativeUnavailableReason.HOST_REFUSED, result.reason));
			}
			const port = await deadline.race(this.inbox.take(result.portId));
			if (port === DEADLINE_EXPIRED) {
				this.inbox.abandon(result.portId);
				throw timedOut();
			}
			onMark?.(FluxerVoiceNativeHostMark.PORT);
			const connection = new NativeHostConnection({
				portId: result.portId,
				port,
				exits: bridge,
				scheduler: this.deps.scheduler,
				logger: this.deps.logger,
				onStopped: (stopped, stop) => this.onConnectionStopped(stopped, stop),
			});
			this.current = connection;
			const capabilities = await deadline.race(connection.waitReady());
			if (capabilities === DEADLINE_EXPIRED) {
				connection.close();
				throw timedOut();
			}
			onMark?.(FluxerVoiceNativeHostMark.READY);
			return {connection, capabilities};
		} finally {
			deadline.clear();
		}
	}

	private onConnectionStopped(connection: NativeHostConnection, stop: NativeHostStop): void {
		if (connection !== this.current) {
			return;
		}
		this.current = null;
		if (connection.capabilities === null) {
			return;
		}
		this.fail(unavailable(FluxerVoiceNativeUnavailableReason.ENGINE_STOPPED, stopDetail(stop), stop));
	}
}

function stopDetail(stop: NativeHostStop): string {
	return stop.detail === null ? stop.cause : `${stop.cause}:${stop.detail}`;
}

let nativeGrantStorage: Storage | null = null;

export function setFluxerVoiceNativeGrantStorage(storage: Storage | null): void {
	nativeGrantStorage = storage;
}

const browserNativeGrantStore: FluxerVoiceNativeGrantStore = Object.freeze({
	read: () => {
		try {
			return nativeGrantStorage?.getItem(FLUXER_VOICE_NATIVE_GRANT_STORAGE_KEY) === '1';
		} catch {
			return false;
		}
	},
	write: (granted: boolean) => {
		try {
			if (granted) {
				nativeGrantStorage?.setItem(FLUXER_VOICE_NATIVE_GRANT_STORAGE_KEY, '1');
			} else {
				nativeGrantStorage?.removeItem(FLUXER_VOICE_NATIVE_GRANT_STORAGE_KEY);
			}
		} catch {}
	},
});

let browserSelector: FluxerVoiceEngineSelector | null = null;

function browserFluxerVoiceEngineSelector(logger: VoiceClientLogger): FluxerVoiceEngineSelector {
	browserSelector ??= new FluxerVoiceEngineSelector({
		window,
		scheduler: {
			setTimeout: (callback, timeoutMs) => window.setTimeout(callback, timeoutMs),
			clearTimeout: (timeout) => window.clearTimeout(timeout),
		},
		logger,
		createVideoChannel: createNativeVideoWorker,
		grants: browserNativeGrantStore,
		createPreviewSurfaces: (bridge) =>
			NativePreviewSurfaces.open(window as unknown as NativePreviewSurfaceWindow, bridge, {
				setTimeout: (callback, delayMs) => window.setTimeout(callback, delayMs),
				clearTimeout: (handle) => window.clearTimeout(handle as number),
			}),
	});
	return browserSelector;
}

export function fluxerVoiceNativeFailure(): FluxerVoiceNativeUnavailable | null {
	return browserSelector?.nativeFailure ?? null;
}

export function selectFluxerVoiceEngine(
	request: FluxerVoiceEngineRequest,
	logger: VoiceClientLogger,
): Promise<FluxerVoiceEngineChoice> {
	return browserFluxerVoiceEngineSelector(logger).select(request);
}

export function openFluxerVoiceMicTestEngine(
	electron: unknown,
	logger: VoiceClientLogger,
): Promise<FluxerVoiceEngineChoice> {
	return browserFluxerVoiceEngineSelector(logger).openMicTest(electron);
}

export function prewarmFluxerVoiceEngine(electron: unknown, logger: VoiceClientLogger): FluxerVoicePrewarmPath {
	return browserFluxerVoiceEngineSelector(logger).prewarm(electron);
}

export function noteFluxerVoiceNativeGrant(
	electron: unknown,
	nativeDesktop: boolean,
	logger: VoiceClientLogger,
): FluxerVoicePrewarmPath | null {
	return browserFluxerVoiceEngineSelector(logger).noteGrant(electron, nativeDesktop);
}

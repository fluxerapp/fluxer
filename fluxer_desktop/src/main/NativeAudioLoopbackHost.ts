// SPDX-License-Identifier: AGPL-3.0-or-later

import {EventEmitter} from 'node:events';
import {errorMessage} from '@electron/common/ErrorMessage';
import {
	type FluxerLoopbackCaptureOptions,
	type FluxerLoopbackRequest,
	type MainToFluxerLoopbackHostMessage,
	readFluxerLoopbackHostMessage,
} from '@electron/loopback-host/FluxerLoopbackHostProtocol';
import {FluxerVoiceHostExitCode} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';

const NATIVE_AUDIO_LOOPBACK_HOST_RESTART_BUDGET = 1;
const NATIVE_AUDIO_LOOPBACK_HOST_IDLE_MS = 60_000;
const NATIVE_AUDIO_LOOPBACK_HOST_REQUEST_TIMEOUT_MS = 10_000;
const NATIVE_AUDIO_LOOPBACK_HOST_STOP_TIMEOUT_MS = 3_000;
const NATIVE_AUDIO_LOOPBACK_HOST_SHUTDOWN_TIMEOUT_MS = 2_000;

export interface NativeAudioLoopbackHostProcess {
	postMessage(message: MainToFluxerLoopbackHostMessage, transfer?: ReadonlyArray<unknown>): void;
	onExit(listener: (code: number) => void): void;
	onMessage(listener: (message: unknown) => void): void;
	kill(): void;
}

export interface NativeAudioLoopbackHostDependencies {
	readonly fork: () => NativeAudioLoopbackHostProcess;
	readonly log: (level: 'info' | 'warn' | 'error', message: string, detail?: unknown) => void;
	readonly setTimeout: (callback: () => void, delayMs: number) => unknown;
	readonly clearTimeout: (timer: unknown) => void;
}

interface PendingRequest {
	readonly resolve: (value: unknown) => void;
	readonly reject: (error: Error) => void;
	readonly timer: unknown;
}

interface HostEntry {
	readonly process: NativeAudioLoopbackHostProcess;
	readonly pending: Map<number, PendingRequest>;
	readonly captures: Map<string, NativeAudioLoopbackCapture>;
	exited: boolean;
	retiring: boolean;
	idleTimer: unknown;
	killTimer: unknown;
	readonly exitedPromise: Promise<void>;
	readonly markExited: () => void;
}

class NativeAudioLoopbackHostUnavailableError extends Error {}

export class NativeAudioLoopbackCapture extends EventEmitter {
	private started = false;
	private closed = false;
	private startWaiter: {resolve: () => void; reject: (error: Error) => void} | null = null;
	private startPromise: Promise<void> | null = null;
	private stopWaiters: Array<() => void> = [];
	private stopTimer: unknown = null;

	constructor(
		private readonly host: NativeAudioLoopbackHost,
		readonly captureId: string,
		private readonly pid: number,
		private readonly options: FluxerLoopbackCaptureOptions,
		private sinkPort: unknown,
	) {
		super();
	}

	start(): Promise<void> {
		if (this.startPromise !== null) {
			return this.startPromise;
		}
		this.startPromise = new Promise<void>((resolve, reject) => {
			this.startWaiter = {resolve, reject};
		});
		const port = this.sinkPort;
		this.sinkPort = null;
		try {
			this.host.startCapture(
				this,
				{type: 'start', captureId: this.captureId, pid: this.pid, options: this.options},
				port,
			);
		} catch (error) {
			(port as {close?: () => void} | null)?.close?.();
			this.markClosed(error instanceof Error ? error : new Error(errorMessage(error)));
		}
		return this.startPromise;
	}

	stop(): Promise<void> {
		if (this.closed) {
			return Promise.resolve();
		}
		const stopped = new Promise<void>((resolve) => this.stopWaiters.push(resolve));
		if (this.stopTimer === null) {
			this.host.stopCapture(this.captureId);
			this.stopTimer = this.host.armStopTimeout(this.captureId);
		}
		return stopped;
	}

	setEndpoints(endpoints: Array<string>): Promise<boolean> {
		if (this.closed) {
			return Promise.resolve(false);
		}
		return this.host
			.request({type: 'setEndpoints', captureId: this.captureId, endpoints})
			.then((value) => value === true);
	}

	handleStarted(): void {
		if (this.closed || this.started) {
			return;
		}
		this.started = true;
		this.startWaiter?.resolve();
		this.startWaiter = null;
	}

	handleFrame(frame: unknown): void {
		if (!this.closed) {
			this.emit('frame', frame);
		}
	}

	handleError(message: string): void {
		if (this.closed) {
			return;
		}
		const error = new Error(message);
		if (!this.started) {
			this.startWaiter?.reject(error);
			this.startWaiter = null;
			return;
		}
		this.report(error);
	}

	handleRefused(): void {
		if (!this.closed && this.started) {
			this.emit('refused');
		}
	}

	handleClosed(): void {
		if (this.closed) {
			return;
		}
		this.markClosed(new Error('The audio capture closed before it started'));
		this.emit('closed');
	}

	handleHostExit(detail: string): void {
		if (this.closed) {
			return;
		}
		const reportable = this.started && this.stopTimer === null;
		this.markClosed(new Error(detail));
		if (reportable) {
			this.report(new Error(detail));
		}
	}

	private report(error: Error): void {
		if (this.listenerCount('error') > 0) {
			this.emit('error', error);
		}
	}

	private markClosed(startError: Error): void {
		this.closed = true;
		this.host.forgetCapture(this.captureId);
		if (this.stopTimer !== null) {
			this.host.clearStopTimeout(this.stopTimer);
			this.stopTimer = null;
		}
		if (!this.started) {
			this.startWaiter?.reject(startError);
			this.startWaiter = null;
		}
		const waiters = this.stopWaiters;
		this.stopWaiters = [];
		for (const resolve of waiters) {
			resolve();
		}
	}
}

export class NativeAudioLoopbackHost {
	private entry: HostEntry | null = null;
	private crashes = 0;
	private nextRequestId = 1;
	private stopping = false;
	private readonly retiring = new Set<HostEntry>();

	constructor(private readonly deps: NativeAudioLoopbackHostDependencies) {}

	get crashCount(): number {
		return this.crashes;
	}

	get restartBudgetSpent(): boolean {
		return this.crashes > NATIVE_AUDIO_LOOPBACK_HOST_RESTART_BUDGET;
	}

	createCapture(
		captureId: string,
		pid: number,
		options: FluxerLoopbackCaptureOptions,
		sinkPort: unknown,
	): NativeAudioLoopbackCapture {
		return new NativeAudioLoopbackCapture(this, captureId, pid, options, sinkPort);
	}

	request(request: FluxerLoopbackRequest): Promise<unknown> {
		let entry: HostEntry;
		try {
			entry = this.liveEntry();
		} catch (error) {
			return Promise.reject(error);
		}
		const requestId = this.nextRequestId++;
		return new Promise<unknown>((resolve, reject) => {
			const timer = this.deps.setTimeout(() => {
				if (entry.pending.delete(requestId)) {
					reject(new Error(`The audio capture host did not answer ${request.type} in time`));
					this.deps.log('warn', 'The audio capture host stalled on a request, killing it', {type: request.type});
					this.kill(entry);
				}
			}, NATIVE_AUDIO_LOOPBACK_HOST_REQUEST_TIMEOUT_MS);
			entry.pending.set(requestId, {resolve, reject, timer});
			this.clearIdle(entry);
			try {
				entry.process.postMessage({...request, requestId} as MainToFluxerLoopbackHostMessage);
			} catch (error) {
				entry.pending.delete(requestId);
				this.deps.clearTimeout(timer);
				reject(error instanceof Error ? error : new Error(errorMessage(error)));
				this.armIdle(entry);
			}
		});
	}

	startCapture(
		capture: NativeAudioLoopbackCapture,
		message: Extract<MainToFluxerLoopbackHostMessage, {type: 'start'}>,
		sinkPort: unknown,
	): void {
		const entry = this.liveEntry();
		entry.captures.set(capture.captureId, capture);
		this.clearIdle(entry);
		entry.process.postMessage(message, sinkPort === null || sinkPort === undefined ? [] : [sinkPort]);
	}

	stopCapture(captureId: string): void {
		const entry = this.entry;
		if (entry === null || entry.exited || !entry.captures.has(captureId)) {
			return;
		}
		try {
			entry.process.postMessage({type: 'stop', captureId});
		} catch (error) {
			this.deps.log('warn', 'The audio capture host did not take a stop request', errorMessage(error));
		}
	}

	armStopTimeout(captureId: string): unknown {
		const entry = this.entry;
		return this.deps.setTimeout(() => {
			if (entry?.captures.has(captureId) && !entry.exited) {
				this.deps.log('warn', 'The audio capture host did not stop a capture in time, killing it', {captureId});
				this.kill(entry);
			}
		}, NATIVE_AUDIO_LOOPBACK_HOST_STOP_TIMEOUT_MS);
	}

	clearStopTimeout(timer: unknown): void {
		this.deps.clearTimeout(timer);
	}

	forgetCapture(captureId: string): void {
		const entry = this.entry;
		if (entry === null || !entry.captures.delete(captureId)) {
			return;
		}
		this.armIdle(entry);
	}

	shutdown(): Promise<void> {
		this.stopping = true;
		if (this.entry !== null) {
			this.retire(this.entry);
		}
		return Promise.all(Array.from(this.retiring, (entry) => entry.exitedPromise)).then(() => undefined);
	}

	private liveEntry(): HostEntry {
		if (this.stopping) {
			throw new NativeAudioLoopbackHostUnavailableError('The audio capture host is shutting down');
		}
		if (this.entry !== null && !this.entry.exited && !this.entry.retiring) {
			return this.entry;
		}
		if (this.restartBudgetSpent) {
			throw new NativeAudioLoopbackHostUnavailableError('The audio capture host crashed too often');
		}
		let child: NativeAudioLoopbackHostProcess;
		try {
			child = this.deps.fork();
		} catch (error) {
			this.crashes += 1;
			this.deps.log('error', 'The audio capture host could not start', {
				error: errorMessage(error),
				crashes: this.crashes,
			});
			throw new NativeAudioLoopbackHostUnavailableError('The audio capture host could not start');
		}
		let markExited!: () => void;
		const exitedPromise = new Promise<void>((resolve) => {
			markExited = resolve;
		});
		const entry: HostEntry = {
			process: child,
			pending: new Map(),
			captures: new Map(),
			exited: false,
			retiring: false,
			idleTimer: null,
			killTimer: null,
			exitedPromise,
			markExited,
		};
		child.onExit((code) => this.handleExit(entry, code));
		child.onMessage((message) => this.handleMessage(entry, message));
		this.entry = entry;
		return entry;
	}

	private handleMessage(entry: HostEntry, raw: unknown): void {
		if (entry.exited) {
			return;
		}
		const message = readFluxerLoopbackHostMessage(raw);
		if (message === null) {
			return;
		}
		if (message.type === 'reply') {
			const pending = entry.pending.get(message.requestId);
			if (pending === undefined) {
				return;
			}
			entry.pending.delete(message.requestId);
			this.deps.clearTimeout(pending.timer);
			if (message.ok) {
				pending.resolve(message.value);
			} else {
				pending.reject(new Error(message.error));
			}
			this.armIdle(entry);
			return;
		}
		const capture = entry.captures.get(message.captureId);
		if (capture === undefined) {
			return;
		}
		switch (message.type) {
			case 'started':
				capture.handleStarted();
				return;
			case 'frame':
				capture.handleFrame({
					samples: message.samples,
					sampleRate: message.sampleRate,
					channels: message.channels,
					timestampUs: message.timestampUs,
				});
				return;
			case 'error':
				capture.handleError(message.message);
				return;
			case 'refused':
				capture.handleRefused();
				return;
			case 'closed':
				capture.handleClosed();
				return;
		}
	}

	private handleExit(entry: HostEntry, code: number): void {
		if (entry.exited) {
			return;
		}
		entry.exited = true;
		this.clearIdle(entry);
		if (entry.killTimer !== null) {
			this.deps.clearTimeout(entry.killTimer);
			entry.killTimer = null;
		}
		this.retiring.delete(entry);
		if (this.entry === entry) {
			this.entry = null;
		}
		const clean = entry.retiring && code === FluxerVoiceHostExitCode.CLEAN;
		const detail = `The audio capture host exited (code ${code})`;
		if (!clean) {
			this.crashes += 1;
			this.deps.log('warn', 'The audio capture host exited unexpectedly', {
				code,
				crashes: this.crashes,
				restartable: !this.restartBudgetSpent,
				captures: entry.captures.size,
			});
		}
		for (const [requestId, pending] of entry.pending) {
			entry.pending.delete(requestId);
			this.deps.clearTimeout(pending.timer);
			pending.reject(new Error(detail));
		}
		for (const capture of [...entry.captures.values()]) {
			capture.handleHostExit(detail);
		}
		entry.captures.clear();
		entry.markExited();
	}

	private armIdle(entry: HostEntry): void {
		if (entry.exited || entry.retiring || entry.captures.size > 0 || entry.pending.size > 0) {
			return;
		}
		this.clearIdle(entry);
		entry.idleTimer = this.deps.setTimeout(() => {
			entry.idleTimer = null;
			if (entry.captures.size === 0 && entry.pending.size === 0) {
				this.retire(entry);
			}
		}, NATIVE_AUDIO_LOOPBACK_HOST_IDLE_MS);
	}

	private clearIdle(entry: HostEntry): void {
		if (entry.idleTimer !== null) {
			this.deps.clearTimeout(entry.idleTimer);
			entry.idleTimer = null;
		}
	}

	private retire(entry: HostEntry): void {
		if (entry.exited || entry.retiring) {
			return;
		}
		entry.retiring = true;
		this.clearIdle(entry);
		if (this.entry === entry) {
			this.entry = null;
		}
		this.retiring.add(entry);
		try {
			entry.process.postMessage({type: 'shutdown'});
		} catch (error) {
			this.deps.log('warn', 'The audio capture host did not take the shutdown request', errorMessage(error));
		}
		entry.killTimer = this.deps.setTimeout(() => {
			entry.killTimer = null;
			this.deps.log('warn', 'The audio capture host did not exit in time, killing it');
			entry.process.kill();
		}, NATIVE_AUDIO_LOOPBACK_HOST_SHUTDOWN_TIMEOUT_MS);
	}

	private kill(entry: HostEntry): void {
		if (entry.exited) {
			return;
		}
		if (this.entry === entry) {
			this.entry = null;
		}
		entry.process.kill();
	}
}

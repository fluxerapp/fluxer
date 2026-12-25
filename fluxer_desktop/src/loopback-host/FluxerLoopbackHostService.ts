// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type FluxerLoopbackBackendInfo,
	type FluxerLoopbackCaptureOptions,
	type FluxerLoopbackDescription,
	type FluxerLoopbackFrame,
	type FluxerLoopbackHostToMainMessage,
	type FluxerLoopbackPlaybackDevice,
	isFluxerLoopbackScreenAudioFormat,
	type MainToFluxerLoopbackHostMessage,
} from '@electron/loopback-host/FluxerLoopbackHostProtocol';
import {FluxerVoiceHostExitCode} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';

interface FluxerLoopbackAddonCapture {
	on(event: 'frame', listener: (frame: FluxerLoopbackFrame) => void): unknown;
	on(event: 'error', listener: (error: unknown) => void): unknown;
	on(event: 'closed', listener: () => void): unknown;
	start(): Promise<void> | void;
	stop(): Promise<void> | void;
	setEndpoints?(endpoints: Array<string>): boolean;
}

export interface FluxerLoopbackAddon {
	isSupported(): boolean;
	getBackendInfo?(): FluxerLoopbackBackendInfo;
	pidFromHwnd(hwnd: bigint): number;
	resolveAudioRootPid(pid: number, ownerPid?: number): number;
	listPlaybackDevices?(ownerPid?: number): Promise<Array<FluxerLoopbackPlaybackDevice>>;
	ProcessLoopback: new (pid: number, options: FluxerLoopbackCaptureOptions) => FluxerLoopbackAddonCapture;
	loadError?: unknown;
}

interface FluxerLoopbackSinkPort {
	postMessage(message: unknown): void;
	onClose(listener: () => void): void;
	start(): void;
	close(): void;
}

interface FluxerLoopbackHostParentEvent<Port> {
	readonly data: unknown;
	readonly ports: ReadonlyArray<Port>;
}

export interface FluxerLoopbackHostParent<Port> {
	on(event: 'message', listener: (event: FluxerLoopbackHostParentEvent<Port>) => void): unknown;
	postMessage(message: FluxerLoopbackHostToMainMessage): void;
}

export interface FluxerLoopbackHostDependencies<Port> {
	readonly loadAddon: () => FluxerLoopbackAddon;
	readonly adaptPort: (port: Port) => FluxerLoopbackSinkPort;
	readonly closePort: (port: Port) => void;
	readonly exit: (code: number) => void;
	readonly log: (message: string, detail?: unknown) => void;
}

interface HostedCapture {
	readonly capture: FluxerLoopbackAddonCapture;
	readonly sink: FluxerLoopbackSinkPort | null;
	closed: boolean;
}

type AddonLoad =
	| {readonly ok: true; readonly addon: FluxerLoopbackAddon}
	| {readonly ok: false; readonly error: unknown};

function errorText(error: unknown): string {
	if (error instanceof Error) {
		const code = (error as Error & {code?: unknown}).code;
		return typeof code === 'string' ? `${code}: ${error.message}` : error.message;
	}
	return String(error);
}

function isModuleNotFound(error: unknown): boolean {
	const text = errorText(error).toLowerCase();
	return text.includes('cannot find module') || text.includes('module_not_found');
}

export function serveFluxerLoopbackHost<Port>(
	parent: FluxerLoopbackHostParent<Port>,
	deps: FluxerLoopbackHostDependencies<Port>,
): void {
	let load: AddonLoad | null = null;
	const captures = new Map<string, HostedCapture>();

	const addonLoad = (): AddonLoad => {
		if (load !== null) {
			return load;
		}
		try {
			const addon = deps.loadAddon();
			load = addon.loadError ? {ok: false, error: addon.loadError} : {ok: true, addon};
		} catch (error) {
			load = {ok: false, error};
		}
		return load;
	};

	const requireAddon = (): FluxerLoopbackAddon => {
		const loaded = addonLoad();
		if (!loaded.ok) {
			throw loaded.error instanceof Error ? loaded.error : new Error(errorText(loaded.error));
		}
		return loaded.addon;
	};

	const describe = (): FluxerLoopbackDescription => {
		const loaded = addonLoad();
		if (!loaded.ok) {
			return {loaded: false, notInstalled: isModuleNotFound(loaded.error), detail: errorText(loaded.error)};
		}
		return {
			loaded: true,
			isSupported: loaded.addon.isSupported(),
			backendInfo: loaded.addon.getBackendInfo?.() ?? null,
		};
	};

	const post = (message: FluxerLoopbackHostToMainMessage): void => {
		parent.postMessage(message);
	};

	const close = (captureId: string): void => {
		const hosted = captures.get(captureId);
		if (hosted === undefined || hosted.closed) {
			return;
		}
		hosted.closed = true;
		captures.delete(captureId);
		hosted.sink?.close();
		post({type: 'closed', captureId});
	};

	const stopCapture = (captureId: string): void => {
		const hosted = captures.get(captureId);
		if (hosted === undefined) {
			return;
		}
		try {
			void Promise.resolve(hosted.capture.stop()).catch((error: unknown) =>
				deps.log('The loopback capture did not stop cleanly', errorText(error)),
			);
		} catch (error) {
			deps.log('The loopback capture did not stop cleanly', errorText(error));
		}
		close(captureId);
	};

	const refuse = (captureId: string): void => {
		if (!captures.has(captureId)) {
			return;
		}
		post({type: 'refused', captureId});
		stopCapture(captureId);
	};

	const deliverFrame = (captureId: string, sink: FluxerLoopbackSinkPort | null, frame: FluxerLoopbackFrame): void => {
		if (!captures.has(captureId)) {
			return;
		}
		if (sink === null) {
			post({
				type: 'frame',
				captureId,
				sampleRate: frame.sampleRate,
				channels: frame.channels,
				timestampUs: frame.timestampUs,
				samples: frame.samples,
			});
			return;
		}
		if (
			!(frame.samples instanceof Float32Array) ||
			!isFluxerLoopbackScreenAudioFormat(frame.sampleRate, frame.channels)
		) {
			refuse(captureId);
			return;
		}
		try {
			sink.postMessage({
				type: 'screenAudioPcm',
				sampleRate: frame.sampleRate,
				channels: frame.channels,
				samples: frame.samples,
			});
		} catch (error) {
			deps.log('The voice host port did not take a screen audio frame', errorText(error));
			refuse(captureId);
		}
	};

	const start = (
		message: Extract<MainToFluxerLoopbackHostMessage, {type: 'start'}>,
		ports: ReadonlyArray<Port>,
	): void => {
		const {captureId} = message;
		if (captures.has(captureId) || ports.length > 1) {
			for (const port of ports) {
				deps.closePort(port);
			}
			post({type: 'error', captureId, message: 'The loopback capture request was malformed'});
			post({type: 'closed', captureId});
			return;
		}
		const sink = ports[0] === undefined ? null : deps.adaptPort(ports[0]);
		let capture: FluxerLoopbackAddonCapture;
		try {
			capture = new (requireAddon().ProcessLoopback)(message.pid, message.options);
		} catch (error) {
			sink?.close();
			post({type: 'error', captureId, message: errorText(error)});
			post({type: 'closed', captureId});
			return;
		}
		captures.set(captureId, {capture, sink, closed: false});
		capture.on('frame', (frame) => deliverFrame(captureId, sink, frame));
		capture.on('error', (error) => {
			if (captures.has(captureId)) {
				post({type: 'error', captureId, message: errorText(error)});
			}
		});
		capture.on('closed', () => close(captureId));
		if (sink !== null) {
			sink.onClose(() => refuse(captureId));
			sink.start();
		}
		let started: Promise<void>;
		try {
			started = Promise.resolve(capture.start());
		} catch (error) {
			started = Promise.reject(error);
		}
		started.then(
			() => {
				if (captures.has(captureId)) {
					post({type: 'started', captureId});
				}
			},
			(error: unknown) => {
				if (captures.has(captureId)) {
					post({type: 'error', captureId, message: errorText(error)});
					stopCapture(captureId);
				}
			},
		);
	};

	const answer = async (message: Extract<MainToFluxerLoopbackHostMessage, {requestId: number}>): Promise<unknown> => {
		switch (message.type) {
			case 'describe':
				return describe();
			case 'pidFromHwnd':
				return requireAddon().pidFromHwnd(message.hwnd);
			case 'resolveAudioRootPid':
				return requireAddon().resolveAudioRootPid(message.pid, message.ownerPid);
			case 'listPlaybackDevices': {
				const addon = requireAddon();
				return typeof addon.listPlaybackDevices === 'function' ? addon.listPlaybackDevices(message.ownerPid) : [];
			}
			case 'setEndpoints': {
				const hosted = captures.get(message.captureId);
				if (hosted === undefined || typeof hosted.capture.setEndpoints !== 'function') {
					return false;
				}
				return hosted.capture.setEndpoints(message.endpoints);
			}
		}
	};

	const reply = (message: Extract<MainToFluxerLoopbackHostMessage, {requestId: number}>): void => {
		const {requestId} = message;
		answer(message).then(
			(value) => post({type: 'reply', requestId, ok: true, value}),
			(error: unknown) => post({type: 'reply', requestId, ok: false, error: errorText(error)}),
		);
	};

	parent.on('message', (event) => {
		const message = event.data as MainToFluxerLoopbackHostMessage | null;
		if (message === null || typeof message !== 'object') {
			for (const port of event.ports) {
				deps.closePort(port);
			}
			return;
		}
		if (message.type === 'start') {
			start(message, event.ports);
			return;
		}
		for (const port of event.ports) {
			deps.closePort(port);
		}
		if (message.type === 'stop') {
			stopCapture(message.captureId);
			return;
		}
		if (message.type === 'shutdown') {
			for (const captureId of [...captures.keys()]) {
				stopCapture(captureId);
			}
			deps.exit(FluxerVoiceHostExitCode.CLEAN);
			return;
		}
		if ('requestId' in message && typeof message.requestId === 'number') {
			reply(message);
		}
	});
}

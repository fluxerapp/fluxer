// SPDX-License-Identifier: AGPL-3.0-or-later

import {errorMessage} from '@electron/common/ErrorMessage';
import {
	FLUXER_VOICE_HOST_ENGINE_METHODS,
	FLUXER_VOICE_PREVIEW_SURFACE_EXPORTED_KIND,
	FLUXER_VOICE_SCREEN_RESTORE_TOKEN_KIND,
	type FluxerVoiceHostEngineMethod,
	type FluxerVoicePortalSelection,
	type FluxerVoiceRestoreTokens,
	readFluxerVoicePortalSelection,
	readFluxerVoiceRestoreToken,
} from '@electron/voice-host/FluxerVoiceHostProtocol';
import {
	FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND,
	FLUXER_VOICE_PUSH_SCREEN_AUDIO_PCM_KIND,
	FluxerVoiceCommandRejection,
	type FluxerVoiceEncodedVideoMeta,
	FluxerVoiceHostExitCode,
	FluxerVoiceHostFailureStage,
	type FluxerVoiceHostMessage,
	FluxerVoiceHostMessageKind,
	type FluxerVoiceHostStart,
	type FluxerVoiceMicrophoneDenial,
	type FluxerVoiceNativeCapabilities,
	fluxerVoiceCapabilitiesWithCachedHardware,
	parseFluxerVoiceNativeCapabilities,
	parseFluxerVoicePushEncodedVideo,
	parseFluxerVoicePushScreenAudioPcm,
} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';

const PUBLISH_MICROPHONE_KIND = 'publishMicrophone';
const START_MIC_TEST_KIND = 'startMicTest';
const MICROPHONE_OPEN_KINDS: ReadonlySet<string> = new Set([PUBLISH_MICROPHONE_KIND, START_MIC_TEST_KIND]);
const MICROPHONE_CLOSES: ReadonlyMap<string, ReadonlySet<string>> = new Map([
	['unpublishMicrophone', new Set([PUBLISH_MICROPHONE_KIND])],
	['stopMicTest', new Set([START_MIC_TEST_KIND])],
	['destroy', MICROPHONE_OPEN_KINDS],
]);
const START_SCREEN_NATIVE_KIND = 'startScreenNative';
const SET_SCREEN_PREVIEW_ENDPOINT_KIND = 'setScreenPreviewEndpoint';
const REFUSE_SCREEN_PREVIEW_SURFACE_KIND = 'refuseScreenPreviewSurface';
const MICROPHONE_SCOPED_KINDS: ReadonlySet<string> = new Set([
	'setMicGate',
	'setAudioDtx',
	'setNoiseSuppression',
	'setApmConfig',
	'setVadThresholds',
	'setMicrophoneProcessingMode',
	'setMicrophoneClock',
	'attachReferencePort',
	'setReferenceClock',
	'detachReferencePort',
	'setMicTestMonitor',
]);

interface HeldCommand {
	readonly kind: string;
	readonly data: unknown;
}

export interface FluxerVoiceHostEngine {
	getCapabilities(): unknown;
	command(command: unknown): void;
	pushScreenAudioPcm(samples: Float32Array, sampleRate: number, channels: number, generation?: number): boolean;
	pushEncodedVideo(data: Uint8Array, meta: FluxerVoiceEncodedVideoMeta): void;
	onEvent(listener: (event: unknown) => void): void;
	shutdown(): void;
}

export interface FluxerVoiceHostTransferredPort {
	close(): void;
}

export interface FluxerVoiceHostPort {
	postMessage(message: unknown): void;
	onMessage(listener: (data: unknown, ports: ReadonlyArray<FluxerVoiceHostTransferredPort>) => void): void;
	onClose(listener: () => void): void;
	start(): void;
	close(): void;
}

type FluxerVoiceMicrophoneAccessStatus = 'not-determined' | 'granted' | 'denied' | 'restricted' | 'unknown';

export interface FluxerVoiceMicrophoneAccess {
	status(): FluxerVoiceMicrophoneAccessStatus;
	ask(): Promise<boolean>;
}

export interface FluxerVoiceHostSessionDependencies {
	readonly port: FluxerVoiceHostPort;
	readonly parentWindow: string;
	readonly requestPreviewEndpoint: () => void;
	readonly toMain: (surface: unknown) => void;
	readonly discardRemotePreviewHandle: (endpoint: string, ntHandle: number) => void;
	readonly restoreTokens: FluxerVoiceRestoreTokens;
	readonly reportRestoreToken: (selection: FluxerVoicePortalSelection, token: string | null) => void;
	readonly loadEngine: () => FluxerVoiceHostEngine;
	readonly hostStart: FluxerVoiceHostStart;
	readonly cachedCapabilities: FluxerVoiceNativeCapabilities | null;
	readonly microphoneAccess: FluxerVoiceMicrophoneAccess | null;
	readonly exit: (code: number) => void;
	readonly log: (message: string, detail?: unknown) => void;
}

export function toFluxerVoiceHostEngine(value: unknown): FluxerVoiceHostEngine {
	if (typeof value !== 'object' || value === null) {
		throw new TypeError('The fluxer-voice addon did not construct an engine object');
	}
	const engine = value as Record<FluxerVoiceHostEngineMethod, unknown>;
	const missing = FLUXER_VOICE_HOST_ENGINE_METHODS.filter((method) => typeof engine[method] !== 'function');
	if (missing.length > 0) {
		throw new TypeError(`The fluxer-voice addon has no host surface: missing ${missing.join(', ')}`);
	}
	const call = (method: FluxerVoiceHostEngineMethod, ...args: Array<unknown>): unknown =>
		(engine[method] as (this: unknown, ...args: Array<unknown>) => unknown).call(value, ...args);
	return {
		getCapabilities: () => call('getCapabilities'),
		command: (command) => {
			call('command', command);
		},
		pushScreenAudioPcm: (samples, sampleRate, channels, generation) =>
			(generation === undefined
				? call('pushScreenAudioPcm', samples, sampleRate, channels)
				: call('pushScreenAudioPcm', samples, sampleRate, channels, generation)) === true,
		pushEncodedVideo: (data, meta) => {
			call('pushEncodedVideo', data, meta);
		},
		onEvent: (listener) => {
			call('onEvent', listener);
		},
		shutdown: () => {
			call('shutdown');
		},
	};
}

function commandKind(data: unknown): string | null {
	if (typeof data !== 'object' || data === null) {
		return null;
	}
	const kind = (data as {kind?: unknown}).kind;
	return typeof kind === 'string' && kind.length > 0 ? kind : null;
}

function commandGeneration(data: unknown): number | null {
	const generation = (data as {generation?: unknown}).generation;
	return typeof generation === 'number' && Number.isInteger(generation) ? generation : null;
}

export class FluxerVoiceHostSession {
	private readonly deps: FluxerVoiceHostSessionDependencies;
	private engine: FluxerVoiceHostEngine | null = null;
	private started = false;
	private closed = false;
	private heldMicrophone: Array<HeldCommand> | null = null;
	private microphoneRequest: Promise<void> | null = null;
	private screenAudioRefusalLogged = false;
	private previewEndpointAsked = false;
	private previewEndpoint: string | null = null;
	private readonly restoreTokens: Map<FluxerVoicePortalSelection, string>;

	constructor(deps: FluxerVoiceHostSessionDependencies) {
		this.deps = deps;
		this.restoreTokens = new Map(Object.entries(deps.restoreTokens) as Array<[FluxerVoicePortalSelection, string]>);
	}

	start(): void {
		if (this.started) {
			throw new Error('A voice host session starts once');
		}
		this.started = true;
		this.deps.port.onClose(() => this.close());
		let engine: FluxerVoiceHostEngine;
		try {
			engine = this.deps.loadEngine();
		} catch (error) {
			this.fail(FluxerVoiceHostFailureStage.LOAD, errorMessage(error));
			return;
		}
		let capabilities: FluxerVoiceNativeCapabilities | null;
		try {
			capabilities = parseFluxerVoiceNativeCapabilities(engine.getCapabilities());
		} catch (error) {
			this.shutdownEngine(engine);
			this.fail(FluxerVoiceHostFailureStage.CAPABILITIES, errorMessage(error));
			return;
		}
		if (capabilities === null) {
			this.shutdownEngine(engine);
			this.fail(FluxerVoiceHostFailureStage.CAPABILITIES, 'The addon does not report the native engine');
			return;
		}
		this.engine = engine;
		engine.onEvent((event) => {
			if (this.closed) {
				if (commandKind(event) === FLUXER_VOICE_PREVIEW_SURFACE_EXPORTED_KIND) {
					this.discardPreviewSurface(event);
				}
				return;
			}
			if (commandKind(event) === FLUXER_VOICE_PREVIEW_SURFACE_EXPORTED_KIND) {
				this.exportPreviewSurface(event);
				return;
			}
			if (commandKind(event) === FLUXER_VOICE_SCREEN_RESTORE_TOKEN_KIND) {
				this.takeRestoreToken(event);
				return;
			}
			this.deps.port.postMessage(event);
		});
		this.deps.port.onMessage((data, ports) => this.handleCommand(data, ports));
		this.post({
			kind: FluxerVoiceHostMessageKind.READY,
			capabilities: {
				...fluxerVoiceCapabilitiesWithCachedHardware(capabilities, this.deps.cachedCapabilities),
				hostStart: this.deps.hostStart,
			},
		});
		this.deps.port.start();
	}

	close(): void {
		if (this.closed) {
			return;
		}
		this.closed = true;
		this.heldMicrophone = null;
		const engine = this.engine;
		this.engine = null;
		if (engine !== null) {
			this.shutdownEngine(engine);
		}
		this.deps.port.close();
		this.deps.exit(FluxerVoiceHostExitCode.CLEAN);
	}

	setPreviewEndpoint(endpoint: string): void {
		if (!this.closed && endpoint.length > 0) {
			this.previewEndpoint = endpoint;
			this.forward(SET_SCREEN_PREVIEW_ENDPOINT_KIND, {kind: SET_SCREEN_PREVIEW_ENDPOINT_KIND, endpoint});
		}
	}

	refusePreviewSurface(slot: number): void {
		if (!this.closed) {
			this.forward(REFUSE_SCREEN_PREVIEW_SURFACE_KIND, {kind: REFUSE_SCREEN_PREVIEW_SURFACE_KIND, slot});
		}
	}

	setRestoreToken(selection: FluxerVoicePortalSelection, token: string | null): void {
		if (token === null) {
			this.restoreTokens.delete(selection);
		} else {
			this.restoreTokens.set(selection, token);
		}
	}

	pushScreenAudioPcm(samples: unknown, sampleRate: unknown, channels: unknown): void {
		const engine = this.engine;
		if (this.closed || engine === null) {
			return;
		}
		let accepted = false;
		let failure: string | null = null;
		if (samples instanceof Float32Array && typeof sampleRate === 'number' && typeof channels === 'number') {
			try {
				accepted = engine.pushScreenAudioPcm(samples, sampleRate, channels);
			} catch (error) {
				failure = errorMessage(error);
			}
		} else {
			failure = 'A screen audio frame is Float32 samples with a numeric rate and channel count';
		}
		if (accepted || this.screenAudioRefusalLogged) {
			return;
		}
		this.screenAudioRefusalLogged = true;
		this.deps.log('The native engine refused screen audio from main', {failure, sampleRate, channels});
	}

	private takeRestoreToken(event: unknown): void {
		const {sourceId, restoreToken} = event as {sourceId?: unknown; restoreToken?: unknown};
		const selection = readFluxerVoicePortalSelection(sourceId);
		if (selection === null) {
			return;
		}
		const token = readFluxerVoiceRestoreToken(restoreToken);
		this.setRestoreToken(selection, token);
		try {
			this.deps.reportRestoreToken(selection, token);
		} catch (error) {
			this.deps.log('The voice host could not hand a portal restore token to main', errorMessage(error));
		}
	}

	private askPreviewEndpoint(): void {
		if (this.previewEndpointAsked) {
			return;
		}
		this.previewEndpointAsked = true;
		try {
			this.deps.requestPreviewEndpoint();
		} catch (error) {
			this.deps.log('The voice host could not ask main for a preview endpoint', errorMessage(error));
		}
	}

	private exportPreviewSurface(event: unknown): void {
		try {
			this.deps.toMain(event);
		} catch (error) {
			this.deps.log('The voice host could not hand a preview surface to main', errorMessage(error));
			this.discardPreviewSurface(event);
			const slot = (event as {slot?: unknown}).slot;
			if (typeof slot === 'number') {
				this.refusePreviewSurface(slot);
			}
		}
	}

	private discardPreviewSurface(event: unknown): void {
		const ntHandle = (event as {ntHandle?: unknown}).ntHandle;
		const endpoint = this.previewEndpoint;
		if (endpoint === null || typeof ntHandle !== 'number') {
			return;
		}
		try {
			this.deps.discardRemotePreviewHandle(endpoint, ntHandle);
		} catch (error) {
			this.deps.log('The voice host could not close a preview handle it gave main', errorMessage(error));
		}
	}

	private fail(stage: FluxerVoiceHostFailureStage, message: string): void {
		this.deps.log('The voice host could not start the native engine', {stage, message});
		this.closed = true;
		this.post({kind: FluxerVoiceHostMessageKind.FAILED, stage, message});
		this.deps.port.close();
		this.deps.exit(FluxerVoiceHostExitCode.LOAD_FAILED);
	}

	private shutdownEngine(engine: FluxerVoiceHostEngine): void {
		try {
			engine.shutdown();
		} catch (error) {
			this.deps.log('The native engine failed to shut down', errorMessage(error));
		}
	}

	private post(message: FluxerVoiceHostMessage): void {
		this.deps.port.postMessage(message);
	}

	private reject(kind: string | null, reason: FluxerVoiceCommandRejection, message: string): void {
		this.post({kind: FluxerVoiceHostMessageKind.COMMAND_REJECTED, commandKind: kind, reason, message});
	}

	private handleCommand(data: unknown, ports: ReadonlyArray<FluxerVoiceHostTransferredPort>): void {
		if (this.closed) {
			for (const port of ports) {
				port.close();
			}
			return;
		}
		const kind = commandKind(data);
		if (ports.length > 0) {
			for (const port of ports) {
				port.close();
			}
			this.reject(kind, FluxerVoiceCommandRejection.TRANSFERRED_PORT, 'The native engine takes no transferred ports');
			return;
		}
		if (kind === null) {
			this.reject(null, FluxerVoiceCommandRejection.MALFORMED, 'A command is an object with a string kind');
			return;
		}
		if (kind === FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND) {
			this.pushEncodedVideo(data);
			return;
		}
		if (kind === FLUXER_VOICE_PUSH_SCREEN_AUDIO_PCM_KIND) {
			this.pushRendererScreenAudio(data);
			return;
		}
		if (kind === SET_SCREEN_PREVIEW_ENDPOINT_KIND) {
			this.reject(kind, FluxerVoiceCommandRejection.MALFORMED, 'The voice host sets the preview endpoint itself');
			return;
		}
		if (kind === START_SCREEN_NATIVE_KIND) {
			this.askPreviewEndpoint();
			this.forward(kind, this.screenStart(data));
			return;
		}
		if (MICROPHONE_OPEN_KINDS.has(kind) && this.deps.microphoneAccess !== null) {
			this.gateMicrophone(this.deps.microphoneAccess, kind, data);
			return;
		}
		if (this.heldMicrophone !== null) {
			const closes = MICROPHONE_CLOSES.get(kind);
			if (closes !== undefined) {
				this.closeHeldMicrophone(this.heldMicrophone, closes);
			} else if (MICROPHONE_SCOPED_KINDS.has(kind)) {
				this.heldMicrophone.push({kind, data});
				return;
			}
		}
		this.forward(kind, data);
	}

	private pushEncodedVideo(data: unknown): void {
		const engine = this.engine;
		if (engine === null) {
			return;
		}
		const push = parseFluxerVoicePushEncodedVideo(data);
		if (push === null) {
			this.reject(
				FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND,
				FluxerVoiceCommandRejection.MALFORMED,
				'An encoded video unit has bytes and its frame metadata',
			);
			return;
		}
		try {
			engine.pushEncodedVideo(push.data, push.meta);
		} catch (error) {
			this.reject(FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND, FluxerVoiceCommandRejection.ENGINE_THREW, errorMessage(error));
		}
	}

	private pushRendererScreenAudio(data: unknown): void {
		const engine = this.engine;
		if (engine === null) {
			return;
		}
		const push = parseFluxerVoicePushScreenAudioPcm(data);
		if (push === null) {
			this.reject(
				FLUXER_VOICE_PUSH_SCREEN_AUDIO_PCM_KIND,
				FluxerVoiceCommandRejection.MALFORMED,
				'A screen audio chunk is 48 kHz Float32 samples of one or two channels for a positive generation',
			);
			return;
		}
		try {
			engine.pushScreenAudioPcm(push.samples, push.sampleRate, push.channels, push.generation);
		} catch (error) {
			this.reject(
				FLUXER_VOICE_PUSH_SCREEN_AUDIO_PCM_KIND,
				FluxerVoiceCommandRejection.ENGINE_THREW,
				errorMessage(error),
			);
		}
	}

	private screenStart(data: unknown): unknown {
		const command: Record<string, unknown> = Object.fromEntries(
			Object.entries(data as object).filter(([key]) => key !== 'parentWindow' && key !== 'restoreToken'),
		);
		if (this.deps.parentWindow.length > 0) {
			command.parentWindow = this.deps.parentWindow;
		}
		const selection = readFluxerVoicePortalSelection(command.sourceId);
		const restoreToken = selection === null ? undefined : this.restoreTokens.get(selection);
		if (restoreToken !== undefined) {
			command.restoreToken = restoreToken;
		}
		return command;
	}

	private closeHeldMicrophone(held: ReadonlyArray<HeldCommand>, closes: ReadonlySet<string>): void {
		const kept = held.filter((command) => !closes.has(command.kind));
		if (kept.some((command) => MICROPHONE_OPEN_KINDS.has(command.kind))) {
			this.heldMicrophone = kept;
			return;
		}
		this.heldMicrophone = null;
		for (const command of kept) {
			this.forward(command.kind, command.data);
		}
	}

	private forward(kind: string, data: unknown): void {
		const engine = this.engine;
		if (engine === null) {
			return;
		}
		try {
			engine.command(data);
		} catch (error) {
			this.reject(kind, FluxerVoiceCommandRejection.ENGINE_THREW, errorMessage(error));
		}
	}

	private denyMicrophone(status: FluxerVoiceMicrophoneDenial, kind: string, data: unknown): void {
		this.post({
			kind: FluxerVoiceHostMessageKind.PERMISSION_DENIED,
			media: 'microphone',
			status,
			generation: commandGeneration(data),
			commandKind: kind,
		});
	}

	private gateMicrophone(access: FluxerVoiceMicrophoneAccess, kind: string, data: unknown): void {
		if (this.heldMicrophone !== null) {
			this.heldMicrophone = this.heldMicrophone.filter((command) => command.kind !== kind);
			this.heldMicrophone.push({kind, data});
			return;
		}
		const status = access.status();
		switch (status) {
			case 'granted':
			case 'unknown':
				this.forward(kind, data);
				return;
			case 'denied':
			case 'restricted':
				this.denyMicrophone(status, kind, data);
				return;
			case 'not-determined':
				this.heldMicrophone = [{kind, data}];
				this.microphoneRequest ??= this.askMicrophone(access);
				return;
		}
	}

	private async askMicrophone(access: FluxerVoiceMicrophoneAccess): Promise<void> {
		let granted = false;
		try {
			granted = await access.ask();
		} catch (error) {
			this.deps.log('The microphone permission prompt failed', errorMessage(error));
		}
		this.microphoneRequest = null;
		const held = this.heldMicrophone;
		this.heldMicrophone = null;
		if (this.closed || held === null) {
			return;
		}
		for (const command of held) {
			if (MICROPHONE_OPEN_KINDS.has(command.kind) && !granted) {
				this.denyMicrophone('denied', command.kind, command.data);
			} else {
				this.forward(command.kind, command.data);
			}
		}
	}
}

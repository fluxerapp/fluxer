// SPDX-License-Identifier: AGPL-3.0-or-later

import {errorMessage} from '@electron/common/ErrorMessage';
import {
	type FluxerVoiceHostToMainMessage,
	type MainToFluxerVoiceHostMessage,
	readFluxerVoiceParentWindow,
	readFluxerVoicePreviewEndpoint,
	readFluxerVoicePreviewSlot,
	readFluxerVoiceRestoreTokens,
	readFluxerVoiceRestoreTokenUpdate,
} from '@electron/voice-host/FluxerVoiceHostProtocol';
import {
	type FluxerVoiceHostEngine,
	type FluxerVoiceHostPort,
	FluxerVoiceHostSession,
	type FluxerVoiceHostTransferredPort,
	type FluxerVoiceMicrophoneAccess,
} from '@electron/voice-host/FluxerVoiceHostSession';
import {
	FluxerVoiceHostExitCode,
	FluxerVoiceHostStart,
	parseFluxerVoiceNativeCapabilities,
} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';

interface FluxerVoiceHostParentEvent<Port extends FluxerVoiceHostTransferredPort> {
	readonly data: unknown;
	readonly ports: ReadonlyArray<Port>;
}

export interface FluxerVoiceHostParentPort<Port extends FluxerVoiceHostTransferredPort> {
	on(event: 'message', listener: (event: FluxerVoiceHostParentEvent<Port>) => void): unknown;
	postMessage(message: FluxerVoiceHostToMainMessage): void;
}

export interface FluxerVoiceHostParentDependencies<Port extends FluxerVoiceHostTransferredPort> {
	readonly adaptPort: (port: Port) => FluxerVoiceHostPort;
	readonly loadEngine: () => FluxerVoiceHostEngine;
	readonly discardRemotePreviewHandle: (endpoint: string, ntHandle: number) => void;
	readonly microphoneAccess: FluxerVoiceMicrophoneAccess | null;
	readonly exit: (code: number) => void;
	readonly log: (message: string, detail?: unknown) => void;
}

type PreloadedEngine =
	| {readonly ok: true; readonly engine: FluxerVoiceHostEngine}
	| {readonly ok: false; readonly error: unknown};

function preloadEngine<Port extends FluxerVoiceHostTransferredPort>(
	deps: FluxerVoiceHostParentDependencies<Port>,
): PreloadedEngine {
	let engine: FluxerVoiceHostEngine;
	try {
		engine = deps.loadEngine();
	} catch (error) {
		deps.log('The spare voice host could not load the native engine', errorMessage(error));
		return {ok: false, error};
	}
	try {
		engine.getCapabilities();
	} catch (error) {
		deps.log('The spare voice host could not read the native capabilities', errorMessage(error));
	}
	return {ok: true, engine};
}

function takePreloaded(preloaded: PreloadedEngine): FluxerVoiceHostEngine {
	if (!preloaded.ok) {
		throw preloaded.error;
	}
	return preloaded.engine;
}

export function serveFluxerVoiceHostParent<Port extends FluxerVoiceHostTransferredPort>(
	parent: FluxerVoiceHostParentPort<Port>,
	deps: FluxerVoiceHostParentDependencies<Port>,
): void {
	let session: FluxerVoiceHostSession | null = null;
	let preloaded: PreloadedEngine | null = null;
	let screenAudioPort: FluxerVoiceHostPort | null = null;
	const closeScreenAudioPort = (): void => {
		const port = screenAudioPort;
		screenAudioPort = null;
		port?.close();
	};
	parent.on('message', (event) => {
		const message = event.data as MainToFluxerVoiceHostMessage | null;
		if (message?.type === 'warm') {
			if (session === null && preloaded === null) {
				preloaded = preloadEngine(deps);
				parent.postMessage({type: 'warmed', ok: preloaded.ok});
			}
			return;
		}
		if (message?.type === 'attach') {
			const port = event.ports[0];
			if (session !== null || port === undefined || event.ports.length !== 1) {
				for (const extra of event.ports) {
					extra.close();
				}
				return;
			}
			const warm = preloaded;
			preloaded = null;
			session = new FluxerVoiceHostSession({
				port: deps.adaptPort(port),
				parentWindow: readFluxerVoiceParentWindow(message.parentWindow),
				requestPreviewEndpoint: () => parent.postMessage({type: 'previewEndpointRequest'}),
				toMain: (surface) => parent.postMessage({type: 'previewSurface', surface}),
				discardRemotePreviewHandle: deps.discardRemotePreviewHandle,
				restoreTokens: readFluxerVoiceRestoreTokens(message.restoreTokens),
				reportRestoreToken: (selection, token) => parent.postMessage({type: 'restoreToken', selection, token}),
				loadEngine: warm === null ? deps.loadEngine : () => takePreloaded(warm),
				hostStart: warm === null ? FluxerVoiceHostStart.COLD : FluxerVoiceHostStart.WARM,
				cachedCapabilities: parseFluxerVoiceNativeCapabilities(message.cachedCapabilities),
				microphoneAccess: deps.microphoneAccess,
				exit: deps.exit,
				log: deps.log,
			});
			session.start();
			return;
		}
		if (message?.type === 'previewEndpoint') {
			session?.setPreviewEndpoint(readFluxerVoicePreviewEndpoint(message.endpoint));
			return;
		}
		if (message?.type === 'previewSurfaceRefused') {
			const slot = readFluxerVoicePreviewSlot(message.slot);
			if (slot !== null) {
				session?.refusePreviewSurface(slot);
			}
			return;
		}
		if (message?.type === 'restoreToken') {
			const update = readFluxerVoiceRestoreTokenUpdate(message);
			if (update !== null) {
				session?.setRestoreToken(update.selection, update.token);
			}
			return;
		}
		if (message?.type === 'screenAudioPcm') {
			session?.pushScreenAudioPcm(message.samples, message.sampleRate, message.channels);
			return;
		}
		if (message?.type === 'screenAudioPort') {
			const port = event.ports[0];
			if (session === null || port === undefined || event.ports.length !== 1) {
				for (const extra of event.ports) {
					extra.close();
				}
				return;
			}
			closeScreenAudioPort();
			const adapted = deps.adaptPort(port);
			screenAudioPort = adapted;
			adapted.onMessage((data) => {
				const pcm = data as {type?: unknown; samples?: unknown; sampleRate?: unknown; channels?: unknown} | null;
				if (screenAudioPort !== adapted || pcm?.type !== 'screenAudioPcm') {
					return;
				}
				session?.pushScreenAudioPcm(pcm.samples, pcm.sampleRate, pcm.channels);
			});
			adapted.onClose(() => {
				if (screenAudioPort === adapted) {
					screenAudioPort = null;
				}
			});
			adapted.start();
			return;
		}
		if (message?.type === 'shutdown') {
			closeScreenAudioPort();
			if (session === null) {
				if (preloaded?.ok === true) {
					shutdownPreloaded(preloaded.engine, deps.log);
				}
				preloaded = null;
				deps.exit(FluxerVoiceHostExitCode.CLEAN);
				return;
			}
			session.close();
		}
	});
}

function shutdownPreloaded(engine: FluxerVoiceHostEngine, log: (message: string, detail?: unknown) => void): void {
	try {
		engine.shutdown();
	} catch (error) {
		log('The spare native engine failed to shut down', errorMessage(error));
	}
}

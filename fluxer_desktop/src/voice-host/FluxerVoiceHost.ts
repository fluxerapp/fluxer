// SPDX-License-Identifier: AGPL-3.0-or-later

import {serveFluxerVoiceHostParent} from '@electron/voice-host/FluxerVoiceHostParent';
import {
	type FluxerVoiceHostEngine,
	type FluxerVoiceHostPort,
	type FluxerVoiceMicrophoneAccess,
	toFluxerVoiceHostEngine,
} from '@electron/voice-host/FluxerVoiceHostSession';
import {FluxerVoiceHostExitCode} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';
import {type MessagePortMain, systemPreferences} from 'electron';

function loadEngine(): FluxerVoiceHostEngine {
	const addon = require('@fluxer/fluxer-voice') as {FluxerVoiceNative?: unknown; loadError?: unknown};
	if (addon.loadError instanceof Error) {
		throw addon.loadError;
	}
	if (typeof addon.FluxerVoiceNative !== 'function') {
		throw new TypeError('The fluxer-voice addon exports no FluxerVoiceNative class');
	}
	return toFluxerVoiceHostEngine(new (addon.FluxerVoiceNative as new () => unknown)());
}

function discardRemotePreviewHandle(endpoint: string, ntHandle: number): void {
	const addon = require('@fluxer/fluxer-voice') as {discardRemotePreviewHandle?: unknown};
	if (typeof addon.discardRemotePreviewHandle === 'function') {
		(addon.discardRemotePreviewHandle as (endpoint: string, ntHandle: number) => void)(endpoint, ntHandle);
	}
}

function adaptPort(port: MessagePortMain): FluxerVoiceHostPort {
	return {
		postMessage: (message) => port.postMessage(message),
		onMessage: (listener) => {
			port.on('message', (event) => listener(event.data, event.ports));
		},
		onClose: (listener) => {
			port.on('close', listener);
		},
		start: () => port.start(),
		close: () => port.close(),
	};
}

function microphoneAccess(): FluxerVoiceMicrophoneAccess | null {
	if (process.platform !== 'darwin') {
		return null;
	}
	return {
		status: () => systemPreferences.getMediaAccessStatus('microphone'),
		ask: () => systemPreferences.askForMediaAccess('microphone'),
	};
}

function exitSoon(code: number): void {
	setImmediate(() => process.exit(code));
}

function log(message: string, detail?: unknown): void {
	if (detail === undefined) {
		console.error(`[FluxerVoiceHost] ${message}`);
		return;
	}
	console.error(`[FluxerVoiceHost] ${message}`, detail);
}

serveFluxerVoiceHostParent(process.parentPort, {
	adaptPort,
	loadEngine,
	discardRemotePreviewHandle,
	microphoneAccess: microphoneAccess(),
	exit: exitSoon,
	log,
});

process.on('uncaughtException', (error) => {
	console.error('[FluxerVoiceHost] uncaught exception', error);
	process.exit(FluxerVoiceHostExitCode.UNCAUGHT);
});

process.on('unhandledRejection', (reason) => {
	console.error('[FluxerVoiceHost] unhandled rejection', reason);
});

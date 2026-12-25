// SPDX-License-Identifier: AGPL-3.0-or-later

import {type FluxerLoopbackAddon, serveFluxerLoopbackHost} from '@electron/loopback-host/FluxerLoopbackHostService';
import {FluxerVoiceHostExitCode} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';
import type {MessagePortMain} from 'electron';

function log(message: string, detail?: unknown): void {
	if (detail === undefined) {
		console.error(`[FluxerLoopbackHost] ${message}`);
		return;
	}
	console.error(`[FluxerLoopbackHost] ${message}`, detail);
}

serveFluxerLoopbackHost<MessagePortMain>(process.parentPort, {
	loadAddon: () => require('@fluxer/win-process-loopback') as FluxerLoopbackAddon,
	adaptPort: (port) => ({
		postMessage: (message) => port.postMessage(message),
		onClose: (listener) => {
			port.on('close', listener);
		},
		start: () => port.start(),
		close: () => port.close(),
	}),
	closePort: (port) => port.close(),
	exit: (code) => setImmediate(() => process.exit(code)),
	log,
});

process.on('uncaughtException', (error) => {
	console.error('[FluxerLoopbackHost] uncaught exception', error);
	process.exit(FluxerVoiceHostExitCode.UNCAUGHT);
});

process.on('unhandledRejection', (reason) => {
	console.error('[FluxerLoopbackHost] unhandled rejection', reason);
});

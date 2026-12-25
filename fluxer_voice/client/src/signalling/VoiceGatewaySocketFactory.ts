// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceClientLogger} from './VoiceClientLogger';
import {
	VOICE_GATEWAY_BACKOFF_MAX_MS,
	VOICE_GATEWAY_BACKOFF_MIN_MS,
	VOICE_GATEWAY_HEARTBEAT_MAX_RESUME_MS,
	VOICE_GATEWAY_HELLO_TIMEOUT_MS,
	VOICE_GATEWAY_MISSED_HEARTBEAT_LIMIT,
	VoiceGatewaySocket,
} from './VoiceGatewaySocket';
import type {MutableVoiceSocket, VoiceTimers} from './VoiceGatewaySocketContracts';
import {type VoiceTimerChannel, VoiceTimerClock} from './VoiceTimerClock';

export type VoiceGatewayFactory = (url: string) => VoiceGatewaySocket;

const windowTimers: VoiceTimers = {
	now: () => window.performance.now(),
	wallNow: () => Date.now(),
	setTimeout: (handler, delayMs) => window.setTimeout(handler, delayMs),
	clearTimeout: (handle) => window.clearTimeout(handle),
	setInterval: (handler, intervalMs) => window.setInterval(handler, intervalMs),
	clearInterval: (handle) => window.clearInterval(handle),
};

function createVoiceTimerWorker(): VoiceTimerChannel {
	return new Worker(
		new URL(/* webpackChunkName: "fluxer-voice-timer.worker" */ './VoiceTimerWorker.ts', import.meta.url),
		{type: 'module'},
	);
}

let browserTimers: VoiceTimerClock | null = null;

function sharedBrowserTimers(): VoiceTimerClock {
	if (browserTimers == null) {
		browserTimers = new VoiceTimerClock({
			createChannel: typeof Worker === 'function' ? createVoiceTimerWorker : null,
			fallback: windowTimers,
		});
	}
	return browserTimers;
}

function createBrowserSocket(url: string): MutableVoiceSocket {
	const webSocket = new WebSocket(url);
	webSocket.binaryType = 'arraybuffer';
	const socket: MutableVoiceSocket = {
		get readyState() {
			return webSocket.readyState;
		},
		send: (data) => webSocket.send(data),
		close: (code, reason) => webSocket.close(code, reason),
		onopen: null,
		onmessage: null,
		onerror: null,
		onclose: null,
	};
	webSocket.onopen = () => {
		const onopen = socket.onopen;
		if (onopen != null) {
			onopen();
		}
	};
	webSocket.onmessage = (event) => {
		const onmessage = socket.onmessage;
		if (onmessage != null) {
			onmessage({data: event.data});
		}
	};
	webSocket.onerror = () => {
		const onerror = socket.onerror;
		if (onerror != null) {
			onerror();
		}
	};
	webSocket.onclose = (event) => {
		const onclose = socket.onclose;
		if (onclose != null) {
			onclose({wasClean: event.wasClean, code: event.code, reason: event.reason});
		}
	};
	return socket;
}

export function createBrowserVoiceGatewayFactory(logger: VoiceClientLogger): VoiceGatewayFactory {
	return (url) =>
		new VoiceGatewaySocket({
			url,
			socketFactory: createBrowserSocket,
			timers: sharedBrowserTimers(),
			logger,
			jitterSource: Math.random,
			helloTimeoutMs: VOICE_GATEWAY_HELLO_TIMEOUT_MS,
			backoffMinMs: VOICE_GATEWAY_BACKOFF_MIN_MS,
			backoffMaxMs: VOICE_GATEWAY_BACKOFF_MAX_MS,
			heartbeatMaxResumeMs: VOICE_GATEWAY_HEARTBEAT_MAX_RESUME_MS,
			missedHeartbeatLimit: VOICE_GATEWAY_MISSED_HEARTBEAT_LIMIT,
		});
}

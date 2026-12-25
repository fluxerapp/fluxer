// SPDX-License-Identifier: AGPL-3.0-or-later

import {loadLibfluxvoiceCore} from './core/LibfluxvoiceCore';
import {workerAnimationFrames} from './DisplayFrameClock';
import {MediaPumpCommandDispatcher} from './MediaPumpCommandDispatcher';
import type {PumpCommand} from './MediaPumpProtocol';
import {browserWebMediaFactory, QUICMediaPump} from './MediaPumpWorker';
import {bindRemoteVideoWorker, type RemoteVideoWorkerStart} from './RemoteVideoWorker';
import {listenForWorkerFaults} from './WasmPanicReport';

const workerScope = globalThis as unknown as DedicatedWorkerGlobalScope;

const startRemoteVideoWorker: RemoteVideoWorkerStart = (receive, lost) =>
	bindRemoteVideoWorker(
		new Worker(
			new URL(/* webpackChunkName: "fluxer-voice-remote-video.worker" */ './remoteVideo.worker.ts', import.meta.url),
			{type: 'module'},
		),
		receive,
		lost,
	);

const pump = new QUICMediaPump({
	sink: {postMessage: (event, transfer) => workerScope.postMessage(event, transfer)},
	scheduler: {
		setTimeout: (callback, timeoutMs) => workerScope.setTimeout(callback, timeoutMs),
		clearTimeout: (timeout) => workerScope.clearTimeout(timeout),
	},
	animationFrames: workerAnimationFrames(workerScope),
	now: () => Math.round(performance.now() * 1_000),
	epochOffsetMicros: Math.round(performance.timeOrigin * 1_000),
	loadCore: loadLibfluxvoiceCore,
	loadDeepFilterArchive: async (url) => {
		const response = await fetch(url);
		if (!response.ok) {
			throw new Error(`DeepFilterNet model fetch failed with status ${response.status}`);
		}
		return new Uint8Array(await response.arrayBuffer());
	},
	media: browserWebMediaFactory(),
	startRemoteVideo: startRemoteVideoWorker,
});
const dispatcher = new MediaPumpCommandDispatcher(pump, workerScope);

workerScope.addEventListener('securitypolicyviolation', (event) => {
	if (
		'effectiveDirective' in event &&
		'blockedURI' in event &&
		'disposition' in event &&
		typeof event.effectiveDirective === 'string' &&
		typeof event.blockedURI === 'string' &&
		typeof event.disposition === 'string'
	) {
		pump.reportSecurityPolicyViolation(event.effectiveDirective, event.blockedURI, event.disposition);
	}
});

listenForWorkerFaults(workerScope, (error) => pump.reportFault(error));

workerScope.addEventListener('message', (event: MessageEvent<PumpCommand>) => {
	dispatcher.dispatch(event.data);
});

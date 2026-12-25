// SPDX-License-Identifier: AGPL-3.0-or-later

import {browserRemoteVideoDecoderFactory} from './RemoteVideoDecoding';
import {type RemoteVideoRequest, RemoteVideoWorkerHost} from './RemoteVideoWorker';

const workerScope = globalThis as unknown as DedicatedWorkerGlobalScope;

const host = new RemoteVideoWorkerHost({
	media: browserRemoteVideoDecoderFactory(),
	scheduler: {
		setTimeout: (callback, timeoutMs) => workerScope.setTimeout(callback, timeoutMs),
		clearTimeout: (timeout) => workerScope.clearTimeout(timeout),
	},
	now: () => Math.round(performance.now() * 1_000),
	epochOffsetMicros: Math.round(performance.timeOrigin * 1_000),
	reply: (reply) => workerScope.postMessage(reply),
	close: () => workerScope.close(),
});

workerScope.addEventListener('message', (event: MessageEvent<RemoteVideoRequest>) => {
	host.receive(event.data);
});

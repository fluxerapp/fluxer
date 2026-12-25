// SPDX-License-Identifier: AGPL-3.0-or-later

import {workerAnimationFrames} from './DisplayFrameClock';
import {type NativeVideoCommand, NativeVideoPump} from './NativeVideoPump';
import {platformPressureObserverFactory} from './ReceiveBudget';

const workerScope = globalThis as unknown as DedicatedWorkerGlobalScope;

const pump = new NativeVideoPump({
	post: (event, transfer) => workerScope.postMessage(event, transfer),
	scheduler: {
		setTimeout: (callback, timeoutMs) => workerScope.setTimeout(callback, timeoutMs),
		clearTimeout: (timeout) => workerScope.clearTimeout(timeout),
	},
	animationFrames: workerAnimationFrames(workerScope),
	now: () => Math.round(performance.now() * 1_000),
	pressureObserverFactory: platformPressureObserverFactory(workerScope),
	epochOffsetMicros: Math.round(performance.timeOrigin * 1_000),
	media: {
		createVideoEncoder: (init) => new VideoEncoder(init),
		isVideoEncoderConfigSupported: (config) => VideoEncoder.isConfigSupported(config),
		createVideoDecoder: (init) => new VideoDecoder(init),
		isVideoDecoderConfigSupported: (config) => VideoDecoder.isConfigSupported(config),
		createEncodedVideoChunk: (init) => new EncodedVideoChunk(init),
		createHoldCanvas: (width, height) => new OffscreenCanvas(width, height),
		createVideoFrame: (source, init) => new VideoFrame(source, init),
	},
});

workerScope.addEventListener('message', (event: MessageEvent<NativeVideoCommand>) => {
	pump.dispatch(event.data);
});

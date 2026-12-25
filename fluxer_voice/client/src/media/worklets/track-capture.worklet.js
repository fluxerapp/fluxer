// SPDX-License-Identifier: AGPL-3.0-or-later
const AUDIO_CAPTURE_WORKLET_MESSAGE_KIND = Object.freeze({
	ATTACH_DELIVERY: 'attachDelivery',
	ERROR: 'error',
	FRAME: 'frame',
	RECYCLE: 'recycle',
});
const CAPTURE_BACKLOG_SECONDS = 0.5;
const FREE_BUFFERS_MAX = 8;
const INPUT_CHANNEL_WINDOWS = new Map([
	['first', {first: 0, last: 0}],
	['second', {first: 1, last: 1}],
	['firstTwo', {first: 0, last: 1}],
]);

function channelSelection(selection) {
	if (selection == null || typeof selection !== 'object') {
		return null;
	}
	const window = INPUT_CHANNEL_WINDOWS.get(selection.inputChannels);
	const outputChannels = selection.outputChannels;
	if (window == null || (outputChannels !== 1 && outputChannels !== 2)) {
		return null;
	}
	return {first: window.first, last: window.last, outputChannels};
}

class FluxerQUICAudioCapture extends AudioWorkletProcessor {
	constructor(options) {
		super();
		const opts = options.processorOptions;
		let latencyFrames = 0;
		if (opts != null && Number.isSafeInteger(opts.latencyFrames) && opts.latencyFrames >= 0) {
			latencyFrames = opts.latencyFrames;
		}
		this.latencyFrames = latencyFrames;
		this.selection = channelSelection(opts?.selection);
		this.backlogFrames = Math.ceil(sampleRate * CAPTURE_BACKLOG_SECONDS);
		this.deliveryPort = null;
		this.freeBuffers = [];
		this.allocatedBuffers = 0;
		this.droppedFrames = 0;
		this.failed = false;
		this.port.onmessage = (event) => {
			const data = event.data;
			if (data == null || typeof data !== 'object') {
				return;
			}
			if (data.type === AUDIO_CAPTURE_WORKLET_MESSAGE_KIND.ATTACH_DELIVERY) {
				this.attachDeliveryPort(data.port);
				return;
			}
			this.handleRecycle(data);
		};
	}

	attachDeliveryPort(port) {
		if (port == null || this.deliveryPort != null) {
			this.fail('Polyfilled audio capture accepts one delivery port');
			return;
		}
		this.deliveryPort = port;
		this.freeBuffers = [];
		this.allocatedBuffers = 0;
		port.onmessage = (event) => {
			const data = event.data;
			if (data == null || typeof data !== 'object') {
				return;
			}
			this.handleRecycle(data);
		};
		port.start();
	}

	outputPort() {
		if (this.deliveryPort != null) {
			return this.deliveryPort;
		}
		return this.port;
	}

	handleRecycle(data) {
		if (data.type !== AUDIO_CAPTURE_WORKLET_MESSAGE_KIND.RECYCLE) {
			return;
		}
		if (!(data.buffer instanceof ArrayBuffer)) {
			return;
		}
		if (this.freeBuffers.length >= FREE_BUFFERS_MAX) {
			this.releaseBufferAllocation();
			return;
		}
		this.freeBuffers.push(data.buffer);
	}

	fail(message) {
		if (!this.failed) {
			this.failed = true;
			try {
				this.outputPort().postMessage({type: AUDIO_CAPTURE_WORKLET_MESSAGE_KIND.ERROR, message});
			} catch {}
		}
		return false;
	}

	releaseBufferAllocation() {
		if (this.allocatedBuffers <= 0) {
			return this.fail('Polyfilled audio capture buffer allocation count underflowed');
		}
		this.allocatedBuffers -= 1;
		return true;
	}

	recordDroppedFrames(frameCount) {
		if (!Number.isSafeInteger(frameCount)) {
			this.fail('Polyfilled audio capture received a non-integer dropped frame count');
			return;
		}
		if (frameCount <= 0) {
			this.fail('Polyfilled audio capture received a non-positive dropped frame count');
			return;
		}
		const remainingCapacity = Number.MAX_SAFE_INTEGER - this.droppedFrames;
		if (frameCount > remainingCapacity) {
			this.droppedFrames = Number.MAX_SAFE_INTEGER;
			return;
		}
		this.droppedFrames += frameCount;
	}

	takeBuffer(numberOfFrames, byteLength) {
		for (let attempt = 0; attempt < FREE_BUFFERS_MAX; attempt += 1) {
			if (this.freeBuffers.length === 0) {
				break;
			}
			const buffer = this.freeBuffers.pop();
			if (buffer == null) {
				this.fail('Polyfilled audio capture buffer pool length was inconsistent');
				return null;
			}
			if (buffer.byteLength === byteLength) {
				return buffer;
			}
			if (!this.releaseBufferAllocation()) {
				return null;
			}
		}
		if (this.freeBuffers.length > 0) {
			this.fail('Polyfilled audio capture buffer pool exceeded its capacity');
			return null;
		}
		if (this.allocatedBuffers * numberOfFrames >= this.backlogFrames) {
			return null;
		}
		this.allocatedBuffers += 1;
		return new ArrayBuffer(byteLength);
	}

	writeSelected(input, samples, numberOfFrames) {
		const selection = this.selection;
		const first = input.length === 1 ? input[0] : input[selection.first];
		const last = input.length === 1 ? input[0] : input[selection.last];
		if (selection.outputChannels === 2) {
			samples.set(first, 0);
			samples.set(last, numberOfFrames);
			return;
		}
		if (first === last) {
			samples.set(first, 0);
			return;
		}
		for (let index = 0; index < numberOfFrames; index += 1) {
			samples[index] = (first[index] + last[index]) * 0.5;
		}
	}

	process(inputs) {
		if (this.failed) {
			return false;
		}
		const input = inputs[0];
		if (input == null) {
			return true;
		}
		if (input.length === 0) {
			return true;
		}
		if (input[0].length === 0) {
			return true;
		}
		const numberOfChannels = input.length;
		const numberOfFrames = input[0].length;
		if (numberOfChannels > 32) {
			return this.fail('Polyfilled audio capture input exceeded its channel bound');
		}
		if (numberOfFrames > 8192) {
			return this.fail('Polyfilled audio capture input exceeded its frame bounds');
		}
		for (let channel = 1; channel < numberOfChannels; channel += 1) {
			if (input[channel].length !== numberOfFrames) {
				return this.fail('Polyfilled audio capture input channels had mismatched frame lengths');
			}
		}
		const outputChannels = this.selection == null ? numberOfChannels : this.selection.outputChannels;
		const buffer = this.takeBuffer(numberOfFrames, outputChannels * numberOfFrames * Float32Array.BYTES_PER_ELEMENT);
		if (buffer == null) {
			this.recordDroppedFrames(numberOfFrames);
			return true;
		}
		const samples = new Float32Array(buffer);
		if (this.selection == null) {
			for (let channel = 0; channel < numberOfChannels; channel += 1) {
				samples.set(input[channel], channel * numberOfFrames);
			}
		} else {
			this.writeSelected(input, samples, numberOfFrames);
		}
		const droppedFrames = this.droppedFrames;
		this.droppedFrames = 0;
		try {
			this.outputPort().postMessage(
				{
					type: AUDIO_CAPTURE_WORKLET_MESSAGE_KIND.FRAME,
					buffer,
					numberOfFrames,
					numberOfChannels: outputChannels,
					droppedFrames,
					sampleRate,
					stamp: currentFrame + this.latencyFrames,
				},
				[buffer],
			);
		} catch {
			this.freeBuffers.push(buffer);
			if (droppedFrames > 0) {
				this.recordDroppedFrames(droppedFrames);
			}
			this.recordDroppedFrames(numberOfFrames);
		}
		return true;
	}
}
registerProcessor('fluxer-quic-audio-capture', FluxerQUICAudioCapture);

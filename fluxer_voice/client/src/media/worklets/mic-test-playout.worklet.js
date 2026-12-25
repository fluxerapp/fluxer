// SPDX-License-Identifier: AGPL-3.0-or-later
const MIC_TEST_PLAYOUT_MESSAGE_KIND = Object.freeze({
	ACCEPTED: 'accepted',
	ATTACH_DELIVERY: 'attachDelivery',
	DETACH_DELIVERY: 'detachDelivery',
	PCM: 'pcm',
});
const MIC_TEST_PLAYOUT_CHANNELS_MAX = 2;

class FluxerMicTestPlayout extends AudioWorkletProcessor {
	constructor(options) {
		super();
		const processorOptions = options.processorOptions ?? {};
		this.channels = Math.min(MIC_TEST_PLAYOUT_CHANNELS_MAX, Math.max(1, processorOptions.channelCount | 0));
		this.capacity = Math.max(4_096, processorOptions.capacity | 0);
		this.primeFrames = Math.max(128, processorOptions.primeFrames | 0);
		this.step = Math.max(1, processorOptions.sourceSampleRate | 0) / sampleRate;
		this.planes = Array.from({length: this.channels}, () => new Float32Array(this.capacity));
		this.write = 0;
		this.read = 0;
		this.position = 0;
		this.primed = false;
		this.accepted = 0;
		this.deliveryPort = null;
		this.port.onmessage = (event) => {
			const data = event.data;
			if (data == null || typeof data !== 'object') {
				return;
			}
			if (data.type === MIC_TEST_PLAYOUT_MESSAGE_KIND.ATTACH_DELIVERY) {
				this.attachDeliveryPort(data.port);
			} else if (data.type === MIC_TEST_PLAYOUT_MESSAGE_KIND.DETACH_DELIVERY) {
				this.detachDeliveryPort();
			}
		};
	}

	attachDeliveryPort(port) {
		this.detachDeliveryPort();
		if (port == null) {
			return;
		}
		this.deliveryPort = port;
		port.onmessage = (event) => this.handleDelivery(event.data);
		port.start();
	}

	detachDeliveryPort() {
		const port = this.deliveryPort;
		this.deliveryPort = null;
		this.write = 0;
		this.read = 0;
		this.position = 0;
		this.primed = false;
		this.accepted = 0;
		if (port != null) {
			port.onmessage = null;
			port.close();
		}
	}

	buffered() {
		return this.write - this.read;
	}

	handleDelivery(data) {
		if (data == null || typeof data !== 'object' || data.type !== MIC_TEST_PLAYOUT_MESSAGE_KIND.PCM) {
			return;
		}
		this.accepted += 1;
		const channels = Array.isArray(data.channels) ? data.channels : [];
		const first = channels[0];
		if (!(first instanceof Float32Array) || first.length === 0) {
			return;
		}
		const frames = Math.min(first.length, this.capacity);
		const overflow = this.buffered() + frames - this.capacity;
		if (overflow > 0) {
			this.read += overflow;
			this.position = 0;
		}
		for (let channel = 0; channel < this.channels; channel += 1) {
			const source = channels[Math.min(channel, channels.length - 1)];
			const plane = this.planes[channel];
			for (let index = 0; index < frames; index += 1) {
				plane[(this.write + index) % this.capacity] = source instanceof Float32Array ? (source[index] ?? 0) : 0;
			}
		}
		this.write += frames;
	}

	sample(channel, offset) {
		return this.planes[channel][(this.read + offset) % this.capacity];
	}

	process(_inputs, outputs) {
		const output = outputs[0];
		if (output == null || output.length === 0) {
			return true;
		}
		const frames = output[0].length;
		if (!this.primed && this.buffered() >= this.primeFrames) {
			this.primed = true;
		}
		const needed = Math.ceil(this.position + frames * this.step) + 1;
		if (!this.primed || this.buffered() < needed) {
			this.primed = false;
			this.position = 0;
			for (const plane of output) {
				plane.fill(0);
			}
			this.flushAccepted();
			return true;
		}
		for (let index = 0; index < frames; index += 1) {
			const at = this.position + index * this.step;
			const whole = Math.floor(at);
			const fraction = at - whole;
			for (let channel = 0; channel < output.length; channel += 1) {
				const source = Math.min(channel, this.channels - 1);
				const left = this.sample(source, whole);
				const right = this.sample(source, whole + 1);
				output[channel][index] = left + (right - left) * fraction;
			}
		}
		const end = this.position + frames * this.step;
		const consumed = Math.floor(end);
		this.read += consumed;
		this.position = end - consumed;
		this.flushAccepted();
		return true;
	}

	flushAccepted() {
		if (this.accepted === 0 || this.deliveryPort == null) {
			return;
		}
		this.deliveryPort.postMessage({type: MIC_TEST_PLAYOUT_MESSAGE_KIND.ACCEPTED, deliveries: this.accepted});
		this.accepted = 0;
	}
}

registerProcessor('fluxer-mic-test-playout', FluxerMicTestPlayout);

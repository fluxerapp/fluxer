// SPDX-License-Identifier: AGPL-3.0-or-later
const REFERENCE_TAP_MESSAGE_KIND = Object.freeze({
	ATTACH_DELIVERY: 'attachDelivery',
	DETACH: 'detach',
	ERROR: 'error',
	FRAME: 'frame',
	RECYCLE: 'recycle',
});
const REFERENCE_TAP_BUFFERS_MAX = 8;
const REFERENCE_TAP_FRAMES_PER_SECOND = 100;

class FluxerVoiceReferenceTap extends AudioWorkletProcessor {
	constructor() {
		super();
		this.frameLength = Math.max(1, Math.round(sampleRate / REFERENCE_TAP_FRAMES_PER_SECOND));
		this.deliveryPort = null;
		this.freeBuffers = [];
		this.allocatedBuffers = 0;
		this.pending = null;
		this.pendingView = null;
		this.pendingStamp = 0;
		this.pendingLength = 0;
		this.droppedFrames = 0;
		this.failed = false;
		this.detached = false;
		this.port.onmessage = (event) => {
			const data = event.data;
			if (data == null || typeof data !== 'object') {
				return;
			}
			if (data.type === REFERENCE_TAP_MESSAGE_KIND.ATTACH_DELIVERY) {
				this.attachDeliveryPort(data.port);
			} else if (data.type === REFERENCE_TAP_MESSAGE_KIND.DETACH) {
				this.detach();
			}
		};
	}

	detach() {
		this.detached = true;
		this.freeBuffers.length = 0;
		this.pending = null;
		this.pendingView = null;
		const port = this.deliveryPort;
		this.deliveryPort = null;
		if (port != null) {
			port.onmessage = null;
			port.close();
		}
		this.port.onmessage = null;
		this.port.close();
	}

	attachDeliveryPort(port) {
		if (port == null || this.deliveryPort != null) {
			this.fail('Reference tap accepts one delivery port');
			return;
		}
		this.deliveryPort = port;
		port.onmessage = (event) => this.handleRecycle(event.data);
		port.start();
	}

	handleRecycle(data) {
		if (data == null || typeof data !== 'object' || data.type !== REFERENCE_TAP_MESSAGE_KIND.RECYCLE) {
			return;
		}
		if (!(data.buffer instanceof ArrayBuffer) || data.buffer.byteLength !== this.frameLength * 4) {
			return;
		}
		if (this.freeBuffers.length < REFERENCE_TAP_BUFFERS_MAX) {
			this.freeBuffers.push(data.buffer);
		}
	}

	fail(message) {
		if (!this.failed) {
			this.failed = true;
			try {
				(this.deliveryPort ?? this.port).postMessage({type: REFERENCE_TAP_MESSAGE_KIND.ERROR, message});
			} catch {}
		}
		return false;
	}

	takeBuffer() {
		const recycled = this.freeBuffers.pop();
		if (recycled != null) {
			return recycled;
		}
		if (this.allocatedBuffers >= REFERENCE_TAP_BUFFERS_MAX) {
			return null;
		}
		this.allocatedBuffers += 1;
		return new ArrayBuffer(this.frameLength * 4);
	}

	flush() {
		const buffer = this.pending;
		this.pending = null;
		this.pendingView = null;
		const droppedFrames = this.droppedFrames;
		this.droppedFrames = 0;
		try {
			this.deliveryPort.postMessage(
				{
					type: REFERENCE_TAP_MESSAGE_KIND.FRAME,
					buffer,
					numberOfFrames: this.frameLength,
					numberOfChannels: 1,
					droppedFrames,
					sampleRate,
					stamp: this.pendingStamp,
				},
				[buffer],
			);
		} catch {
			this.freeBuffers.push(buffer);
			this.droppedFrames = droppedFrames + this.frameLength;
		}
	}

	process(inputs) {
		if (this.failed || this.detached) {
			return false;
		}
		const input = inputs[0]?.[0];
		if (this.deliveryPort == null || input == null || input.length === 0) {
			return true;
		}
		let offset = 0;
		while (offset < input.length) {
			if (this.pending == null) {
				const buffer = this.takeBuffer();
				if (buffer == null) {
					this.droppedFrames += input.length - offset;
					return true;
				}
				this.pending = buffer;
				this.pendingView = new Float32Array(buffer);
				this.pendingStamp = currentFrame + offset;
				this.pendingLength = 0;
			}
			const take = Math.min(this.frameLength - this.pendingLength, input.length - offset);
			this.pendingView.set(input.subarray(offset, offset + take), this.pendingLength);
			this.pendingLength += take;
			offset += take;
			if (this.pendingLength === this.frameLength) {
				this.flush();
			}
		}
		return true;
	}
}
registerProcessor('fluxer-voice-reference-tap', FluxerVoiceReferenceTap);

// SPDX-License-Identifier: AGPL-3.0-or-later
const VOICE_PLAYOUT_MESSAGE_KIND = Object.freeze({
	ADD: 'add',
	ATTACH_DELIVERY: 'attachDelivery',
	CLOCK: 'clock',
	CUT: 'cut',
	DETACH_DELIVERY: 'detachDelivery',
	EDGES: 'edges',
	FRAMES: 'frames',
	GAIN: 'gain',
	MINIMUM_DELAY: 'minimumDelay',
	MODULE: 'module',
	REFERENCE: 'reference',
	REFERENCE_FRAME: 'referenceFrame',
	REFERENCE_RECYCLE: 'referenceRecycle',
	REMOVE: 'remove',
	STATS: 'stats',
	STATS_REQUEST: 'statsRequest',
});
const PLAYOUT_RATE = 48_000;
const BLOCK_FRAMES = 480;
const QUANTA_PER_BLOCK = 3.75;
const FIFO_FRAMES = 4_096;
const STREAMS_MAX = 64;
const SILENT_AFTER_MICROS = 1_000_000;
const STATS_FIELDS = 13;
const EDGES_MAX = 128;
const COMPLEXITY = 4;
const OPUS_PAYLOAD_TYPE = 0x78;
const PACKET_BYTES_MAX = 1_500;
const VOICE_ACTIVITY_UNKNOWN = 2;
const QUANTUM_BUCKETS = 128;
const QUANTUM_BASE_MICROS = 10;
const QUANTUM_STEPS_PER_OCTAVE = 8;
const CLOCK_SLEW_PER_SECOND = 0.001;
const CLOCK_STEP_SECONDS = 0.05;
const REFERENCE_POOL_MAX = 4;

export class QuantumTimer {
	constructor() {
		this.counts = new Uint32Array(QUANTUM_BUCKETS);
		this.total = 0;
	}

	record(micros) {
		let bucket = 0;
		if (micros > QUANTUM_BASE_MICROS) {
			bucket = Math.min(
				QUANTUM_BUCKETS - 1,
				Math.ceil(Math.log2(micros / QUANTUM_BASE_MICROS) * QUANTUM_STEPS_PER_OCTAVE),
			);
		}
		this.counts[bucket] += 1;
		this.total += 1;
	}

	takeP99Ms() {
		if (this.total === 0) {
			return null;
		}
		const rank = Math.max(1, Math.ceil(0.99 * this.total));
		let seen = 0;
		let bucket = QUANTUM_BUCKETS - 1;
		for (let i = 0; i < QUANTUM_BUCKETS; i += 1) {
			seen += this.counts[i];
			if (seen >= rank) {
				bucket = i;
				break;
			}
		}
		this.counts.fill(0);
		this.total = 0;
		return (QUANTUM_BASE_MICROS * 2 ** (bucket / QUANTUM_STEPS_PER_OCTAVE)) / 1000;
	}
}

function quantumClock() {
	const performance = globalThis.performance;
	if (performance == null || typeof performance.now !== 'function') {
		return null;
	}
	return () => performance.now();
}

export function decodeAheadBudget(streams) {
	return Math.ceil(streams / QUANTA_PER_BLOCK);
}

export class StereoFifo {
	constructor(outputRate) {
		this.left = new Float32Array(FIFO_FRAMES);
		this.right = new Float32Array(FIFO_FRAMES);
		this.write = 0;
		this.read = 0;
		this.step = PLAYOUT_RATE / outputRate;
		this.position = 0;
	}

	get available() {
		return this.write - this.read;
	}

	sourceFramesFor(frames) {
		if (this.step === 1) {
			return frames;
		}
		return Math.ceil(this.position + frames * this.step) + 3;
	}

	push(interleaved) {
		for (let i = 0; i < BLOCK_FRAMES; i += 1) {
			const at = (this.write + i) % FIFO_FRAMES;
			this.left[at] = interleaved[i * 2];
			this.right[at] = interleaved[i * 2 + 1];
		}
		this.write += BLOCK_FRAMES;
	}

	sample(plane, index) {
		return plane[(((this.read + index) % FIFO_FRAMES) + FIFO_FRAMES) % FIFO_FRAMES];
	}

	readInto(left, right) {
		const frames = left.length;
		if (this.step === 1) {
			for (let i = 0; i < frames; i += 1) {
				const at = (this.read + i) % FIFO_FRAMES;
				left[i] = this.left[at];
				if (right !== null) {
					right[i] = this.right[at];
				}
			}
			this.read += frames;
			return;
		}
		for (let i = 0; i < frames; i += 1) {
			const whole = Math.floor(this.position);
			const t = this.position - whole;
			left[i] = this.hermite(this.left, whole, t);
			if (right !== null) {
				right[i] = this.hermite(this.right, whole, t);
			}
			this.position += this.step;
		}
		const consumed = Math.floor(this.position);
		this.read += consumed;
		this.position -= consumed;
	}

	hermite(plane, whole, t) {
		const y0 = this.sample(plane, whole - 1);
		const y1 = this.sample(plane, whole);
		const y2 = this.sample(plane, whole + 1);
		const y3 = this.sample(plane, whole + 2);
		const c1 = 0.5 * (y2 - y0);
		const c2 = y0 - 2.5 * y1 + 2 * y2 - 0.5 * y3;
		const c3 = 0.5 * (y3 - y0) + 1.5 * (y1 - y2);
		return ((c3 * t + c2) * t + c1) * t + y1;
	}
}

export class FluxerVoicePlayout extends AudioWorkletProcessor {
	constructor(options) {
		super();
		const opts = options?.processorOptions ?? {};
		this.capacity = Math.min(STREAMS_MAX, Math.max(1, opts.capacity ?? STREAMS_MAX));
		this.exports = null;
		this.host = 0;
		this.fifo = new StereoFifo(sampleRate);
		this.clockOffsetSeconds = 0;
		this.clockTargetSeconds = null;
		this.deliveryPort = null;
		this.fault = null;
		this.streams = new Map();
		this.reference = false;
		this.referencePool = [];
		this.packetPointer = 0;
		this.edgesPointer = 0;
		this.viewBuffer = null;
		this.packetView = null;
		this.edgeView = null;
		this.outPointer = 0;
		this.outView = null;
		this.quantumClock = quantumClock();
		this.quantumTimer = new QuantumTimer();
		this.port.onmessage = (event) => this.guard(() => this.handleControl(event.data));
	}

	guard(handle) {
		if (this.fault !== null) {
			return;
		}
		try {
			handle();
		} catch (error) {
			this.fault = error;
		}
	}

	handleControl(message) {
		if (message == null || typeof message !== 'object') {
			return;
		}
		switch (message.type) {
			case VOICE_PLAYOUT_MESSAGE_KIND.MODULE:
				this.instantiate(message.module);
				return;
			case VOICE_PLAYOUT_MESSAGE_KIND.CLOCK:
				if (Number.isFinite(message.offsetSeconds)) {
					this.setClockTarget(message.offsetSeconds);
				}
				return;
			case VOICE_PLAYOUT_MESSAGE_KIND.ATTACH_DELIVERY:
				this.attachDelivery(message.port);
				return;
			case VOICE_PLAYOUT_MESSAGE_KIND.DETACH_DELIVERY:
				this.detachDelivery();
				return;
		}
	}

	instantiate(module) {
		if (this.exports !== null || !(module instanceof WebAssembly.Module)) {
			return;
		}
		const instance = new WebAssembly.Instance(module, {});
		this.exports = instance.exports;
		this.host = this.exports.fluxplayout_new(this.capacity);
		this.packetPointer = this.exports.fluxplayout_packet(this.host);
		this.edgesPointer = this.exports.fluxplayout_edges(this.host);
	}

	memoryViews() {
		const buffer = this.exports.memory.buffer;
		if (buffer !== this.viewBuffer) {
			this.viewBuffer = buffer;
			this.packetView = new Uint8Array(buffer, this.packetPointer, PACKET_BYTES_MAX);
			this.edgeView = new Uint32Array(buffer, this.edgesPointer, EDGES_MAX * 2);
			this.outView = null;
		}
	}

	outBlock(pointer) {
		this.memoryViews();
		if (this.outView === null || pointer !== this.outPointer) {
			this.outPointer = pointer;
			this.outView = new Float32Array(this.viewBuffer, pointer, BLOCK_FRAMES * 2);
		}
		return this.outView;
	}

	attachDelivery(port) {
		this.detachDelivery();
		if (port == null) {
			return;
		}
		this.deliveryPort = port;
		port.onmessage = (event) => this.guard(() => this.handleDelivery(event.data));
	}

	detachDelivery() {
		const port = this.deliveryPort;
		if (port === null) {
			return;
		}
		this.deliveryPort = null;
		port.onmessage = null;
		port.close();
		for (const id of [...this.streams.keys()]) {
			this.removeStream(id);
		}
		this.reference = false;
	}

	setClockTarget(offsetSeconds) {
		if (this.clockTargetSeconds === null || Math.abs(offsetSeconds - this.clockOffsetSeconds) > CLOCK_STEP_SECONDS) {
			this.clockOffsetSeconds = offsetSeconds;
		}
		this.clockTargetSeconds = offsetSeconds;
	}

	slewClock(frames) {
		const target = this.clockTargetSeconds;
		if (target === null || target === this.clockOffsetSeconds) {
			return;
		}
		const step = (frames / sampleRate) * CLOCK_SLEW_PER_SECOND;
		const error = target - this.clockOffsetSeconds;
		this.clockOffsetSeconds = Math.abs(error) <= step ? target : this.clockOffsetSeconds + Math.sign(error) * step;
	}

	nowMicros() {
		return (currentTime + this.clockOffsetSeconds) * 1_000_000;
	}

	handleDelivery(message) {
		if (message == null || typeof message !== 'object') {
			return;
		}
		if (message.type === VOICE_PLAYOUT_MESSAGE_KIND.STATS_REQUEST) {
			this.postStats();
			return;
		}
		if (message.type === VOICE_PLAYOUT_MESSAGE_KIND.REFERENCE_RECYCLE) {
			this.recycleReference(message.samples);
			return;
		}
		if (this.host === 0) {
			return;
		}
		const exports = this.exports;
		switch (message.type) {
			case VOICE_PLAYOUT_MESSAGE_KIND.FRAMES:
				for (const frame of message.frames) {
					this.insert(frame);
				}
				return;
			case VOICE_PLAYOUT_MESSAGE_KIND.ADD:
				if (this.streams.size < this.capacity) {
					const music = message.music ? 1 : 0;
					if (exports.fluxplayout_add_stream(this.host, message.id, message.channels, music, COMPLEXITY) === 0) {
						this.streams.set(message.id, {live: true, lastArrival: this.nowMicros()});
					}
				}
				return;
			case VOICE_PLAYOUT_MESSAGE_KIND.REMOVE:
				this.removeStream(message.id);
				return;
			case VOICE_PLAYOUT_MESSAGE_KIND.GAIN:
				if (this.streams.has(message.id)) {
					exports.fluxplayout_set_gain(this.host, message.id, message.gain, message.pan);
				}
				return;
			case VOICE_PLAYOUT_MESSAGE_KIND.CUT:
				if (this.streams.has(message.id)) {
					exports.fluxplayout_set_cut(this.host, message.id, message.on === true ? 1 : 0);
				}
				return;
			case VOICE_PLAYOUT_MESSAGE_KIND.MINIMUM_DELAY:
				if (this.streams.has(message.id)) {
					exports.fluxplayout_set_minimum_delay(this.host, message.id, Math.max(0, Math.round(message.ms)));
				}
				return;
			case VOICE_PLAYOUT_MESSAGE_KIND.REFERENCE:
				this.reference = message.on === true;
				return;
		}
	}

	recycleReference(samples) {
		if (
			samples instanceof Float32Array &&
			samples.length === BLOCK_FRAMES &&
			this.referencePool.length < REFERENCE_POOL_MAX
		) {
			this.referencePool.push(samples);
		}
	}

	removeStream(id) {
		if (this.streams.delete(id) && this.host !== 0) {
			this.exports.fluxplayout_remove_stream(this.host, id);
		}
	}

	insert(frame) {
		const stream = this.streams.get(frame.id);
		const opus = frame.opus;
		if (stream === undefined || !(opus instanceof Uint8Array) || opus.length > PACKET_BYTES_MAX) {
			return;
		}
		const exports = this.exports;
		this.memoryViews();
		this.packetView.set(opus);
		exports.fluxplayout_insert(
			this.host,
			frame.id,
			OPUS_PAYLOAD_TYPE,
			frame.timestamp >>> 0,
			frame.marker ? 1 : 0,
			frame.voiceActivity === true ? 1 : frame.voiceActivity === false ? 0 : VOICE_ACTIVITY_UNKNOWN,
			opus.length,
			frame.arrival,
		);
		stream.lastArrival = frame.arrival;
		if (!stream.live) {
			stream.live = true;
			exports.fluxplayout_set_live(this.host, frame.id, 1);
		}
	}

	markSilentStreams(now) {
		for (const [id, stream] of this.streams) {
			if (stream.live && now - stream.lastArrival > SILENT_AFTER_MICROS) {
				stream.live = false;
				this.exports.fluxplayout_set_live(this.host, id, 0);
			}
		}
	}

	pullBlock() {
		const exports = this.exports;
		const now = this.nowMicros();
		this.markSilentStreams(now);
		const pointer = exports.fluxplayout_pull(this.host, now);
		const block = this.outBlock(pointer);
		this.fifo.push(block);
		if (this.reference && this.deliveryPort !== null) {
			const mono = this.referencePool.pop() ?? new Float32Array(BLOCK_FRAMES);
			for (let i = 0; i < BLOCK_FRAMES; i += 1) {
				mono[i] = (block[i * 2] + block[i * 2 + 1]) * 0.5;
			}
			this.deliveryPort.postMessage({type: VOICE_PLAYOUT_MESSAGE_KIND.REFERENCE_FRAME, samples: mono}, [mono.buffer]);
		}
		this.postEdges();
	}

	postEdges() {
		const exports = this.exports;
		const taken = exports.fluxplayout_take_edges(this.host);
		if (taken === 0) {
			return;
		}
		this.memoryViews();
		const edges = this.edgeView.slice(0, Math.min(taken, EDGES_MAX) * 2);
		this.port.postMessage({type: VOICE_PLAYOUT_MESSAGE_KIND.EDGES, edges});
	}

	postStats() {
		const quantumP99Ms = this.quantumTimer.takeP99Ms();
		const port = this.deliveryPort;
		if (port === null) {
			return;
		}
		const exports = this.exports;
		const rows = [];
		for (const id of this.streams.keys()) {
			const pointer = exports.fluxplayout_stats(this.host, id);
			if (pointer === 0) {
				continue;
			}
			rows.push({id, counters: Array.from(new Float64Array(exports.memory.buffer, pointer, STATS_FIELDS))});
		}
		port.postMessage({type: VOICE_PLAYOUT_MESSAGE_KIND.STATS, rows, sampleRateHz: PLAYOUT_RATE, quantumP99Ms});
	}

	process(_inputs, outputs) {
		if (this.fault !== null) {
			throw this.fault;
		}
		const output = outputs[0];
		if (output == null || output.length === 0) {
			return true;
		}
		const left = output[0];
		const right = output.length > 1 ? output[1] : null;
		if (this.host === 0) {
			left.fill(0);
			right?.fill(0);
			return true;
		}
		const clock = this.quantumClock;
		const started = clock === null ? 0 : clock();
		this.slewClock(left.length);
		const needed = this.fifo.sourceFramesFor(left.length);
		let pulled = false;
		while (this.fifo.available < needed) {
			this.pullBlock();
			pulled = true;
		}
		if (!pulled && this.streams.size > 0) {
			this.exports.fluxplayout_decode_ahead(this.host, decodeAheadBudget(this.streams.size));
		}
		this.fifo.readInto(left, right);
		for (let channel = 2; channel < output.length; channel += 1) {
			output[channel].fill(0);
		}
		if (clock !== null) {
			this.quantumTimer.record((clock() - started) * 1000);
		}
		return true;
	}
}

if (typeof globalThis.registerProcessor === 'function') {
	registerProcessor('fluxer-voice-playout', FluxerVoicePlayout);
}

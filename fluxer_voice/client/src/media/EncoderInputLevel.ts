// SPDX-License-Identifier: AGPL-3.0-or-later

export const AUDIO_LEVEL_SILENCE_DBOV = 127;
const ENCODER_INPUT_WINDOWS_MAX = 64;

interface EncoderInputWindow {
	readonly timestampUs: number;
	readonly sumSquares: number;
	readonly samples: number;
}

export function audioLevelDbov(sumSquares: number, samples: number): number {
	if (samples <= 0 || !(sumSquares > 0)) {
		return AUDIO_LEVEL_SILENCE_DBOV;
	}
	const dbov = -20 * Math.log10(Math.sqrt(sumSquares / samples));
	return Math.min(AUDIO_LEVEL_SILENCE_DBOV, Math.max(0, Math.round(dbov)));
}

function sumOfSquares(samples: ArrayLike<number>): number {
	let sum = 0;
	for (let index = 0; index < samples.length; index += 1) {
		const sample = samples[index] ?? 0;
		if (sample >= 1 || sample <= -1) {
			sum += 1;
		} else if (!Number.isNaN(sample)) {
			sum += sample * sample;
		}
	}
	return sum;
}

export class EncoderInputLevel {
	private readonly windows: Array<EncoderInputWindow> = [];
	private scratch = new Float32Array(0);

	recordAudioData(data: AudioData): void {
		let sum = 0;
		let samples = 0;
		for (let plane = 0; plane < data.numberOfChannels; plane += 1) {
			const length = data.allocationSize({planeIndex: plane, format: 'f32-planar'}) / Float32Array.BYTES_PER_ELEMENT;
			if (this.scratch.length < length) {
				this.scratch = new Float32Array(length);
			}
			const destination = this.scratch.subarray(0, length);
			data.copyTo(destination, {planeIndex: plane, format: 'f32-planar'});
			sum += sumOfSquares(destination);
			samples += length;
		}
		this.record(data.timestamp, sum, samples);
	}

	take(timestampUs: number, durationUs: number): number {
		const endUs = timestampUs + durationUs;
		let sum = 0;
		let samples = 0;
		while (this.windows.length > 0 && (this.windows[0]?.timestampUs ?? endUs) < endUs) {
			const window = this.windows.shift();
			if (window != null) {
				sum += window.sumSquares;
				samples += window.samples;
			}
		}
		return audioLevelDbov(sum, samples);
	}

	private record(timestampUs: number, sumSquares: number, samples: number): void {
		if (this.windows.length >= ENCODER_INPUT_WINDOWS_MAX) {
			this.windows.shift();
		}
		this.windows.push({timestampUs, sumSquares, samples});
	}
}

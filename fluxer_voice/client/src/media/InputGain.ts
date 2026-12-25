// SPDX-License-Identifier: AGPL-3.0-or-later

export const INPUT_GAIN_MAX = 4;
const INPUT_GAIN_LIMITER_THRESHOLD = 0.8912509;
const INPUT_GAIN_LIMITER_ATTACK_COEFFICIENT = 0;
const INPUT_GAIN_LIMITER_RELEASE_COEFFICIENT = 0.9995;

export function clampInputGain(gain: number): number {
	if (!Number.isFinite(gain)) {
		return 1;
	}
	return Math.max(0, Math.min(INPUT_GAIN_MAX, gain));
}

export class InputGainStage {
	private gain = 1;
	private limiterGain = 1;

	setGain(gain: number): void {
		this.gain = clampInputGain(gain);
	}

	currentGain(): number {
		return this.gain;
	}

	process(samples: Float32Array): void {
		const gain = this.gain;
		if (gain === 1) {
			this.limiterGain = 1;
			return;
		}
		if (gain === 0) {
			this.limiterGain = 1;
			samples.fill(0);
			return;
		}
		let limiterGain = this.limiterGain;
		for (let index = 0; index < samples.length; index += 1) {
			const boosted = samples[index] * gain;
			const magnitude = Math.abs(boosted);
			const target = magnitude > INPUT_GAIN_LIMITER_THRESHOLD ? INPUT_GAIN_LIMITER_THRESHOLD / magnitude : 1;
			const coefficient =
				target < limiterGain ? INPUT_GAIN_LIMITER_ATTACK_COEFFICIENT : INPUT_GAIN_LIMITER_RELEASE_COEFFICIENT;
			limiterGain = target + coefficient * (limiterGain - target);
			samples[index] = boosted * limiterGain;
		}
		this.limiterGain = limiterGain;
	}
}

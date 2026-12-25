// SPDX-License-Identifier: AGPL-3.0-or-later

import {CpuPressure} from './core/ClientCoreBinding';

export const PRESSURE_STEP_UP_HOLD_US = 10_000_000;
export const PRESSURE_STEPS_MAX = 2;
export const PRESSURE_SCREEN_FRAMERATES: ReadonlyArray<number> = [120, 60, 30];
export const PRESSURE_CAMERA_SHORT_EDGE_MIN = 180;

export function pressureSteps(pressure: CpuPressure): number {
	switch (pressure) {
		case CpuPressure.CRITICAL:
			return 2;
		case CpuPressure.SERIOUS:
			return 1;
		default:
			return 0;
	}
}

export function pressureUnderLoad(pressure: CpuPressure): boolean {
	return pressure !== CpuPressure.NOMINAL;
}

export function pressureScreenFramerate(framerate: number, steps: number): number {
	let capped = framerate;
	for (let step = 0; step < steps; step += 1) {
		const lower = PRESSURE_SCREEN_FRAMERATES.find((candidate) => candidate < capped);
		if (lower == null) {
			break;
		}
		capped = lower;
	}
	return capped;
}

export function pressureCameraScale(shortEdge: number, steps: number): number {
	if (steps <= 0 || shortEdge <= PRESSURE_CAMERA_SHORT_EDGE_MIN) {
		return 1;
	}
	return Math.max(2 ** -steps, PRESSURE_CAMERA_SHORT_EDGE_MIN / shortEdge);
}

export class VideoPressureStepDown {
	private pressureValue: CpuPressure = CpuPressure.NOMINAL;
	private stepsValue = 0;
	private lowerSinceUs: number | null = null;

	get pressure(): CpuPressure {
		return this.pressureValue;
	}

	get steps(): number {
		return this.stepsValue;
	}

	observe(pressure: CpuPressure, nowUs: number): boolean {
		this.pressureValue = pressure;
		return this.update(nowUs);
	}

	update(nowUs: number): boolean {
		const target = Math.min(PRESSURE_STEPS_MAX, pressureSteps(this.pressureValue));
		if (target > this.stepsValue) {
			this.stepsValue = target;
			this.lowerSinceUs = null;
			return true;
		}
		if (target === this.stepsValue) {
			this.lowerSinceUs = null;
			return false;
		}
		if (this.lowerSinceUs == null) {
			this.lowerSinceUs = nowUs;
			return false;
		}
		if (nowUs - this.lowerSinceUs < PRESSURE_STEP_UP_HOLD_US) {
			return false;
		}
		this.stepsValue -= 1;
		this.lowerSinceUs = this.stepsValue > target ? nowUs : null;
		return true;
	}
}

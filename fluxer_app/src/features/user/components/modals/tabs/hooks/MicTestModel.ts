// SPDX-License-Identifier: AGPL-3.0-or-later

export type MicTestEngine = 'livekit' | 'fluxerVoice';

export const MIC_TEST_MONITOR_DELAY_MS = 900;
const METER_FLOOR_DB = -60;
const PEAK_DECAY_PER_SECOND = 0.36;

export interface MicTestBrowserProcessing {
	readonly echoCancellation: boolean;
	readonly noiseSuppression: boolean;
	readonly autoGainControl: boolean;
}

export type MicTestAudioConstraints = MediaTrackConstraints & {voiceIsolation?: boolean};

export function micTestAudioConstraints(
	processing: MicTestBrowserProcessing,
	deviceId: string,
	exact: boolean,
	channelCount: ConstrainULong | null,
): MicTestAudioConstraints {
	return {
		echoCancellation: processing.echoCancellation,
		noiseSuppression: processing.noiseSuppression,
		autoGainControl: processing.autoGainControl,
		voiceIsolation: false,
		...(channelCount !== null ? {channelCount} : {}),
		...(deviceId === 'default' ? {} : {deviceId: exact ? {exact: deviceId} : {ideal: deviceId}}),
	};
}

export function micTestMeterLevel(rms: number): number {
	const db = 20 * Math.log10(Math.max(Number.isFinite(rms) ? rms : 0, 1e-10));
	return Math.max(0, Math.min(1, (db - METER_FLOOR_DB) / -METER_FLOOR_DB));
}

export function micTestPeakLevel(previous: number, level: number, elapsedMs: number): number {
	const decay = (PEAK_DECAY_PER_SECOND * Math.max(0, elapsedMs)) / 1000;
	return Math.max(level, Math.max(0, previous - decay));
}

export function micTestMonitorGain(playback: boolean, outputGain: number): number {
	if (!playback || !Number.isFinite(outputGain) || outputGain <= 0) return 0;
	return outputGain;
}

export type MicTestCaptureHold = () => () => void;

export class MicTestCallPause {
	private nextToken = 0;
	private readonly holders = new Set<number>();
	private release: (() => void) | null = null;

	get paused(): boolean {
		return this.release !== null;
	}

	pause(hold: MicTestCaptureHold | null): number {
		this.nextToken += 1;
		this.holders.add(this.nextToken);
		if (this.release === null && hold !== null) this.release = hold();
		return this.nextToken;
	}

	resume(token: number): boolean {
		if (!this.holders.delete(token) || this.holders.size > 0) return false;
		const release = this.release;
		this.release = null;
		release?.();
		return release !== null;
	}

	retarget(hold: MicTestCaptureHold | null): void {
		const release = this.release;
		this.release = null;
		release?.();
		if (hold !== null && this.holders.size > 0) this.release = hold();
	}
}

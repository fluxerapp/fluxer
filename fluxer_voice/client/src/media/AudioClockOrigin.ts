// SPDX-License-Identifier: AGPL-3.0-or-later

export interface AudioClockContext {
	readonly currentTime: number;
}

export interface AudioClockSource {
	now(): number;
}

const performanceClock: AudioClockSource = {now: () => performance.now()};

export function audioClockOffsetSeconds(
	context: AudioClockContext,
	clock: AudioClockSource = performanceClock,
): number {
	const offset = clock.now() / 1_000 - context.currentTime;
	return Number.isFinite(offset) ? Math.max(0, offset) : 0;
}

export function audioClockOffsetFrames(offsetSeconds: number, sampleRate: number): number {
	return Math.round(offsetSeconds * sampleRate);
}

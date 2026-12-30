// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {
	QUALITY_RECOVERY_HOLD_MS,
	selectVoiceConnectionQuality,
	type VoiceConnectionQuality,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {makeAutoObservable} from 'mobx';

const LATENCY_HISTORY_SAMPLES = 30;

export function readLiveVoiceConnectionQuality(): VoiceConnectionQuality | null {
	const engine = VoiceRuntime.engine;
	const latency = engine?.currentLatency ?? null;
	return selectVoiceConnectionQuality(
		latency !== null && latency > 0 ? latency : null,
		engine?.latencyHistory.slice(-LATENCY_HISTORY_SAMPLES) ?? [],
		engine?.fluxerVoiceStats?.lossPercent ?? null,
	);
}

export function voiceQualityHoldKey(attemptId: number, channelId: string): string {
	return `${attemptId}:${channelId}`;
}

interface HeldQuality {
	readonly key: string;
	readonly quality: VoiceConnectionQuality;
}

interface LostQuality {
	readonly key: string;
	readonly quality: VoiceConnectionQuality;
}

interface QualitySample {
	readonly at: number;
	readonly quality: VoiceConnectionQuality;
}

function worstOf(samples: ReadonlyArray<QualitySample>): VoiceConnectionQuality | null {
	let worst: VoiceConnectionQuality | null = null;
	for (const sample of samples) {
		if (worst === null || sample.quality.level <= worst.level) worst = sample.quality;
	}
	return worst;
}

class VoiceConnectionQualityHold {
	held: HeldQuality | null = null;
	lost: LostQuality | null = null;
	private key: string | null = null;
	private holders = 0;
	private samples: ReadonlyArray<QualitySample> = [];
	private timer: ReturnType<typeof setTimeout> | null = null;
	private lostTimer: ReturnType<typeof setTimeout> | null = null;

	constructor() {
		makeAutoObservable<VoiceConnectionQualityHold, 'key' | 'holders' | 'samples' | 'timer' | 'lostTimer'>(
			this,
			{key: false, holders: false, samples: false, timer: false, lostTimer: false},
			{autoBind: true},
		);
	}

	retain(key: string): () => void {
		if (this.key !== key) {
			this.clear();
			this.key = key;
			this.holders = 0;
		}
		this.holders += 1;
		return () => {
			if (this.key !== key) return;
			this.holders -= 1;
			if (this.holders > 0) return;
			this.clear();
			this.key = null;
		};
	}

	track(key: string, live: VoiceConnectionQuality | null): void {
		if (live === null || this.key !== key) return;
		this.clearLost();
		this.samples = [...this.samples, {at: performance.now(), quality: live}];
		this.settle(key);
	}

	markLost(key: string): void {
		if (this.key !== key || this.held?.key !== key || this.lost?.key === key) return;
		this.lost = {key, quality: {...this.held.quality, pingMs: null, lossPercent: null}};
		this.lostTimer = setTimeout(() => this.clear(), QUALITY_RECOVERY_HOLD_MS);
	}

	apply(key: string | null, live: VoiceConnectionQuality | null): VoiceConnectionQuality | null {
		if (key === null || live === null || this.held?.key !== key) return live;
		return this.held.quality.level < live.level ? this.held.quality : live;
	}

	withoutReading(key: string | null): VoiceConnectionQuality | null {
		return key !== null && this.lost?.key === key ? this.lost.quality : null;
	}

	clear(): void {
		this.clearTimer();
		this.clearLost();
		this.samples = [];
		this.held = null;
	}

	private settle(key: string): void {
		this.clearTimer();
		const windowStart = performance.now() - QUALITY_RECOVERY_HOLD_MS;
		let first = 0;
		while (first + 1 < this.samples.length && (this.samples[first + 1]?.at ?? 0) <= windowStart) first++;
		this.samples = this.samples.slice(first);
		const worst = worstOf(this.samples);
		if (worst === null) return;
		if (this.held?.key !== key || this.held.quality !== worst) this.held = {key, quality: worst};
		const next = this.samples[1];
		if (next === undefined) return;
		this.timer = setTimeout(
			() => this.settle(key),
			Math.max(0, next.at + QUALITY_RECOVERY_HOLD_MS - performance.now()),
		);
	}

	private clearLost(): void {
		if (this.lostTimer !== null) clearTimeout(this.lostTimer);
		this.lostTimer = null;
		this.lost = null;
	}

	private clearTimer(): void {
		if (this.timer !== null) clearTimeout(this.timer);
		this.timer = null;
	}
}

const voiceConnectionQualityHold = new VoiceConnectionQualityHold();

ResettableStates.register(voiceConnectionQualityHold, () => voiceConnectionQualityHold.clear());

export default voiceConnectionQualityHold;

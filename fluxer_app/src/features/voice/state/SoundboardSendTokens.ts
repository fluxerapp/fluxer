// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {SOUNDBOARD_SOUND_SEND_BURST, SOUNDBOARD_SOUND_SEND_REFILL_MS} from '@fluxer/constants/src/SoundboardConstants';
import {makeAutoObservable, observable} from 'mobx';

export interface SoundboardSendBucket {
	readonly tokens: number;
	readonly refillStartedAt: number;
	readonly nextTokenAt: number;
}

class SoundboardSendTokens {
	private readonly buckets = observable.map<string, SoundboardSendBucket>(undefined, {deep: false});
	private readonly refillTimers = new Map<string, ReturnType<typeof setTimeout>>();
	private readonly callBusyUntil = new Map<string, number>();
	private epoch = 0;

	constructor() {
		makeAutoObservable<this, 'refillTimers' | 'callBusyUntil' | 'epoch'>(
			this,
			{refillTimers: false, callBusyUntil: false, epoch: false},
			{autoBind: true},
		);
	}

	get(channelId: string): SoundboardSendBucket | null {
		return this.buckets.get(channelId) ?? null;
	}

	callBusyMs(channelId: string, now: number): number {
		const until = this.callBusyUntil.get(channelId);
		if (until === undefined) return 0;
		if (now < until) return until - now;
		this.callBusyUntil.delete(channelId);
		return 0;
	}

	take(channelId: string, now: number): number | null {
		const bucket = this.settle(channelId, now);
		if (bucket === null) {
			this.install(channelId, {
				tokens: SOUNDBOARD_SOUND_SEND_BURST - 1,
				refillStartedAt: now,
				nextTokenAt: now + SOUNDBOARD_SOUND_SEND_REFILL_MS,
			});
			return this.epoch;
		}
		if (bucket.tokens <= 0) return null;
		this.install(channelId, {...bucket, tokens: bucket.tokens - 1});
		return this.epoch;
	}

	refund(channelId: string, epoch: number, now: number): void {
		if (epoch !== this.epoch) return;
		const bucket = this.settle(channelId, now);
		if (bucket === null) return;
		if (bucket.tokens + 1 >= SOUNDBOARD_SOUND_SEND_BURST) {
			this.remove(channelId);
			return;
		}
		this.install(channelId, {...bucket, tokens: bucket.tokens + 1});
	}

	exhaust(channelId: string, epoch: number, now: number, durationMs: number): void {
		if (epoch !== this.epoch) return;
		const current = this.settle(channelId, now);
		const endsAt = now + durationMs;
		if (current !== null && current.tokens <= 0 && current.nextTokenAt >= endsAt) return;
		this.install(channelId, {tokens: 0, refillStartedAt: now, nextTokenAt: endsAt});
	}

	markCallBusy(channelId: string, epoch: number, now: number, durationMs: number): void {
		if (epoch !== this.epoch) return;
		this.callBusyUntil.set(channelId, now + durationMs);
	}

	reset(): void {
		for (const timer of this.refillTimers.values()) clearTimeout(timer);
		this.refillTimers.clear();
		this.buckets.clear();
		this.callBusyUntil.clear();
		this.epoch += 1;
	}

	private settle(channelId: string, now: number): SoundboardSendBucket | null {
		const bucket = this.buckets.get(channelId);
		if (bucket === undefined) return null;
		if (now < bucket.nextTokenAt) return bucket;
		const gained = 1 + Math.floor((now - bucket.nextTokenAt) / SOUNDBOARD_SOUND_SEND_REFILL_MS);
		if (bucket.tokens + gained >= SOUNDBOARD_SOUND_SEND_BURST) {
			this.remove(channelId);
			return null;
		}
		const nextTokenAt = bucket.nextTokenAt + gained * SOUNDBOARD_SOUND_SEND_REFILL_MS;
		const settled: SoundboardSendBucket = {
			tokens: bucket.tokens + gained,
			refillStartedAt: nextTokenAt - SOUNDBOARD_SOUND_SEND_REFILL_MS,
			nextTokenAt,
		};
		this.install(channelId, settled);
		return settled;
	}

	private install(channelId: string, bucket: SoundboardSendBucket): void {
		this.clearTimer(channelId);
		this.buckets.set(channelId, bucket);
		this.refillTimers.set(
			channelId,
			setTimeout(
				() => this.settle(channelId, Math.max(Date.now(), bucket.nextTokenAt)),
				Math.max(0, bucket.nextTokenAt - Date.now()),
			),
		);
	}

	private remove(channelId: string): void {
		this.clearTimer(channelId);
		this.buckets.delete(channelId);
	}

	private clearTimer(channelId: string): void {
		const timer = this.refillTimers.get(channelId);
		if (timer === undefined) return;
		clearTimeout(timer);
		this.refillTimers.delete(channelId);
	}
}

const soundboardSendTokens = new SoundboardSendTokens();
ResettableStates.register(soundboardSendTokens, soundboardSendTokens.reset);
export default soundboardSendTokens;

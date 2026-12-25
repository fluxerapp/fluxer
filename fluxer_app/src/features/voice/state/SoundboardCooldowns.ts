// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {makeAutoObservable, observable} from 'mobx';

const MS_PER_SECOND = 1000;

export interface SoundboardCooldown {
	readonly startedAt: number;
	readonly endsAt: number;
	readonly epoch: number;
}

export function soundboardSendRetryAfterMs(error: unknown): number | null {
	if (!(error instanceof HttpError) || error.status !== 429) return null;
	const body = error.body;
	if (typeof body === 'object' && body !== null) {
		const retryAfter = (body as Record<string, unknown>).retry_after;
		if (typeof retryAfter === 'number' && Number.isFinite(retryAfter) && retryAfter >= 0) {
			return retryAfter * MS_PER_SECOND;
		}
	}
	const header = Number(error.responseHeaders['retry-after']);
	return Number.isFinite(header) && header >= 0 ? header * MS_PER_SECOND : 0;
}

class SoundboardCooldowns {
	private readonly cooldowns = observable.map<string, SoundboardCooldown>(undefined, {deep: false});
	private readonly expiryTimers = new Map<string, ReturnType<typeof setTimeout>>();
	private epoch = 0;

	constructor() {
		makeAutoObservable<this, 'expiryTimers' | 'epoch'>(this, {expiryTimers: false, epoch: false}, {autoBind: true});
	}

	get(channelId: string): SoundboardCooldown | null {
		return this.cooldowns.get(channelId) ?? null;
	}

	isCoolingDown(channelId: string, now: number): boolean {
		const cooldown = this.cooldowns.get(channelId);
		return cooldown !== undefined && now < cooldown.endsAt;
	}

	start(channelId: string, now: number, durationMs: number): SoundboardCooldown {
		const cooldown: SoundboardCooldown = {startedAt: now, endsAt: now + durationMs, epoch: this.epoch};
		this.install(channelId, cooldown);
		return cooldown;
	}

	extend(channelId: string, previous: SoundboardCooldown, now: number, durationMs: number): void {
		if (previous.epoch !== this.epoch) return;
		const current = this.cooldowns.get(channelId);
		if (current !== undefined && current !== previous) return;
		const endsAt = now + durationMs;
		if (current !== undefined && endsAt <= current.endsAt) return;
		this.install(channelId, {startedAt: now, endsAt, epoch: this.epoch});
	}

	release(channelId: string, cooldown: SoundboardCooldown): void {
		if (this.cooldowns.get(channelId) !== cooldown) return;
		this.clearTimer(channelId);
		this.cooldowns.delete(channelId);
	}

	reset(): void {
		for (const timer of this.expiryTimers.values()) clearTimeout(timer);
		this.expiryTimers.clear();
		this.cooldowns.clear();
		this.epoch += 1;
	}

	private install(channelId: string, cooldown: SoundboardCooldown): void {
		this.clearTimer(channelId);
		this.cooldowns.set(channelId, cooldown);
		this.expiryTimers.set(
			channelId,
			setTimeout(() => this.release(channelId, cooldown), Math.max(0, cooldown.endsAt - Date.now())),
		);
	}

	private clearTimer(channelId: string): void {
		const timer = this.expiryTimers.get(channelId);
		if (timer === undefined) return;
		clearTimeout(timer);
		this.expiryTimers.delete(channelId);
	}
}

const soundboardCooldowns = new SoundboardCooldowns();
ResettableStates.register(soundboardCooldowns, soundboardCooldowns.reset);
export default soundboardCooldowns;

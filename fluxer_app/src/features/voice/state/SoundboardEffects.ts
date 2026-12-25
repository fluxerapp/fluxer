// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable, observable} from 'mobx';

const EFFECT_PADDING_MS = 80;

export interface VoiceChannelEffectEmoji {
	readonly id: string | null;
	readonly name: string | null;
	readonly animated: boolean;
}

interface SoundboardEffect {
	readonly soundId: string;
	readonly emoji: VoiceChannelEffectEmoji | null;
	readonly token: number;
}

class SoundboardEffects {
	private readonly byUser = observable.map<string, SoundboardEffect>(undefined, {deep: false});
	private readonly timers = new Map<string, ReturnType<typeof setTimeout>>();
	private nextToken = 1;

	constructor() {
		makeAutoObservable<this, 'timers' | 'nextToken'>(this, {timers: false, nextToken: false}, {autoBind: true});
	}

	getEffect(userId: string): SoundboardEffect | null {
		return this.byUser.get(userId) ?? null;
	}

	show(userId: string, soundId: string, emoji: VoiceChannelEffectEmoji | null, durationMs: number): number {
		const token = this.nextToken++;
		this.byUser.set(userId, {soundId, emoji, token});
		const existing = this.timers.get(userId);
		if (existing) clearTimeout(existing);
		this.timers.set(
			userId,
			setTimeout(() => this.clear(userId, token), Math.max(0, durationMs) + EFFECT_PADDING_MS),
		);
		return token;
	}

	clear(userId: string, token: number): void {
		if (this.byUser.get(userId)?.token !== token) return;
		this.byUser.delete(userId);
		const timer = this.timers.get(userId);
		if (timer) clearTimeout(timer);
		this.timers.delete(userId);
	}
}

export default new SoundboardEffects();

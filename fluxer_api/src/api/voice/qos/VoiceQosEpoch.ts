// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {VOICE_QOS_EPOCH_KV_KEY, VOICE_QOS_REFRESH_CHANNEL} from '@fluxer/constants/src/VoiceQosConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const EPOCH_LOCK_KEY = `${VOICE_QOS_EPOCH_KV_KEY}:lock`;
const EPOCH_LOCK_TTL_SECONDS = 5;
const EPOCH_LOCK_ATTEMPTS = 20;
const EPOCH_LOCK_BACKOFF_MS = 15;

export type VoiceQosRefreshScope =
	| {kind: 'all'}
	| {kind: 'user'; id: string}
	| {kind: 'guild'; id: string}
	| {kind: 'channel'; id: string};

export interface VoiceQosRefreshMessage {
	epoch: number;
	scope: VoiceQosRefreshScope;
}

function nextVoiceQosEpoch(current: number, now: number): number {
	return Math.max(Math.floor(now), current + 1);
}

function parseVoiceQosEpoch(raw: string | null): number {
	if (raw === null) return 0;
	const value = Number(raw);
	return Number.isSafeInteger(value) && value > 0 ? value : 0;
}

export function parseVoiceQosRefreshMessage(raw: string): VoiceQosRefreshMessage | null {
	try {
		const parsed = JSON.parse(raw) as Partial<VoiceQosRefreshMessage>;
		if (typeof parsed.epoch !== 'number' || !Number.isSafeInteger(parsed.epoch) || parsed.epoch < 0) return null;
		const scope = parsed.scope;
		if (scope === undefined || scope === null || typeof scope !== 'object') return null;
		if (scope.kind === 'all') return {epoch: parsed.epoch, scope: {kind: 'all'}};
		if ((scope.kind === 'user' || scope.kind === 'guild' || scope.kind === 'channel') && typeof scope.id === 'string') {
			return {epoch: parsed.epoch, scope: {kind: scope.kind, id: scope.id}};
		}
		return null;
	} catch {
		return null;
	}
}

function delay(ms: number): Promise<void> {
	return new Promise((resolve) => setTimeout(resolve, ms));
}

export class VoiceQosEpochClock {
	constructor(
		private readonly kv: IKVProvider,
		private readonly now: () => number = Date.now,
	) {}

	async current(): Promise<number> {
		return parseVoiceQosEpoch(await this.kv.get(VOICE_QOS_EPOCH_KV_KEY));
	}

	async advance(): Promise<number> {
		const token = randomUUID();
		for (let attempt = 0; attempt < EPOCH_LOCK_ATTEMPTS; attempt += 1) {
			if (await this.kv.acquireLock(EPOCH_LOCK_KEY, token, EPOCH_LOCK_TTL_SECONDS)) {
				try {
					const next = nextVoiceQosEpoch(await this.current(), this.now());
					await this.kv.set(VOICE_QOS_EPOCH_KV_KEY, String(next));
					return next;
				} finally {
					await this.kv.releaseLock(EPOCH_LOCK_KEY, token);
				}
			}
			await delay(EPOCH_LOCK_BACKOFF_MS * (attempt + 1));
		}
		throw new Error('Could not take the voice quality epoch lock');
	}

	async publishWrite(scope: VoiceQosRefreshScope): Promise<number> {
		const epoch = await this.advance();
		const message: VoiceQosRefreshMessage = {epoch, scope};
		await this.kv.publish(VOICE_QOS_REFRESH_CHANNEL, JSON.stringify(message));
		return epoch;
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {hashSelectionKey} from '@app/api/voice/VoiceRegionSelection';
import {
	VOICE_OPS_PACE_DEFAULTS,
	VOICE_OPS_PACE_KEYS,
	VOICE_OPS_PACE_MAXIMA,
	type VoiceOpsPace,
} from '@fluxer/constants/src/VoiceOpsConstants';
import type {VoiceOpsPaceInput} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const SLOT_PREFIX = 'voice:ops:slot';
const RATE_PREFIX = 'voice:ops:rate';
const SPACING_PREFIX = 'voice:ops:spacing';
const SPACING_WRITE_ATTEMPTS = 4;
const FEEDBACK_PREFIX = 'voice:ops:fb';
const RATE_WINDOW_MS = 1_000;
const VOICE_OPS_FEEDBACK_WINDOW_MS = 10_000;
const FEEDBACK_TTL_SECONDS = 60;
const VOICE_OPS_SLOW_RPC_MS = 1_000;
const VOICE_OPS_SLOW_RPC_PERCENT = 10;
const VOICE_OPS_MINT_CEILING_PER_SECOND = 500;
const VOICE_OPS_ADMISSION_MIN_CLOSES = 5;
const VOICE_OPS_ADMISSION_PERCENT = 50;
const FACTOR_FLOOR = 0.1;
const FACTOR_STEP = 0.1;

export function clampVoiceOpsPace(
	limits: Partial<VoiceOpsPace>,
	requested: VoiceOpsPaceInput | undefined,
): VoiceOpsPace {
	const pace = {...VOICE_OPS_PACE_DEFAULTS};
	for (const key of VOICE_OPS_PACE_KEYS) {
		const ceiling = Math.min(VOICE_OPS_PACE_MAXIMA[key], limits[key] ?? VOICE_OPS_PACE_MAXIMA[key]);
		pace[key] = Math.max(1, Math.min(ceiling, requested?.[key] ?? Math.min(pace[key], ceiling)));
	}
	return pace;
}

export type VoiceOpsSlotScope =
	| {kind: 'source'; serverId: string}
	| {kind: 'target'; serverId: string}
	| {kind: 'fleet'}
	| {kind: 'guild'; guildId: string};

export interface VoiceOpsSlot {
	key: string;
	token: string;
}

function scopeName(scope: VoiceOpsSlotScope): string {
	switch (scope.kind) {
		case 'source':
			return `source:${scope.serverId}`;
		case 'target':
			return `target:${scope.serverId}`;
		case 'fleet':
			return 'fleet';
		case 'guild':
			return `guild:${scope.guildId}`;
	}
}

export interface VoiceOpsLegacyFeedback {
	slowPercent: number;
	mintsPerSecond: number;
	closes: number;
	admits: number;
}

interface LegacyFactor {
	factor: number;
	window: number;
}

export class VoiceOpsPacer {
	private readonly legacyFactors = new Map<string, LegacyFactor>();

	constructor(
		private readonly kvClient: Pick<
			IKVProvider,
			| 'acquireLock'
			| 'releaseLock'
			| 'extendLock'
			| 'checkLeakyBucketLimit'
			| 'get'
			| 'mget'
			| 'setnx'
			| 'compareAndSwap'
			| 'incr'
			| 'expire'
		>,
		private readonly slotTtlSeconds: number,
		private readonly now: () => number = Date.now,
	) {}

	async acquire(
		scopes: ReadonlyArray<{scope: VoiceOpsSlotScope; limit: number}>,
		owner: string,
		saturated: Set<string> = new Set(),
	): Promise<Array<VoiceOpsSlot> | null> {
		if (scopes.some(({scope, limit}) => saturated.has(`${scopeName(scope)}/${limit}`))) return null;
		const taken: Array<VoiceOpsSlot> = [];
		for (const {scope, limit} of scopes) {
			const slot = await this.acquireOne(scopeName(scope), limit, owner);
			if (slot === null) {
				saturated.add(`${scopeName(scope)}/${limit}`);
				await this.release(taken);
				return null;
			}
			taken.push(slot);
		}
		return taken;
	}

	async refresh(slots: ReadonlyArray<VoiceOpsSlot>): Promise<boolean> {
		const held = await Promise.all(
			slots.map((slot) => this.kvClient.extendLock(slot.key, slot.token, this.slotTtlSeconds)),
		);
		return held.every(Boolean);
	}

	async release(slots: ReadonlyArray<VoiceOpsSlot>): Promise<void> {
		await Promise.all(slots.map((slot) => this.kvClient.releaseLock(slot.key, slot.token)));
	}

	async take(bucket: string, perSecond: number, wanted: number): Promise<number> {
		if (wanted <= 0) return 0;
		const key = `${RATE_PREFIX}:${bucket}`;
		const probe = await this.kvClient.checkLeakyBucketLimit(key, perSecond, RATE_WINDOW_MS, 0);
		const available = Math.min(wanted, probe.remaining);
		let granted = 0;
		while (granted < available) {
			const charged = await this.kvClient.checkLeakyBucketLimit(key, perSecond, RATE_WINDOW_MS, 1);
			if (!charged.allowed) break;
			granted += 1;
		}
		return granted;
	}

	async takeArrivals(target: string, pace: VoiceOpsPace, wanted: number): Promise<number> {
		return this.take(`arrivals:${target}`, pace.target_arrivals_per_second, wanted);
	}

	async takeKeyframes(target: string, pace: VoiceOpsPace, wanted: number): Promise<number> {
		return this.take(`keyframes:${target}`, pace.keyframes_per_second, wanted);
	}

	async takeStageListeners(source: string, pace: VoiceOpsPace, wanted: number): Promise<number> {
		const factor = await this.legacyFactor(source);
		const rate = Math.max(1, Math.floor(pace.target_arrivals_per_second * factor));
		return this.take(`stage_listeners:source:${source}`, rate, wanted);
	}

	async takeLegacy(source: string, target: string, pace: VoiceOpsPace, wanted: number): Promise<number> {
		if (wanted <= 0) return 0;
		const factor = await this.legacyFactor(target);
		const spacing = [voiceOpsLegacySpacingKey('source', source), voiceOpsLegacySpacingKey('target', target)];
		const now = this.now();
		const due = await this.kvClient.mget(...spacing);
		if (due.some((at) => Number(at ?? 0) > now)) return 0;
		const budget = Math.max(1, Math.floor(pace.target_arrivals_per_second * factor));
		const batch = Math.min(wanted, budget);
		const arrivals = `${RATE_PREFIX}:arrivals:${target}`;
		const probe = await this.kvClient.checkLeakyBucketLimit(
			arrivals,
			pace.target_arrivals_per_second,
			RATE_WINDOW_MS,
			0,
		);
		if (probe.remaining < batch) return 0;
		const granted = await this.takeArrivals(target, pace, batch);
		if (granted === 0) return 0;
		const rate = Math.max(1, Math.floor(pace.legacy_closes_per_second * factor));
		const spacingMs = Math.ceil((granted * 1000) / rate);
		await Promise.all(spacing.map((key) => this.space(key, spacingMs)));
		return granted;
	}

	legacyRateFactor(target: string): number {
		return this.legacyFactors.get(target)?.factor ?? 1;
	}

	async noteLegacy(target: string, kind: 'closes' | 'admits', count: number): Promise<void> {
		const window = Math.floor(this.now() / VOICE_OPS_FEEDBACK_WINDOW_MS);
		for (let index = 0; index < count; index += 1) {
			await bump(this.kvClient, voiceOpsTargetFeedbackKey(kind, target, window));
		}
	}

	async legacyFeedback(target: string): Promise<VoiceOpsLegacyFeedback> {
		const window = Math.floor(this.now() / VOICE_OPS_FEEDBACK_WINDOW_MS) - 1;
		const [rpc, slow, mints, closes, admitsBefore, admitsNow] = await this.kvClient.mget(
			voiceOpsFeedbackKey('rpc', window),
			voiceOpsFeedbackKey('slow', window),
			voiceOpsFeedbackKey('mints', window),
			voiceOpsTargetFeedbackKey('closes', target, window),
			voiceOpsTargetFeedbackKey('admits', target, window),
			voiceOpsTargetFeedbackKey('admits', target, window + 1),
		);
		const total = Number(rpc ?? 0);
		const slowCount = Number(slow ?? 0);
		return {
			slowPercent: total > 0 ? (slowCount * 100) / total : 0,
			mintsPerSecond: Number(mints ?? 0) / (VOICE_OPS_FEEDBACK_WINDOW_MS / 1000),
			closes: Number(closes ?? 0),
			admits: Number(admitsBefore ?? 0) + Number(admitsNow ?? 0),
		};
	}

	private async legacyFactor(target: string): Promise<number> {
		const window = Math.floor(this.now() / VOICE_OPS_FEEDBACK_WINDOW_MS);
		const current = this.legacyFactors.get(target);
		if (current !== undefined && current.window === window) return current.factor;
		const feedback = await this.legacyFeedback(target);
		const admissionLags =
			feedback.closes >= VOICE_OPS_ADMISSION_MIN_CLOSES &&
			feedback.admits * 100 < feedback.closes * VOICE_OPS_ADMISSION_PERCENT;
		const overloaded =
			admissionLags ||
			feedback.slowPercent > VOICE_OPS_SLOW_RPC_PERCENT ||
			feedback.mintsPerSecond > VOICE_OPS_MINT_CEILING_PER_SECOND;
		const before = current?.factor ?? 1;
		const factor = overloaded ? Math.max(FACTOR_FLOOR, before / 2) : Math.min(1, before + FACTOR_STEP);
		this.legacyFactors.set(target, {factor, window});
		return factor;
	}

	private async space(key: string, spacingMs: number): Promise<void> {
		for (let attempt = 0; attempt < SPACING_WRITE_ATTEMPTS; attempt += 1) {
			const raw = await this.kvClient.get(key);
			const now = this.now();
			const next = Math.max(Number(raw ?? 0), now) + spacingMs;
			const ttlSeconds = Math.max(1, Math.ceil((next - now) / 1000));
			const written =
				raw === null
					? await this.kvClient.setnx(key, String(next), ttlSeconds)
					: await this.kvClient.compareAndSwap(key, raw, String(next), ttlSeconds);
			if (written) return;
		}
	}

	private async acquireOne(scope: string, limit: number, owner: string): Promise<VoiceOpsSlot | null> {
		const token = `${owner}:${randomUUID()}`;
		const start = hashSelectionKey(`${scope}\u0000${owner}`) % Math.max(1, limit);
		const keys = Array.from(
			{length: limit},
			(_unused, offset) => `${SLOT_PREFIX}:${scope}:${(start + offset) % limit}`,
		);
		const holders = await this.kvClient.mget(...keys);
		for (const [index, key] of keys.entries()) {
			if (holders[index] !== null) continue;
			if (await this.kvClient.acquireLock(key, token, this.slotTtlSeconds)) return {key, token};
		}
		return null;
	}
}

function voiceOpsLegacySpacingKey(side: 'source' | 'target', serverId: string): string {
	return `${SPACING_PREFIX}:legacy:${side}:${serverId}`;
}

function voiceOpsFeedbackKey(metric: 'rpc' | 'slow' | 'mints', window: number): string {
	return `${FEEDBACK_PREFIX}:${metric}:${window}`;
}

function voiceOpsTargetFeedbackKey(metric: 'closes' | 'admits', target: string, window: number): string {
	return `${FEEDBACK_PREFIX}:${metric}:${target}:${window}`;
}

async function bump(kvClient: Pick<IKVProvider, 'incr' | 'expire'>, key: string): Promise<void> {
	if ((await kvClient.incr(key)) === 1) await kvClient.expire(key, FEEDBACK_TTL_SECONDS);
}

export async function recordVoiceOpsTokenRpc(
	kvClient: Pick<IKVProvider, 'incr' | 'expire'>,
	durationMs: number,
	minted: boolean,
	nowMs: number,
): Promise<void> {
	const window = Math.floor(nowMs / VOICE_OPS_FEEDBACK_WINDOW_MS);
	const writes = [bump(kvClient, voiceOpsFeedbackKey('rpc', window))];
	if (durationMs > VOICE_OPS_SLOW_RPC_MS) writes.push(bump(kvClient, voiceOpsFeedbackKey('slow', window)));
	if (minted) writes.push(bump(kvClient, voiceOpsFeedbackKey('mints', window)));
	await Promise.all(writes);
}

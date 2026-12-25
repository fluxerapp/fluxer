// SPDX-License-Identifier: AGPL-3.0-or-later

import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {
	VOICE_OPS_PACE_KEYS,
	VOICE_OPS_PACE_MAXIMA,
	VOICE_OPS_WEIGHT_KEYS,
	VOICE_OPS_WEIGHTS_DEFAULT,
	type VoiceOpsPace,
	type VoiceOpsWeights,
} from '@fluxer/constants/src/VoiceOpsConstants';
import {
	type VoiceOpsAutobalance,
	VoiceOpsAutobalanceSchema,
	type VoiceOpsCanary,
	VoiceOpsCanarySchema,
	VoiceOpsPaceSchema,
	VoiceOpsWeightsSchema,
} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const VOICE_OPS_MOVES_ENABLED_KEY = 'voice:ops:moves_enabled';
export const VOICE_OPS_WEIGHTS_KEY = 'voice:ops:placement_weights';
export const VOICE_OPS_PACE_LIMITS_KEY = 'voice:ops:pace_limits';
export const VOICE_OPS_CANARY_KEY = 'voice:ops:canary';
export const VOICE_OPS_AUTOBALANCE_KEY = 'voice:ops:autobalance';
const CACHE_MS = 5_000;

export interface VoiceOpsConfigSnapshot {
	movesEnabled: boolean;
	weights: VoiceOpsWeights;
	paceLimits: VoiceOpsPace;
	canary: VoiceOpsCanary | null;
	autobalance: VoiceOpsAutobalance | null;
}

function parseWith<T>(
	raw: string | null,
	parse: (value: unknown) => {success: true; data: T} | {success: false},
): T | null {
	const record = raw === null ? null : parseJsonRecord(raw);
	if (record === null) return null;
	const parsed = parse(record);
	return parsed.success ? parsed.data : null;
}

export function voiceOpsWeightsFrom(raw: string | null): VoiceOpsWeights {
	const parsed = parseWith(raw, (value) => VoiceOpsWeightsSchema.safeParse(value));
	const weights = {...VOICE_OPS_WEIGHTS_DEFAULT};
	for (const key of VOICE_OPS_WEIGHT_KEYS) {
		const value = parsed?.[key];
		if (value !== undefined) weights[key] = value;
	}
	return weights;
}

export function voiceOpsPaceLimitsFrom(raw: string | null): VoiceOpsPace {
	const parsed = parseWith(raw, (value) => VoiceOpsPaceSchema.safeParse(value));
	const limits = {...VOICE_OPS_PACE_MAXIMA};
	for (const key of VOICE_OPS_PACE_KEYS) {
		const value = parsed?.[key];
		if (value !== undefined) limits[key] = value;
	}
	return limits;
}

export class VoiceOpsConfig {
	private snapshot: {value: VoiceOpsConfigSnapshot; readAt: number} | null = null;

	constructor(
		private readonly kvClient: Pick<IKVProvider, 'mget' | 'set' | 'del'>,
		private readonly now: () => number = Date.now,
	) {}

	cachedSnapshot(): VoiceOpsConfigSnapshot {
		return (
			this.snapshot?.value ?? {
				movesEnabled: false,
				weights: {...VOICE_OPS_WEIGHTS_DEFAULT},
				paceLimits: {...VOICE_OPS_PACE_MAXIMA},
				canary: null,
				autobalance: null,
			}
		);
	}

	async read(fresh = false): Promise<VoiceOpsConfigSnapshot> {
		if (!fresh && this.snapshot !== null && this.now() - this.snapshot.readAt < CACHE_MS) return this.snapshot.value;
		const [moves, weights, pace, canary, autobalance] = await this.kvClient.mget(
			VOICE_OPS_MOVES_ENABLED_KEY,
			VOICE_OPS_WEIGHTS_KEY,
			VOICE_OPS_PACE_LIMITS_KEY,
			VOICE_OPS_CANARY_KEY,
			VOICE_OPS_AUTOBALANCE_KEY,
		);
		const value: VoiceOpsConfigSnapshot = {
			movesEnabled: moves === 'true',
			weights: voiceOpsWeightsFrom(weights ?? null),
			paceLimits: voiceOpsPaceLimitsFrom(pace ?? null),
			canary: parseWith(canary ?? null, (raw) => VoiceOpsCanarySchema.safeParse(raw)),
			autobalance: parseWith(autobalance ?? null, (raw) => VoiceOpsAutobalanceSchema.safeParse(raw)),
		};
		this.snapshot = {value, readAt: this.now()};
		return value;
	}

	async setMovesEnabled(enabled: boolean): Promise<void> {
		await this.kvClient.set(VOICE_OPS_MOVES_ENABLED_KEY, enabled ? 'true' : 'false');
		this.snapshot = null;
	}

	async write(key: string, value: object | null): Promise<void> {
		if (value === null) await this.kvClient.del(key);
		else await this.kvClient.set(key, JSON.stringify(value));
		this.snapshot = null;
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import type {VoiceOpsRegionOutcome, VoiceOpsService} from '@app/api/voice/ops/VoiceOpsService';
import {voiceRoomMoveLockKey} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const VOICE_OPS_REGION_QUEUE_KEY = 'voice:ops:region_queue';
const VOICE_OPS_REGION_GENERATION_KEY = 'voice:ops:region_generation';
const VOICE_OPS_REGION_INTENT_TTL_SECONDS = 24 * 60 * 60;
const INTENT_WRITE_ATTEMPTS = 8;

function voiceOpsRegionIntentKey(room: string): string {
	return `voice:ops:region_intent:${room}`;
}

export interface VoiceOpsRegionIntent {
	generation: number;
	regionId: string | null;
	cause: string;
}

export type VoiceOpsRegionIntentKV = Pick<IKVProvider, 'get' | 'incr' | 'setnx' | 'compareAndSwap' | 'hset'>;

export type VoiceOpsRegionQueueKV = Pick<IKVProvider, 'get' | 'hdelIfEquals' | 'hgetall'>;

export interface VoiceOpsRegionDrainResult {
	settled: number;
	waiting: number;
	locked: number;
	dropped: number;
	failed: number;
}

function parseRegionIntent(raw: string): VoiceOpsRegionIntent | null {
	try {
		const parsed: unknown = JSON.parse(raw);
		if (typeof parsed !== 'object' || parsed === null) return null;
		const {generation, regionId, cause} = parsed as Record<string, unknown>;
		if (typeof generation !== 'number' || !Number.isSafeInteger(generation) || generation < 1) return null;
		if (regionId !== null && typeof regionId !== 'string') return null;
		if (typeof cause !== 'string') return null;
		return {generation, regionId, cause};
	} catch {
		return null;
	}
}

async function readVoiceOpsRegionIntent(
	kv: Pick<IKVProvider, 'get'>,
	room: string,
): Promise<VoiceOpsRegionIntent | null> {
	const raw = await kv.get(voiceOpsRegionIntentKey(room));
	return raw === null ? null : parseRegionIntent(raw);
}

export async function recordVoiceOpsRegionIntent(
	kv: VoiceOpsRegionIntentKV,
	room: string,
	change: {regionId: string | null; cause: string},
): Promise<VoiceOpsRegionIntent> {
	const intent: VoiceOpsRegionIntent = {generation: await kv.incr(VOICE_OPS_REGION_GENERATION_KEY), ...change};
	const key = voiceOpsRegionIntentKey(room);
	const next = JSON.stringify(intent);
	for (let attempt = 0; attempt < INTENT_WRITE_ATTEMPTS; attempt += 1) {
		const raw = await kv.get(key);
		const current = raw === null ? null : parseRegionIntent(raw);
		if (current !== null && current.generation > intent.generation) return intent;
		const written =
			raw === null
				? await kv.setnx(key, next, VOICE_OPS_REGION_INTENT_TTL_SECONDS)
				: await kv.compareAndSwap(key, raw, next, VOICE_OPS_REGION_INTENT_TTL_SECONDS);
		if (written) return intent;
	}
	throw new Error(`fluxer_voice region intent for ${room} kept changing under ${INTENT_WRITE_ATTEMPTS} writes`);
}

export async function isLatestVoiceOpsRegionIntent(
	kv: Pick<IKVProvider, 'get'>,
	room: string,
	intent: VoiceOpsRegionIntent,
): Promise<boolean> {
	return (await readVoiceOpsRegionIntent(kv, room))?.generation === intent.generation;
}

export async function markVoiceOpsRegionQueued(
	kv: Pick<IKVProvider, 'hset'>,
	room: string,
	intent: VoiceOpsRegionIntent,
): Promise<void> {
	await kv.hset(VOICE_OPS_REGION_QUEUE_KEY, room, String(intent.generation));
}

export async function drainVoiceOpsRegionQueue(
	kv: VoiceOpsRegionQueueKV,
	service: Pick<VoiceOpsService, 'applyRegionIntent'>,
	signal: AbortSignal,
): Promise<VoiceOpsRegionDrainResult> {
	const result: VoiceOpsRegionDrainResult = {settled: 0, waiting: 0, locked: 0, dropped: 0, failed: 0};
	const queued = await kv.hgetall(VOICE_OPS_REGION_QUEUE_KEY);
	for (const [room, marker] of Object.entries(queued)) {
		if (signal.aborted) break;
		if ((await kv.get(voiceRoomMoveLockKey(room))) !== null) {
			result.locked += 1;
			continue;
		}
		const intent = await readVoiceOpsRegionIntent(kv, room);
		if (intent === null) {
			if (await kv.hdelIfEquals(VOICE_OPS_REGION_QUEUE_KEY, room, marker)) result.dropped += 1;
			continue;
		}
		let outcome: VoiceOpsRegionOutcome;
		try {
			outcome = await service.applyRegionIntent(room, intent);
		} catch (error) {
			result.failed += 1;
			Logger.warn({error, room}, 'fluxer_voice queued region change failed, keeping it queued');
			continue;
		}
		if (outcome === 'queued') {
			result.waiting += 1;
			continue;
		}
		await kv.hdelIfEquals(VOICE_OPS_REGION_QUEUE_KEY, room, marker);
		result.settled += 1;
	}
	return result;
}

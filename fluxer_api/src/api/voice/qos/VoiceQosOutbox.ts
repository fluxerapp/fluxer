// SPDX-License-Identifier: AGPL-3.0-or-later

import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import type {VoiceQosCapBounds} from '@app/api/voice/qos/VoiceQosClaim';
import {
	applyVoiceQosItems,
	compareVoiceQosVersion,
	type VoiceQosApplyItem,
	type VoiceQosClaim,
	type VoiceQosControlClient,
	type VoiceQosNodeRef,
	type VoiceQosVersion,
} from '@app/api/voice/qos/VoiceQosControlClient';
import type {VoiceQosStreamGuard} from '@app/api/voice/qos/VoiceQosStreamGuard';
import {VOICE_QOS_APPLY_ITEMS_MAX} from '@fluxer/constants/src/VoiceQosConstants';
import type {VoiceQosClaimVideo} from '@fluxer/limits/src/VoiceQos';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import {ms} from 'itty-time';

const KEY_PREFIX = 'voice:fv:qos:outbox';
const INDEX_KEY = `${KEY_PREFIX}:index`;
const ENTRY_TTL_MS = ms('24 hours');
const ENTRY_TTL_SECONDS = Math.ceil(ENTRY_TTL_MS / 1000);
const RETRY_BASE_MS = ms('10 seconds');
const RETRY_MAX_MS = ms('2 minutes');
const CAP_VIDEO_FIELDS: ReadonlySet<string> = new Set(['b', 'f', 'p', 'e', 'l']);

interface VoiceQosOutboxEntry extends VoiceQosNodeRef {
	item: VoiceQosApplyItem;
	attempts: number;
	firstAt: number;
	nextAt: number;
}

interface LoadedEntry {
	key: string;
	raw: string;
	entry: VoiceQosOutboxEntry;
}

export interface VoiceQosOutboxRetryResult {
	applied: number;
	retried: number;
	dropped: number;
	waiting: number;
}

function voiceQosOutboxKey(serverId: string, room: string, userId: string): string {
	return `${KEY_PREFIX}:${serverId}:${room}:${userId}`;
}

function voiceQosRetryDelayMs(attempts: number): number {
	return Math.min(RETRY_BASE_MS * 2 ** Math.max(attempts - 1, 0), RETRY_MAX_MS);
}

function isVersion(value: unknown): value is VoiceQosVersion {
	return (
		Array.isArray(value) &&
		value.length === 2 &&
		value.every((part) => typeof part === 'number' && Number.isSafeInteger(part) && part >= 0)
	);
}

function isCapVideo(value: unknown): value is VoiceQosClaimVideo {
	if (typeof value !== 'object' || value === null) return false;
	return Object.entries(value).every(
		([field, bound]) =>
			CAP_VIDEO_FIELDS.has(field) && typeof bound === 'number' && Number.isSafeInteger(bound) && bound >= 0,
	);
}

function parseCaps(value: unknown): VoiceQosCapBounds | null | undefined {
	if (value === undefined) return undefined;
	if (typeof value !== 'object' || value === null) return null;
	const {s, k, ...rest} = value as Record<string, unknown>;
	if (Object.keys(rest).length > 0 || !isCapVideo(s) || !isCapVideo(k)) return null;
	return {s, k};
}

function parseItem(value: unknown): VoiceQosApplyItem | null {
	if (typeof value !== 'object' || value === null) return null;
	const {room, user_id, conn, qos, caps} = value as Record<string, unknown>;
	if (typeof room !== 'string' || typeof user_id !== 'string') return null;
	if (conn !== undefined && typeof conn !== 'string') return null;
	if (typeof qos !== 'object' || qos === null) return null;
	const claim = qos as Record<string, unknown>;
	if (typeof claim.v !== 'number' || !isVersion(claim.ver) || typeof claim.dg !== 'string') return null;
	const bounds = parseCaps(caps);
	if (bounds === null) return null;
	return {
		room,
		user_id,
		...(conn !== undefined && {conn}),
		qos: claim as unknown as VoiceQosClaim,
		...(bounds !== undefined && {caps: bounds}),
	};
}

function parseEntry(raw: string): VoiceQosOutboxEntry | null {
	const {regionId, serverId, item, attempts, firstAt, nextAt} = parseJsonRecord(raw) ?? {};
	const parsedItem = parseItem(item);
	if (
		typeof regionId !== 'string' ||
		typeof serverId !== 'string' ||
		parsedItem === null ||
		!Number.isInteger(attempts) ||
		!Number.isInteger(firstAt) ||
		!Number.isInteger(nextAt)
	) {
		return null;
	}
	return {
		regionId,
		serverId,
		item: parsedItem,
		attempts: attempts as number,
		firstAt: firstAt as number,
		nextAt: nextAt as number,
	};
}

function remainingTtlSeconds(entry: VoiceQosOutboxEntry, nowMs: number): number {
	return Math.ceil((entry.firstAt + ENTRY_TTL_MS - nowMs) / 1000);
}

function nodeKey(node: VoiceQosNodeRef): string {
	return `${node.regionId}\u0000${node.serverId}`;
}

export class VoiceQosOutbox {
	constructor(
		private readonly kvClient: IKVProvider,
		private readonly control: Pick<VoiceQosControlClient, 'apply'>,
		private readonly streams: Pick<VoiceQosStreamGuard, 'afterApply'>,
		private readonly now: () => number = () => Date.now(),
	) {}

	async enqueue(node: VoiceQosNodeRef, item: VoiceQosApplyItem): Promise<void> {
		const key = voiceQosOutboxKey(node.serverId, item.room, item.user_id);
		const raw = await this.kvClient.get(key);
		const existing = raw === null ? null : parseEntry(raw);
		if (existing !== null && compareVoiceQosVersion(existing.item.qos.ver, item.qos.ver) > 0) return;
		const nowMs = this.now();
		const entry: VoiceQosOutboxEntry = {
			regionId: node.regionId,
			serverId: node.serverId,
			item,
			attempts: 1,
			firstAt: nowMs,
			nextAt: nowMs + voiceQosRetryDelayMs(1),
		};
		await this.kvClient.setex(key, ENTRY_TTL_SECONDS, JSON.stringify(entry));
		await this.kvClient.sadd(INDEX_KEY, key);
		await this.kvClient.expire(INDEX_KEY, ENTRY_TTL_SECONDS);
	}

	async settle(node: VoiceQosNodeRef, item: VoiceQosApplyItem): Promise<void> {
		const key = voiceQosOutboxKey(node.serverId, item.room, item.user_id);
		const raw = await this.kvClient.get(key);
		if (raw === null) return;
		const existing = parseEntry(raw);
		if (existing !== null && compareVoiceQosVersion(existing.item.qos.ver, item.qos.ver) > 0) return;
		if (await this.kvClient.releaseLock(key, raw)) await this.kvClient.srem(INDEX_KEY, key);
	}

	async depth(): Promise<number> {
		return this.kvClient.scard(INDEX_KEY);
	}

	async retryDue(): Promise<VoiceQosOutboxRetryResult> {
		const result: VoiceQosOutboxRetryResult = {applied: 0, retried: 0, dropped: 0, waiting: 0};
		const due = new Map<string, Array<LoadedEntry>>();
		for (const key of await this.kvClient.smembers(INDEX_KEY)) {
			const raw = await this.kvClient.get(key);
			const entry = raw === null ? null : parseEntry(raw);
			if (raw === null || entry === null) {
				await this.kvClient.del(key);
				await this.kvClient.srem(INDEX_KEY, key);
				continue;
			}
			if (entry.nextAt > this.now()) {
				result.waiting += 1;
				continue;
			}
			const group = due.get(nodeKey(entry)) ?? [];
			group.push({key, raw, entry});
			due.set(nodeKey(entry), group);
		}
		await Promise.all(
			[...due.values()].map(async (entries) => {
				for (let start = 0; start < entries.length; start += VOICE_QOS_APPLY_ITEMS_MAX) {
					await this.retryBatch(entries.slice(start, start + VOICE_QOS_APPLY_ITEMS_MAX), result);
				}
			}),
		);
		return result;
	}

	private async retryBatch(batch: Array<LoadedEntry>, result: VoiceQosOutboxRetryResult): Promise<void> {
		const node = batch[0]!.entry;
		const items = batch.map(({entry}) => entry.item);
		const outcomes = await applyVoiceQosItems(items, (part) => this.control.apply(node, part));
		const applied: Array<VoiceQosApplyItem> = [];
		for (const [index, loaded] of batch.entries()) {
			switch (outcomes[index]) {
				case 'applied':
				case 'pending':
					if (await this.remove(loaded)) {
						result.applied += 1;
						if (outcomes[index] === 'applied') applied.push(loaded.entry.item);
					}
					break;
				case 'unsupported':
				case 'rejected':
					if (await this.remove(loaded)) result.dropped += 1;
					break;
				default: {
					const outcome = await this.reschedule(loaded);
					if (outcome !== null) result[outcome] += 1;
				}
			}
		}
		await this.streams.afterApply(node, applied);
	}

	private async remove({key, raw}: LoadedEntry): Promise<boolean> {
		if (!(await this.kvClient.releaseLock(key, raw))) return false;
		await this.kvClient.srem(INDEX_KEY, key);
		return true;
	}

	private async reschedule({key, raw, entry}: LoadedEntry): Promise<'retried' | 'dropped' | null> {
		if (!(await this.kvClient.releaseLock(key, raw))) return null;
		const nowMs = this.now();
		const ttlSeconds = remainingTtlSeconds(entry, nowMs);
		if (ttlSeconds <= 0) {
			await this.kvClient.srem(INDEX_KEY, key);
			return 'dropped';
		}
		const attempts = entry.attempts + 1;
		const next: VoiceQosOutboxEntry = {...entry, attempts, nextAt: nowMs + voiceQosRetryDelayMs(attempts)};
		await this.kvClient.setnx(key, JSON.stringify(next), ttlSeconds);
		return 'retried';
	}
}

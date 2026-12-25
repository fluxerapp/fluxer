// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import type {LiveKitParticipantRef} from '@app/api/infrastructure/ILiveKitService';
import {parseParticipantMetadataWithRaw} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import type {VoiceParticipantSource} from '@app/api/voice/VoiceParticipantEventService';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import {ms} from 'itty-time';

const KEY_PREFIX = 'voice:fv:remove';
const REVOCATION_KEY_PREFIX = 'voice:fv:revoke';
const REVOKED_KEY_PREFIX = 'voice:fv:revoked';
const INDEX_KEY = `${KEY_PREFIX}:index`;
const ENTRY_TTL_MS = ms('24 hours');
const ENTRY_TTL_SECONDS = Math.ceil(ENTRY_TTL_MS / 1000);
const RETRY_BASE_MS = ms('30 seconds');
const RETRY_MAX_MS = ms('5 minutes');
const RETRY_CONCURRENCY = 16;
const RETRY_BUDGET_MS = ms('4 minutes');
const ENQUEUE_ATTEMPTS = 8;
const REVOCATION_WINDOW_MS = ms('12 minutes');
const REPLAY_CONCURRENCY = 16;
const REPLAY_BUDGET_MS = ms('1 minute');
const PRUNE_BATCH = 64;
const PRUNE_CONCURRENCY = 16;

export interface FluxerVoiceRemoval extends LiveKitParticipantRef {
	reason: string;
}

interface FluxerVoiceRemovalEntry extends FluxerVoiceRemoval {
	attempts: number;
	firstAt: number;
	nextAt: number;
}

export type FluxerVoiceDecidedRemoval = FluxerVoiceRemoval & {decidedUs: number};

interface FluxerVoiceRevokedRecord extends FluxerVoiceDecidedRemoval {
	untilMs: number;
}

export interface FluxerVoiceRevocationReplay {
	replayed: number;
	queued: number;
	expired: number;
}

export interface FluxerVoiceRemovalRetryResult {
	removed: number;
	retried: number;
	dropped: number;
	waiting: number;
}

function fluxerVoiceRemovalKey(roomName: string, identity: string, serverId: string, tokenNonce: string): string {
	return `${KEY_PREFIX}:${roomName}:${identity}:${serverId}:jti:${tokenNonce}`;
}

function fluxerVoiceRevocationKey(roomName: string, identity: string, serverId: string): string {
	return `${REVOCATION_KEY_PREFIX}:${roomName}:${identity}:${serverId}`;
}

function outboxKey(removal: FluxerVoiceRemoval): string {
	return removal.tokenNonce === undefined
		? fluxerVoiceRevocationKey(removal.roomName, removal.identity, removal.serverId)
		: fluxerVoiceRemovalKey(removal.roomName, removal.identity, removal.serverId, removal.tokenNonce);
}

function fluxerVoiceRevokedKey(removal: FluxerVoiceRemoval): string {
	const scope = `${REVOKED_KEY_PREFIX}:${removal.serverId}:${removal.roomName}:${removal.identity}`;
	return removal.tokenNonce === undefined ? scope : `${scope}:jti:${removal.tokenNonce}`;
}

function fluxerVoiceRevokedIndexKey(serverId: string): string {
	return `${REVOKED_KEY_PREFIX}:index:${serverId}`;
}

function revocationEndMs(decidedUs: number, nowMs: number): number {
	return Math.min(Math.max(nowMs, Math.floor(decidedUs / 1000)) + REVOCATION_WINDOW_MS, nowMs + ENTRY_TTL_MS);
}

function replayTotal(a: FluxerVoiceRevocationReplay, b: FluxerVoiceRevocationReplay): FluxerVoiceRevocationReplay {
	return {replayed: a.replayed + b.replayed, queued: a.queued + b.queued, expired: a.expired + b.expired};
}

interface ReplayFlight {
	done: Promise<FluxerVoiceRevocationReplay>;
	again: boolean;
}

function parseRevoked(raw: string): FluxerVoiceRevokedRecord | null {
	const {roomName, identity, regionId, serverId, reason, tokenNonce, decidedUs, untilMs} = parseJsonRecord(raw) ?? {};
	if (
		typeof roomName !== 'string' ||
		typeof identity !== 'string' ||
		typeof regionId !== 'string' ||
		typeof serverId !== 'string' ||
		typeof reason !== 'string' ||
		(tokenNonce !== undefined && (typeof tokenNonce !== 'string' || tokenNonce === '')) ||
		!isDecisionTime(decidedUs) ||
		!Number.isSafeInteger(untilMs)
	) {
		return null;
	}
	return {
		roomName,
		identity,
		regionId,
		serverId,
		reason,
		...(tokenNonce !== undefined && {tokenNonce}),
		decidedUs: decidedUs as number,
		untilMs: untilMs as number,
	};
}

function revokedRemoval(record: FluxerVoiceRevokedRecord): FluxerVoiceDecidedRemoval {
	const {untilMs: _untilMs, ...removal} = record;
	return removal;
}

function fluxerVoiceRemovalRoomIndexKey(roomName: string, serverId: string): string {
	return `${INDEX_KEY}:${roomName}:${serverId}`;
}

function retryDelayMs(attempts: number): number {
	return Math.min(RETRY_BASE_MS * 2 ** Math.max(attempts - 1, 0), RETRY_MAX_MS);
}

function parseEntry(raw: string): FluxerVoiceRemovalEntry | null {
	const {roomName, identity, regionId, serverId, reason, tokenNonce, decidedUs, attempts, firstAt, nextAt} =
		parseJsonRecord(raw) ?? {};
	if (
		typeof roomName !== 'string' ||
		typeof identity !== 'string' ||
		typeof regionId !== 'string' ||
		typeof serverId !== 'string' ||
		typeof reason !== 'string' ||
		(tokenNonce !== undefined && (typeof tokenNonce !== 'string' || tokenNonce === '')) ||
		(decidedUs !== undefined && !isDecisionTime(decidedUs)) ||
		!Number.isInteger(attempts) ||
		!Number.isInteger(firstAt) ||
		!Number.isInteger(nextAt)
	) {
		return null;
	}
	return {
		roomName,
		identity,
		regionId,
		serverId,
		reason,
		...(tokenNonce !== undefined && {tokenNonce}),
		...(decidedUs !== undefined && {decidedUs: decidedUs as number}),
		attempts: attempts as number,
		firstAt: firstAt as number,
		nextAt: nextAt as number,
	};
}

function isDecisionTime(value: unknown): boolean {
	return Number.isSafeInteger(value) && (value as number) >= 0;
}

function laterDecision(a: number | undefined, b: number | undefined): number | undefined {
	if (a === undefined || b === undefined) return a ?? b;
	return Math.max(a, b);
}

function remainingTtlSeconds(entry: FluxerVoiceRemovalEntry, nowMs: number): number {
	return Math.ceil((entry.firstAt + ENTRY_TTL_MS - nowMs) / 1000);
}

function isFrom(entry: VoiceParticipantSource, source: VoiceParticipantSource): boolean {
	return entry.regionId === source.regionId && entry.serverId === source.serverId;
}

function isSessionEnded(entry: FluxerVoiceRemovalEntry, tokenNonce: string | undefined): boolean {
	return entry.tokenNonce !== undefined && (tokenNonce === undefined || entry.tokenNonce === tokenNonce);
}

export function participantTokenNonce(metadata: string): string | undefined {
	return parseParticipantMetadataWithRaw(metadata)?.raw.token_nonce;
}

export class FluxerVoiceRemovalOutbox {
	private readonly replays = new Map<string, ReplayFlight>();
	private readonly prunes = new Map<string, Promise<void>>();

	constructor(
		private readonly kvClient: IKVProvider,
		private readonly fluxerVoice: Pick<FluxerVoiceService, 'removeParticipant' | 'getParticipant'>,
		private readonly now: () => number = () => Date.now(),
	) {}

	async enqueue(removal: FluxerVoiceRemoval): Promise<void> {
		const key = outboxKey(removal);
		for (let attempt = 0; attempt < ENQUEUE_ATTEMPTS; attempt += 1) {
			if (await this.write(key, removal)) {
				await this.index(key, removal);
				return;
			}
		}
		throw new Error('fluxer_voice removal outbox entry kept changing while it was queued');
	}

	private async write(key: string, removal: FluxerVoiceRemoval): Promise<boolean> {
		const nowMs = this.now();
		const raw = await this.kvClient.get(key);
		const existing = raw === null ? null : parseEntry(raw);
		if (
			raw !== null &&
			existing !== null &&
			isFrom(existing, removal) &&
			existing.tokenNonce === removal.tokenNonce &&
			remainingTtlSeconds(existing, nowMs) > 0
		) {
			const decidedUs = laterDecision(existing.decidedUs, removal.decidedUs);
			if (decidedUs === existing.decidedUs) return true;
			const ttlSeconds = remainingTtlSeconds(existing, nowMs);
			return this.kvClient.compareAndSwap(key, raw, JSON.stringify({...existing, decidedUs}), ttlSeconds);
		}
		const entry: FluxerVoiceRemovalEntry = {
			roomName: removal.roomName,
			identity: removal.identity,
			regionId: removal.regionId,
			serverId: removal.serverId,
			reason: removal.reason,
			...(removal.tokenNonce !== undefined && {tokenNonce: removal.tokenNonce}),
			...(removal.decidedUs !== undefined && {decidedUs: removal.decidedUs}),
			attempts: 1,
			firstAt: nowMs,
			nextAt: nowMs + retryDelayMs(1),
		};
		const ttlSeconds = remainingTtlSeconds(entry, nowMs);
		return raw === null
			? this.kvClient.setnx(key, JSON.stringify(entry), ttlSeconds)
			: this.kvClient.compareAndSwap(key, raw, JSON.stringify(entry), ttlSeconds);
	}

	async remember(removal: FluxerVoiceDecidedRemoval): Promise<void> {
		const key = fluxerVoiceRevokedKey(removal);
		for (let attempt = 0; attempt < ENQUEUE_ATTEMPTS; attempt += 1) {
			const untilMs = await this.writeRevoked(key, removal);
			if (untilMs !== null) {
				const index = fluxerVoiceRevokedIndexKey(removal.serverId);
				await this.indexRevoked(index, key, untilMs);
				this.pruneLapsed(index, removal);
				return;
			}
		}
		throw new Error('fluxer_voice revocation record kept changing while it was written');
	}

	private async writeRevoked(key: string, removal: FluxerVoiceDecidedRemoval): Promise<number | null> {
		const nowMs = this.now();
		const raw = await this.kvClient.get(key);
		const stored = raw === null ? null : parseRevoked(raw);
		const live = stored !== null && isFrom(stored, removal) && stored.untilMs >= nowMs ? stored : null;
		const decidedUs = Math.max(live?.decidedUs ?? 0, removal.decidedUs);
		const untilMs = Math.max(live?.untilMs ?? 0, revocationEndMs(removal.decidedUs, nowMs));
		if (live !== null && live.decidedUs === decidedUs && live.untilMs === untilMs) return untilMs;
		const record: FluxerVoiceRevokedRecord = {
			roomName: removal.roomName,
			identity: removal.identity,
			regionId: removal.regionId,
			serverId: removal.serverId,
			reason: removal.reason,
			...(removal.tokenNonce !== undefined && {tokenNonce: removal.tokenNonce}),
			decidedUs,
			untilMs,
		};
		const ttlSeconds = Math.ceil((untilMs - nowMs) / 1000) + 1;
		const written =
			raw === null
				? await this.kvClient.setnx(key, JSON.stringify(record), ttlSeconds)
				: await this.kvClient.compareAndSwap(key, raw, JSON.stringify(record), ttlSeconds);
		return written ? untilMs : null;
	}

	replay(server: VoiceParticipantSource): Promise<FluxerVoiceRevocationReplay> {
		const id = `${server.regionId}:${server.serverId}`;
		const running = this.replays.get(id);
		if (running !== undefined) {
			running.again = true;
			return running.done;
		}
		const flight: ReplayFlight = {done: Promise.resolve({replayed: 0, queued: 0, expired: 0}), again: true};
		flight.done = (async () => {
			let total: FluxerVoiceRevocationReplay = {replayed: 0, queued: 0, expired: 0};
			try {
				while (flight.again) {
					flight.again = false;
					total = replayTotal(total, await this.replayOnce(server));
				}
				return total;
			} finally {
				this.replays.delete(id);
			}
		})();
		this.replays.set(id, flight);
		return flight.done;
	}

	private async replayOnce(server: VoiceParticipantSource): Promise<FluxerVoiceRevocationReplay> {
		const index = fluxerVoiceRevokedIndexKey(server.serverId);
		const result: FluxerVoiceRevocationReplay = {replayed: 0, queued: 0, expired: 0};
		result.expired = await this.pruneRevoked(index, server, Number.POSITIVE_INFINITY);
		const startMs = this.now();
		const deadline = startMs + REPLAY_BUDGET_MS;
		await mapWithConcurrency(
			await this.kvClient.zrangebyscore(index, startMs, '+inf'),
			REPLAY_CONCURRENCY,
			async (key) => {
				const outcome = await this.replayOne(key, server, deadline);
				if (outcome !== null) result[outcome] += 1;
			},
		);
		return result;
	}

	private async replayOne(
		key: string,
		server: VoiceParticipantSource,
		deadline: number,
	): Promise<keyof FluxerVoiceRevocationReplay | null> {
		const raw = await this.kvClient.get(key);
		const record = raw === null ? null : parseRevoked(raw);
		if (record === null || !isFrom(record, server) || record.untilMs < this.now()) return null;
		const removal = revokedRemoval(record);
		if (this.now() <= deadline) {
			const answer = await this.fluxerVoice.removeParticipant(removal);
			if (answer.status === 'ok' || answer.serverMissing === true) return 'replayed';
		}
		await this.enqueue(removal);
		return 'queued';
	}

	private pruneLapsed(index: string, server: VoiceParticipantSource): void {
		if (this.prunes.has(index)) return;
		const flight = this.pruneRevoked(index, server, PRUNE_BATCH)
			.then(
				() => undefined,
				(error: unknown) => {
					Logger.warn({index, error}, 'Failed to prune lapsed fluxer_voice revocations');
				},
			)
			.finally(() => this.prunes.delete(index));
		this.prunes.set(index, flight);
	}

	private async pruneRevoked(index: string, server: VoiceParticipantSource, limit: number): Promise<number> {
		const nowMs = this.now();
		const range = Number.isFinite(limit) ? ['LIMIT', 0, limit] : [];
		const lapsed = await this.kvClient.zrangebyscore(index, '-inf', nowMs - 1, ...range);
		let expired = 0;
		await mapWithConcurrency(lapsed, PRUNE_CONCURRENCY, async (key) => {
			if (await this.pruneOne(index, key, server, nowMs)) expired += 1;
		});
		return expired;
	}

	private async pruneOne(index: string, key: string, server: VoiceParticipantSource, nowMs: number): Promise<boolean> {
		const raw = await this.kvClient.get(key);
		const record = raw === null ? null : parseRevoked(raw);
		if (record !== null && record.untilMs >= nowMs) {
			await this.indexRevoked(index, key, record.untilMs);
			return false;
		}
		const released = raw !== null && (await this.kvClient.releaseLock(key, raw));
		await this.kvClient.zrem(index, key);
		const current = await this.kvClient.get(key);
		const kept = current === null ? null : parseRevoked(current);
		if (kept !== null) await this.indexRevoked(index, key, kept.untilMs);
		return released && record !== null && isFrom(record, server);
	}

	private async indexRevoked(index: string, key: string, untilMs: number): Promise<void> {
		await this.kvClient.zadd(index, untilMs, key);
		await this.kvClient.expire(index, ENTRY_TTL_SECONDS + 1);
	}

	async clear(
		roomName: string,
		identity: string,
		source: VoiceParticipantSource,
		tokenNonce: string | undefined,
	): Promise<void> {
		const keys =
			tokenNonce === undefined
				? await this.kvClient.smembers(fluxerVoiceRemovalRoomIndexKey(roomName, source.serverId))
				: [fluxerVoiceRemovalKey(roomName, identity, source.serverId, tokenNonce)];
		for (const key of keys) {
			const raw = await this.kvClient.get(key);
			const entry = raw === null ? null : parseEntry(raw);
			if (
				raw !== null &&
				entry !== null &&
				entry.roomName === roomName &&
				entry.identity === identity &&
				isFrom(entry, source) &&
				isSessionEnded(entry, tokenNonce)
			) {
				await this.removeIfUnchanged(key, raw, entry);
			}
		}
	}

	async clearRoom(roomName: string, source: VoiceParticipantSource): Promise<void> {
		const roomIndex = fluxerVoiceRemovalRoomIndexKey(roomName, source.serverId);
		for (const key of await this.kvClient.smembers(roomIndex)) {
			const raw = await this.kvClient.get(key);
			const entry = raw === null ? null : parseEntry(raw);
			if (raw === null) {
				await this.unindex(key, roomIndex);
			} else if (entry === null) {
				if (await this.kvClient.releaseLock(key, raw)) await this.unindex(key, roomIndex);
			} else if (entry.roomName === roomName && isFrom(entry, source) && entry.tokenNonce !== undefined) {
				await this.removeIfUnchanged(key, raw, entry);
			}
		}
	}

	async retryDue(): Promise<FluxerVoiceRemovalRetryResult> {
		const result: FluxerVoiceRemovalRetryResult = {removed: 0, retried: 0, dropped: 0, waiting: 0};
		const deadline = this.now() + RETRY_BUDGET_MS;
		await mapWithConcurrency(await this.kvClient.smembers(INDEX_KEY), RETRY_CONCURRENCY, async (key) => {
			const outcome = await this.retryOne(key, deadline);
			if (outcome !== null) result[outcome] += 1;
		});
		return result;
	}

	private async retryOne(key: string, deadline: number): Promise<keyof FluxerVoiceRemovalRetryResult | null> {
		const raw = await this.kvClient.get(key);
		const entry = raw === null ? null : parseEntry(raw);
		if (raw === null) {
			await this.unindex(key);
			return null;
		}
		if (entry === null) {
			if (await this.kvClient.releaseLock(key, raw)) await this.unindex(key);
			return null;
		}
		if (entry.nextAt > this.now() || this.now() >= deadline) return 'waiting';
		const session = await this.currentSession(entry);
		if (session === 'unknown') return this.reschedule(key, raw, entry);
		if (session === 'other') return this.discard(key, raw, entry);
		const answer = await this.fluxerVoice.removeParticipant(entry);
		if (answer.status === 'ok' || answer.serverMissing === true) {
			await this.removeIfUnchanged(key, raw, entry);
			return answer.status === 'ok' ? 'removed' : 'dropped';
		}
		return this.reschedule(key, raw, entry);
	}

	private async currentSession(entry: FluxerVoiceRemovalEntry): Promise<'target' | 'other' | 'unknown'> {
		if (entry.tokenNonce === undefined) return 'target';
		const current = await this.fluxerVoice.getParticipant(entry);
		if (current.status === 'error') return current.serverMissing === true ? 'target' : 'unknown';
		if (current.participant === null) return 'target';
		const nonce = participantTokenNonce(current.participant.metadata);
		return nonce === undefined || nonce === entry.tokenNonce ? 'target' : 'other';
	}

	private async discard(
		key: string,
		raw: string,
		entry: FluxerVoiceRemovalEntry,
	): Promise<keyof FluxerVoiceRemovalRetryResult | null> {
		return (await this.removeIfUnchanged(key, raw, entry)) ? 'dropped' : null;
	}

	private async reschedule(
		key: string,
		raw: string,
		entry: FluxerVoiceRemovalEntry,
	): Promise<keyof FluxerVoiceRemovalRetryResult | null> {
		const nowMs = this.now();
		const ttlSeconds = remainingTtlSeconds(entry, nowMs);
		if (ttlSeconds <= 0) {
			return (await this.removeIfUnchanged(key, raw, entry)) ? 'dropped' : null;
		}
		const attempts = entry.attempts + 1;
		const next: FluxerVoiceRemovalEntry = {...entry, attempts, nextAt: nowMs + retryDelayMs(attempts)};
		return (await this.kvClient.compareAndSwap(key, raw, JSON.stringify(next), ttlSeconds)) ? 'retried' : null;
	}

	private async index(key: string, removal: FluxerVoiceRemoval): Promise<void> {
		const roomIndex = fluxerVoiceRemovalRoomIndexKey(removal.roomName, removal.serverId);
		await this.kvClient.sadd(INDEX_KEY, key);
		await this.kvClient.expire(INDEX_KEY, ENTRY_TTL_SECONDS);
		await this.kvClient.sadd(roomIndex, key);
		await this.kvClient.expire(roomIndex, ENTRY_TTL_SECONDS);
	}

	private async removeIfUnchanged(key: string, raw: string, removal: FluxerVoiceRemoval): Promise<boolean> {
		if (!(await this.kvClient.releaseLock(key, raw))) return false;
		await this.unindex(key, fluxerVoiceRemovalRoomIndexKey(removal.roomName, removal.serverId));
		return true;
	}

	private async unindex(key: string, roomIndex?: string): Promise<void> {
		await this.kvClient.srem(INDEX_KEY, key);
		if (roomIndex !== undefined) await this.kvClient.srem(roomIndex, key);
		const raw = await this.kvClient.get(key);
		const entry = raw === null ? null : parseEntry(raw);
		if (entry !== null) await this.index(key, entry);
	}
}

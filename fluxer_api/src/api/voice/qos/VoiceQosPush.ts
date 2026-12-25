// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FluxerVoiceControlResult} from '@app/api/infrastructure/FluxerVoiceService';
import {Logger} from '@app/api/Logger';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import type {VoiceQosCapBounds} from '@app/api/voice/qos/VoiceQosClaim';
import {
	applyVoiceQosItems,
	compareVoiceQosVersion,
	type VoiceQosApplyItem,
	type VoiceQosClaim,
	type VoiceQosControlClient,
	type VoiceQosDigestsRoom,
	type VoiceQosNodePolicy,
	type VoiceQosNodeRef,
	type VoiceQosRoomPolicy,
	type VoiceQosSessionRow,
	type VoiceQosSessionsQuery,
	voiceQosNodeDigest,
	voiceQosVersionOf,
} from '@app/api/voice/qos/VoiceQosControlClient';
import type {VoiceQosDirection, VoiceQosEnqueuer, VoiceQosScope} from '@app/api/voice/qos/VoiceQosHooks';
import {countVoiceQosPush, type VoiceQosPushMethod, type VoiceQosPushOutcome} from '@app/api/voice/qos/VoiceQosMetrics';
import type {VoiceQosOutbox} from '@app/api/voice/qos/VoiceQosOutbox';
import type {VoiceQosRoomIndex, VoiceQosRoomRef} from '@app/api/voice/qos/VoiceQosRoomIndex';
import type {VoiceQosStreamGuard} from '@app/api/voice/qos/VoiceQosStreamGuard';
import {VOICE_QOS_APPLY_ITEMS_MAX, VOICE_QOS_DIGESTS_USERS_MAX} from '@fluxer/constants/src/VoiceQosConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const VOICE_QOS_SESSION_COALESCE_MS = 250;
const VOICE_QOS_CHANNEL_EDIT_WINDOW_MS = 5_000;
const VOICE_QOS_ROLLING_CHECK_MS = 10_000;
export const VOICE_QOS_FULL_SWEEP_INTERVAL_MS = 10 * 60 * 1000;
const VOICE_QOS_VALID_UNTIL_HORIZON_MS = 2 * VOICE_QOS_FULL_SWEEP_INTERVAL_MS;
const ROLLING_POLL_MS = 1_000;
const VOICE_QOS_RESOLVE_CONCURRENCY = 16;
const SESSIONS_PAGES_MAX = 1_000;
const VALID_UNTIL_KEY = 'voice:fv:qos:valid_until';
const VALID_UNTIL_BATCH = 500;
const ROOM_ACKS_PREFIX = 'voice:fv:qos:room_acks';
const ROOM_ACKS_TTL_SECONDS = 24 * 60 * 60;
const NO_ROOM_LOOKUPS: VoiceQosRoomLookups = {hlc: 0, channels: new Map(), guilds: new Map()};

export interface VoiceQosSessionKey {
	room: string;
	userId: string;
}

export interface VoiceQosResolvedSession {
	claim: VoiceQosClaim;
	validUntil: number | null;
	caps: VoiceQosCapBounds;
}

export interface VoiceQosResolvedRoom {
	policy: VoiceQosRoomPolicy;
	digest: string;
}

export interface VoiceQosResolvedNode {
	policy: VoiceQosNodePolicy;
}

export interface VoiceQosRoomLookups {
	hlc: number;
	channels: ReadonlyMap<string, {bitrate: number | null}>;
	guilds: ReadonlyMap<string, {features: ReadonlySet<string>}>;
}

export interface VoiceQosRoomAck {
	digest: string;
	epoch: number;
}

export interface VoiceQosStoredRoomAck {
	digest: string;
	epoch: number | null;
}

export interface VoiceQosPolicyResolver {
	lookupRooms(rooms: ReadonlyArray<string>): Promise<VoiceQosRoomLookups>;
	resolveSession(
		key: VoiceQosSessionKey,
		epoch: number | undefined,
		lookups: VoiceQosRoomLookups,
	): Promise<VoiceQosResolvedSession | null>;
	resolveRoom(
		room: string,
		epoch: number | undefined,
		lookups: VoiceQosRoomLookups,
	): Promise<VoiceQosResolvedRoom | null>;
	resolveNode(node: VoiceQosNodeRef): Promise<VoiceQosResolvedNode | null>;
}

export interface VoiceQosNodeDirectory {
	qosNodes(): Promise<Array<VoiceQosNodeRef>>;
	channelRoom(channelId: string, guildId: string | null): Promise<VoiceQosRoomRef | null>;
}

export interface VoiceQosTimers {
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
	sleep(delayMs: number): Promise<void>;
	now(): number;
}

export const SYSTEM_VOICE_QOS_TIMERS: VoiceQosTimers = {
	setTimeout: (callback, delayMs) => {
		const handle = setTimeout(callback, delayMs);
		handle.unref?.();
		return handle;
	},
	clearTimeout: (handle) => clearTimeout(handle as ReturnType<typeof setTimeout>),
	sleep: (delayMs) => new Promise((resolve) => setTimeout(resolve, delayMs)),
	now: () => Date.now(),
};

export type VoiceQosDelivery = 'batched' | 'immediate';

export type VoiceQosRoomPushMode = 'changed' | 'forced';

export interface VoiceQosSessionPushResult {
	items: Array<VoiceQosApplyItem>;
	digests: Map<string, string>;
	settled: ReadonlySet<string>;
}

export interface VoiceQosPushOutcomeCounts {
	pushed: number;
	unchanged: number;
	failed: number;
}

interface ScopeRun {
	scope: VoiceQosScope;
	epoch: number | undefined;
	running: Promise<void>;
	again: {scope: VoiceQosScope; epoch: number | undefined; done: Promise<void>; release: () => void} | null;
}

interface ChannelWindow {
	until: number;
	trailing: {scope: VoiceQosScope; epoch: number | undefined} | null;
	handle: unknown;
}

interface NodeBatch {
	node: VoiceQosNodeRef;
	items: Map<string, VoiceQosApplyItem>;
	handle: unknown;
	flushed: Promise<void>;
	release: () => void;
}

interface DigestWait {
	room: string;
	userId: string;
	digest: string;
}

interface ObservedDigests {
	digests: Map<string, Array<string>>;
	unreachable: Set<string>;
}

type ControlPort = Pick<VoiceQosControlClient, 'apply' | 'setRoom' | 'setNode' | 'sessions' | 'digests' | 'summary'>;

function scopeKey(scope: VoiceQosScope): string {
	switch (scope.kind) {
		case 'user':
			return `user:${scope.userId}`;
		case 'guild':
			return `guild:${scope.guildId}`;
		case 'channel':
			return `channel:${scope.channelId}`;
		case 'everyone':
			return `everyone:${scope.direction}`;
		case 'session':
			return `session:${scope.regionId}:${scope.serverId}:${scope.room}:${scope.userId}`;
	}
}

function maxEpoch(left: number | undefined, right: number | undefined): number | undefined {
	if (left === undefined) return right;
	if (right === undefined) return left;
	return Math.max(left, right);
}

function nodeId(node: VoiceQosNodeRef): string {
	return `${node.regionId}\u0000${node.serverId}`;
}

export function voiceQosSessionId(room: string, userId: string): string {
	return `${room}\u0000${userId}`;
}

export function voiceQosAckMarker(digest: string, epoch: number): string {
	return `${digest}|${epoch}`;
}

function parseVoiceQosAckMarker(raw: string): VoiceQosStoredRoomAck {
	const split = raw.lastIndexOf('|');
	if (split < 0) return {digest: raw, epoch: null};
	const epoch = Number(raw.slice(split + 1));
	return {digest: raw.slice(0, split), epoch: Number.isSafeInteger(epoch) && epoch >= 0 ? epoch : null};
}

function deferred(): {promise: Promise<void>; release: () => void} {
	let release: () => void = () => {};
	const promise = new Promise<void>((resolve) => {
		release = resolve;
	});
	return {promise, release};
}

function outcomeOf(result: FluxerVoiceControlResult<unknown>): VoiceQosPushOutcome {
	if (result.status === 'ok') return 'ok';
	if (result.serverMissing === true) return 'server_missing';
	return result.errorCode === 'unsupported' ? 'unsupported' : 'failed';
}

function groupByNode(rooms: ReadonlyArray<VoiceQosRoomRef>): Array<{node: VoiceQosNodeRef; rooms: Array<string>}> {
	const grouped = new Map<string, {node: VoiceQosNodeRef; rooms: Array<string>}>();
	for (const ref of rooms) {
		const node = {regionId: ref.regionId, serverId: ref.serverId};
		const group = grouped.get(nodeId(node)) ?? {node, rooms: []};
		if (!group.rooms.includes(ref.room)) group.rooms.push(ref.room);
		grouped.set(nodeId(node), group);
	}
	return [...grouped.values()];
}

function digestRequests(waits: ReadonlyArray<DigestWait>): Array<Array<VoiceQosDigestsRoom>> {
	const byRoom = new Map<string, Array<string>>();
	for (const wait of waits) {
		const users = byRoom.get(wait.room) ?? [];
		users.push(wait.userId);
		byRoom.set(wait.room, users);
	}
	const requests: Array<Array<VoiceQosDigestsRoom>> = [];
	let current: Array<VoiceQosDigestsRoom> = [];
	let size = 0;
	for (const [room, users] of byRoom) {
		for (let offset = 0; offset < users.length; ) {
			const take = Math.min(users.length - offset, VOICE_QOS_DIGESTS_USERS_MAX - size);
			current.push({room, user_ids: users.slice(offset, offset + take)});
			offset += take;
			size += take;
			if (size === VOICE_QOS_DIGESTS_USERS_MAX) {
				requests.push(current);
				current = [];
				size = 0;
			}
		}
	}
	if (size > 0) requests.push(current);
	return requests;
}

function observeDigest(observed: ObservedDigests, room: string, userId: string, digest: string): void {
	const id = voiceQosSessionId(room, userId);
	const digests = observed.digests.get(id) ?? [];
	digests.push(digest);
	observed.digests.set(id, digests);
}

function voiceQosSessionStale(rows: ReadonlyArray<Pick<VoiceQosSessionRow, 'digest'>>, claim: VoiceQosClaim) {
	const digest = voiceQosNodeDigest(claim.dg);
	return rows.some((row) => row.digest !== digest);
}

export class VoiceQosValidUntilSchedule {
	constructor(
		private readonly kvClient: IKVProvider,
		private readonly now: () => number = () => Date.now(),
	) {}

	async schedule(node: VoiceQosNodeRef, key: VoiceQosSessionKey, atMs: number): Promise<void> {
		if (atMs - this.now() > VOICE_QOS_VALID_UNTIL_HORIZON_MS) return;
		await this.kvClient.zadd(VALID_UNTIL_KEY, atMs, sessionMember(node, key));
	}

	async cancel(node: VoiceQosNodeRef, key: VoiceQosSessionKey): Promise<void> {
		await this.kvClient.zrem(VALID_UNTIL_KEY, sessionMember(node, key));
	}

	async takeDue(nowMs: number): Promise<Array<Extract<VoiceQosScope, {kind: 'session'}>>> {
		const members = await this.kvClient.zrangebyscore(VALID_UNTIL_KEY, '-inf', nowMs, 'LIMIT', 0, VALID_UNTIL_BATCH);
		const due: Array<Extract<VoiceQosScope, {kind: 'session'}>> = [];
		for (const member of members) {
			if ((await this.kvClient.zrem(VALID_UNTIL_KEY, member)) === 0) continue;
			const parsed = parseSessionMember(member);
			if (parsed !== null) due.push(parsed);
		}
		return due;
	}
}

function sessionMember(node: VoiceQosNodeRef, key: VoiceQosSessionKey): string {
	return JSON.stringify([node.regionId, node.serverId, key.room, key.userId]);
}

function parseSessionMember(member: string): Extract<VoiceQosScope, {kind: 'session'}> | null {
	try {
		const value: unknown = JSON.parse(member);
		if (!Array.isArray(value) || value.length !== 4 || !value.every((part) => typeof part === 'string')) return null;
		const [regionId, serverId, room, userId] = value as [string, string, string, string];
		return {kind: 'session', regionId, serverId, room, userId};
	} catch {
		return null;
	}
}

export function parseVoiceQosRoomAcks(markers: Readonly<Record<string, string>>): Map<string, VoiceQosStoredRoomAck> {
	return new Map(Object.entries(markers).map(([room, marker]) => [room, parseVoiceQosAckMarker(marker)]));
}

function voiceQosRoomAcksKey(serverId: string): string {
	return `${ROOM_ACKS_PREFIX}:${serverId}`;
}

export class VoiceQosRoomAcks {
	constructor(private readonly kvClient: IKVProvider) {}

	markers(node: VoiceQosNodeRef): Promise<Record<string, string>> {
		return this.kvClient.hgetall(voiceQosRoomAcksKey(node.serverId));
	}

	async ack(
		node: VoiceQosNodeRef,
		acks: ReadonlyMap<string, VoiceQosRoomAck>,
		seen: Readonly<Record<string, string>>,
	): Promise<void> {
		if (acks.size === 0) return;
		const key = voiceQosRoomAcksKey(node.serverId);
		const current = await this.kvClient.hgetall(key);
		const fields: Record<string, string> = {};
		for (const [room, ack] of acks) {
			if (current[room] === seen[room]) fields[room] = voiceQosAckMarker(ack.digest, ack.epoch);
		}
		if (Object.keys(fields).length === 0) return;
		await this.kvClient.hset(key, fields);
		await this.kvClient.expire(key, ROOM_ACKS_TTL_SECONDS);
	}

	async forget(node: VoiceQosNodeRef, rooms?: ReadonlyArray<string>): Promise<void> {
		const key = voiceQosRoomAcksKey(node.serverId);
		if (rooms === undefined) {
			await this.kvClient.del(key);
			return;
		}
		if (rooms.length > 0) await this.kvClient.hdel(key, ...rooms);
	}
}

export class VoiceQosPush implements VoiceQosEnqueuer {
	private readonly runs = new Map<string, ScopeRun>();
	private readonly channelWindows = new Map<string, ChannelWindow>();
	private readonly batches = new Map<string, NodeBatch>();

	constructor(
		private readonly control: ControlPort,
		private readonly outbox: Pick<VoiceQosOutbox, 'enqueue' | 'settle'>,
		private readonly resolver: VoiceQosPolicyResolver,
		private readonly directory: VoiceQosNodeDirectory,
		private readonly roomIndex: Pick<VoiceQosRoomIndex, 'roomsOfUser' | 'roomsOfGuild'>,
		private readonly validUntil: Pick<VoiceQosValidUntilSchedule, 'schedule'>,
		private readonly roomAcks: Pick<VoiceQosRoomAcks, 'ack' | 'markers' | 'forget'>,
		private readonly streams: Pick<VoiceQosStreamGuard, 'afterApply'>,
		private readonly timers: VoiceQosTimers = SYSTEM_VOICE_QOS_TIMERS,
	) {}

	async enqueue(scope: VoiceQosScope, epoch?: number): Promise<void> {
		if (scope.kind === 'channel' && scope.channelEdit) {
			this.enqueueChannelEdit(scope, epoch);
			return;
		}
		await this.coalesce(scope, epoch);
	}

	async flush(): Promise<void> {
		for (const window of this.channelWindows.values()) {
			this.timers.clearTimeout(window.handle);
			if (window.trailing !== null) await this.coalesce(window.trailing.scope, window.trailing.epoch);
		}
		this.channelWindows.clear();
		await Promise.all([...this.runs.values()].map((run) => run.again?.done ?? run.running));
		await Promise.all([...this.batches.keys()].map((id) => this.flushBatch(id)));
	}

	private coalesce(scope: VoiceQosScope, epoch: number | undefined): Promise<void> {
		const key = scopeKey(scope);
		const current = this.runs.get(key);
		if (current === undefined) return this.start(key, scope, epoch);
		if (current.again === null) {
			const {promise, release} = deferred();
			current.again = {scope, epoch, done: promise, release};
		} else {
			current.again.scope = scope;
			current.again.epoch = maxEpoch(current.again.epoch, epoch);
		}
		return current.again.done;
	}

	private start(key: string, scope: VoiceQosScope, epoch: number | undefined): Promise<void> {
		const run: ScopeRun = {scope, epoch, running: Promise.resolve(), again: null};
		run.running = this.run(scope, epoch, 'batched')
			.then(
				() => undefined,
				(error: unknown) => {
					Logger.warn({error, scope: scope.kind}, 'fluxer_voice qos fan-out failed');
				},
			)
			.finally(() => {
				if (this.runs.get(key) !== run) return;
				this.runs.delete(key);
				const again = run.again;
				if (again === null) return;
				void this.start(key, again.scope, again.epoch).then(again.release);
			});
		this.runs.set(key, run);
		return run.running;
	}

	private enqueueChannelEdit(scope: Extract<VoiceQosScope, {kind: 'channel'}>, epoch: number | undefined): void {
		const key = scopeKey(scope);
		const window = this.channelWindows.get(key);
		if (window !== undefined && this.timers.now() < window.until) {
			window.trailing = {scope, epoch: maxEpoch(window.trailing?.epoch, epoch)};
			return;
		}
		void this.coalesce(scope, epoch);
		this.openChannelWindow(key);
	}

	private openChannelWindow(key: string): void {
		const window: ChannelWindow = {
			until: this.timers.now() + VOICE_QOS_CHANNEL_EDIT_WINDOW_MS,
			trailing: null,
			handle: null,
		};
		window.handle = this.timers.setTimeout(() => {
			if (this.channelWindows.get(key) !== window) return;
			this.channelWindows.delete(key);
			if (window.trailing === null) return;
			this.openChannelWindow(key);
			void this.coalesce(window.trailing.scope, window.trailing.epoch);
		}, VOICE_QOS_CHANNEL_EDIT_WINDOW_MS);
		this.channelWindows.set(key, window);
	}

	async run(
		scope: VoiceQosScope,
		epoch: number | undefined,
		delivery: VoiceQosDelivery = 'immediate',
	): Promise<VoiceQosPushOutcomeCounts> {
		const counts: VoiceQosPushOutcomeCounts = {pushed: 0, unchanged: 0, failed: 0};
		switch (scope.kind) {
			case 'user': {
				for (const {node, rooms} of groupByNode(await this.roomIndex.roomsOfUser(scope.userId))) {
					const pages = await mapWithConcurrency(rooms, VOICE_QOS_RESOLVE_CONCURRENCY, (room) =>
						this.listSessions(node, {room, user_id: scope.userId}),
					);
					const rows = pages.filter((page): page is Array<VoiceQosSessionRow> => page !== null);
					if (rows.length > 0) await this.pushSessions(node, rows.flat(), epoch, counts, delivery);
				}
				break;
			}
			case 'guild': {
				for (const {node, rooms} of groupByNode(await this.roomIndex.roomsOfGuild(scope.guildId))) {
					for (const room of rooms) await this.pushRoomScope(node, room, epoch, counts, delivery);
				}
				break;
			}
			case 'channel': {
				const ref = await this.directory.channelRoom(scope.channelId, scope.guildId);
				if (ref !== null) {
					const node = {regionId: ref.regionId, serverId: ref.serverId};
					await this.pushRoomScope(node, ref.room, epoch, counts, delivery);
				}
				break;
			}
			case 'session': {
				const node = {regionId: scope.regionId, serverId: scope.serverId};
				const rows = await this.listSessions(node, {room: scope.room, user_id: scope.userId});
				if (rows !== null) await this.pushSessions(node, rows, epoch, counts, delivery);
				break;
			}
			case 'everyone':
				await this.pushEveryone(scope.direction, epoch, counts);
				break;
		}
		return counts;
	}

	async pushNodePolicies(direction: VoiceQosDirection, nodes?: ReadonlyArray<VoiceQosNodeRef>): Promise<void> {
		const targets = nodes ?? (await this.directory.qosNodes());
		if (direction === 'lower') {
			await Promise.all(targets.map((node) => this.pushNodePolicy(node)));
			return;
		}
		for (const node of targets) {
			const pushed = await this.pushNodePolicy(node);
			if (pushed !== null) await this.awaitNodeVersion(node, pushed);
		}
	}

	async pushNodePolicy(node: VoiceQosNodeRef): Promise<VoiceQosNodePolicy | null> {
		const resolved = await this.resolver.resolveNode(node);
		if (resolved === null) return null;
		const result = await this.timed('qos_set_node', () => this.control.setNode(node, resolved.policy));
		return result.status === 'ok' ? resolved.policy : null;
	}

	async pushRoomPolicy(node: VoiceQosNodeRef, room: string, epoch: number | undefined): Promise<boolean> {
		const seen = await this.roomAcks.markers(node);
		return (await this.pushRoomPolicies(node, [room], epoch, seen, 'forced')) === 1;
	}

	async pushRoomPolicies(
		node: VoiceQosNodeRef,
		rooms: ReadonlyArray<string>,
		epoch: number | undefined,
		seen: Readonly<Record<string, string>>,
		mode: VoiceQosRoomPushMode,
	): Promise<number> {
		if (rooms.length === 0) return 0;
		const acked = parseVoiceQosRoomAcks(seen);
		const lookups = await this.resolver.lookupRooms(rooms);
		const acks = new Map<string, VoiceQosRoomAck>();
		const failed: Array<string> = [];
		const pushed = await mapWithConcurrency(rooms, VOICE_QOS_RESOLVE_CONCURRENCY, async (room) => {
			const resolved = await this.resolver.resolveRoom(room, epoch, lookups);
			if (resolved === null) return false;
			const ack = {digest: resolved.digest, epoch: resolved.policy.rv[0]};
			if (mode === 'changed' && resolved.digest === acked.get(room)?.digest) {
				acks.set(room, ack);
				return false;
			}
			const result = await this.timed('qos_set_room', () => this.control.setRoom(node, resolved.policy));
			if (result.status !== 'ok') {
				failed.push(room);
				return false;
			}
			if (!result.value.applied) return false;
			acks.set(room, ack);
			return true;
		});
		await this.roomAcks.forget(node, failed);
		await this.roomAcks.ack(node, acks, seen);
		return pushed.filter((applied) => applied).length;
	}

	async pushSessions(
		node: VoiceQosNodeRef,
		rows: ReadonlyArray<VoiceQosSessionRow>,
		epoch: number | undefined,
		counts: VoiceQosPushOutcomeCounts = {pushed: 0, unchanged: 0, failed: 0},
		delivery: VoiceQosDelivery = 'immediate',
	): Promise<VoiceQosSessionPushResult> {
		const digests = new Map<string, string>();
		const sessions = new Map<string, {key: VoiceQosSessionKey; rows: Array<VoiceQosSessionRow>}>();
		for (const row of rows) {
			const id = voiceQosSessionId(row.room, row.user_id);
			const session = sessions.get(id) ?? {key: {room: row.room, userId: row.user_id}, rows: []};
			session.rows.push(row);
			sessions.set(id, session);
		}
		const lookups =
			sessions.size === 0
				? NO_ROOM_LOOKUPS
				: await this.resolver.lookupRooms([...new Set(rows.map((row) => row.room))]);
		const resolved = await mapWithConcurrency(
			[...sessions.values()],
			VOICE_QOS_RESOLVE_CONCURRENCY,
			async (session) => {
				const result = await this.resolver.resolveSession(session.key, epoch, lookups);
				if (result === null) return null;
				if (result.validUntil !== null) await this.validUntil.schedule(node, session.key, result.validUntil);
				digests.set(voiceQosSessionId(session.key.room, session.key.userId), voiceQosNodeDigest(result.claim.dg));
				if (!voiceQosSessionStale(session.rows, result.claim)) {
					counts.unchanged += 1;
					return null;
				}
				const item: VoiceQosApplyItem = {
					room: session.key.room,
					user_id: session.key.userId,
					qos: result.claim,
					caps: result.caps,
				};
				return item;
			},
		);
		const items = resolved.filter((item): item is VoiceQosApplyItem => item !== null);
		let settled: ReadonlySet<string> = new Set();
		if (delivery === 'immediate') settled = await this.applyItems(node, items, counts);
		else await this.batch(node, items, counts);
		return {items, digests, settled};
	}

	async applyItems(
		node: VoiceQosNodeRef,
		items: ReadonlyArray<VoiceQosApplyItem>,
		counts: VoiceQosPushOutcomeCounts = {pushed: 0, unchanged: 0, failed: 0},
	): Promise<ReadonlySet<string>> {
		const applied: Array<VoiceQosApplyItem> = [];
		const settled = new Set<string>();
		const send = async (part: ReadonlyArray<VoiceQosApplyItem>) => {
			const result = await this.timed('qos_apply', () => this.control.apply(node, part));
			if (result.status !== 'ok') return result;
			for (const [index, item] of part.entries()) {
				const row = result.value.results[index];
				if (row === undefined || row.room !== item.room || row.user_id !== item.user_id) continue;
				if (row.outcome !== 'applied' || row.digests === undefined || row.digests.length === 0) continue;
				const expected = voiceQosNodeDigest(item.qos.dg);
				if (row.digests.every((digest) => digest === expected)) {
					settled.add(voiceQosSessionId(item.room, item.user_id));
				}
			}
			return result;
		};
		for (let start = 0; start < items.length; start += VOICE_QOS_APPLY_ITEMS_MAX) {
			const batch = items.slice(start, start + VOICE_QOS_APPLY_ITEMS_MAX);
			const results = await applyVoiceQosItems(batch, send);
			for (const [index, item] of batch.entries()) {
				switch (results[index]) {
					case 'unsupported':
						break;
					case 'applied':
						applied.push(item);
						counts.pushed += 1;
						await this.outbox.settle(node, item);
						break;
					case 'pending':
						counts.pushed += 1;
						await this.outbox.settle(node, item);
						break;
					case 'rejected':
						counts.failed += 1;
						break;
					default:
						counts.failed += 1;
						await this.outbox.enqueue(node, item);
				}
			}
		}
		await this.streams.afterApply(node, applied);
		return settled;
	}

	async listSessions(node: VoiceQosNodeRef, query: VoiceQosSessionsQuery): Promise<Array<VoiceQosSessionRow> | null> {
		const rows: Array<VoiceQosSessionRow> = [];
		let cursor: string | undefined;
		for (let page = 0; page < SESSIONS_PAGES_MAX; page += 1) {
			const result = await this.control.sessions(node, {
				...query,
				include_dm: true,
				...(cursor !== undefined && {cursor}),
			});
			if (result.status === 'error') return null;
			rows.push(...result.value.sessions);
			cursor = result.value.next_cursor;
			if (cursor === undefined) return rows;
		}
		return rows;
	}

	private async batch(
		node: VoiceQosNodeRef,
		items: ReadonlyArray<VoiceQosApplyItem>,
		counts: VoiceQosPushOutcomeCounts,
	): Promise<void> {
		if (items.length === 0) return;
		const id = nodeId(node);
		let batch = this.batches.get(id);
		if (batch === undefined) {
			const {promise, release} = deferred();
			const created: NodeBatch = {node, items: new Map(), handle: null, flushed: promise, release};
			created.handle = this.timers.setTimeout(() => {
				void this.flushBatch(id);
			}, VOICE_QOS_SESSION_COALESCE_MS);
			this.batches.set(id, created);
			batch = created;
		}
		for (const item of items) {
			const key = voiceQosSessionId(item.room, item.user_id);
			const queued = batch.items.get(key);
			if (queued === undefined || compareVoiceQosVersion(item.qos.ver, queued.qos.ver) >= 0) {
				batch.items.set(key, item);
			}
		}
		counts.pushed += items.length;
		await batch.flushed;
	}

	private async flushBatch(id: string): Promise<void> {
		const batch = this.batches.get(id);
		if (batch === undefined) return;
		this.batches.delete(id);
		this.timers.clearTimeout(batch.handle);
		try {
			await this.applyItems(batch.node, [...batch.items.values()]);
		} catch (error) {
			Logger.warn({error, serverId: batch.node.serverId}, 'fluxer_voice qos batched push failed');
		} finally {
			batch.release();
		}
	}

	private async pushRoomScope(
		node: VoiceQosNodeRef,
		room: string,
		epoch: number | undefined,
		counts: VoiceQosPushOutcomeCounts,
		delivery: VoiceQosDelivery,
	): Promise<void> {
		await this.pushRoomPolicy(node, room, epoch);
		const rows = await this.listSessions(node, {room});
		if (rows !== null) await this.pushSessions(node, rows, epoch, counts, delivery);
	}

	private async pushEveryone(
		direction: VoiceQosDirection,
		epoch: number | undefined,
		counts: VoiceQosPushOutcomeCounts,
	): Promise<void> {
		const nodes = await this.directory.qosNodes();
		const pushNode = async (node: VoiceQosNodeRef): Promise<VoiceQosSessionPushResult | null> => {
			const rows = await this.listSessions(node, {});
			if (rows === null) return null;
			const rooms = [...new Set(rows.map((row) => row.room))];
			await this.pushRoomPolicies(node, rooms, epoch, await this.roomAcks.markers(node), 'changed');
			return this.pushSessions(node, rows, epoch, counts, 'immediate');
		};
		if (direction === 'lower') {
			await Promise.all(nodes.map(pushNode));
			return;
		}
		for (const node of nodes) {
			const pushed = await pushNode(node);
			if (pushed !== null) await this.awaitSessionDigests(node, pushed.items, pushed.settled);
		}
	}

	private async awaitSessionDigests(
		node: VoiceQosNodeRef,
		items: ReadonlyArray<VoiceQosApplyItem>,
		settled: ReadonlySet<string>,
	): Promise<void> {
		const waiting = new Map<string, DigestWait>();
		for (const item of items) {
			const id = voiceQosSessionId(item.room, item.user_id);
			if (!settled.has(id)) {
				waiting.set(id, {room: item.room, userId: item.user_id, digest: voiceQosNodeDigest(item.qos.dg)});
			}
		}
		const deadline = this.timers.now() + VOICE_QOS_ROLLING_CHECK_MS;
		while (waiting.size > 0 && this.timers.now() < deadline) {
			const observed = await this.observeDigests(node, [...waiting.values()]);
			if (observed !== null) {
				for (const [id, wait] of waiting) {
					if (observed.unreachable.has(wait.room)) continue;
					const digests = observed.digests.get(id) ?? [];
					if (digests.every((digest) => digest === wait.digest)) waiting.delete(id);
				}
			}
			if (waiting.size === 0) return;
			await this.timers.sleep(ROLLING_POLL_MS);
		}
	}

	private async observeDigests(
		node: VoiceQosNodeRef,
		waits: ReadonlyArray<DigestWait>,
	): Promise<ObservedDigests | null> {
		const observed: ObservedDigests = {digests: new Map(), unreachable: new Set()};
		for (const request of digestRequests(waits)) {
			const result = await this.control.digests(node, request);
			if (result.status === 'error') {
				if (result.errorCode !== 'unsupported') return null;
				return this.observeRoomDigests(node, [...new Set(waits.map((wait) => wait.room))]);
			}
			for (const row of result.value.sessions) observeDigest(observed, row.room, row.user_id, row.digest);
			for (const room of result.value.unreachable) observed.unreachable.add(room);
		}
		return observed;
	}

	private async observeRoomDigests(node: VoiceQosNodeRef, rooms: ReadonlyArray<string>): Promise<ObservedDigests> {
		const observed: ObservedDigests = {digests: new Map(), unreachable: new Set()};
		const pages = await mapWithConcurrency(rooms, VOICE_QOS_RESOLVE_CONCURRENCY, (room) =>
			this.listSessions(node, {room}),
		);
		for (const [index, rows] of pages.entries()) {
			if (rows === null) {
				observed.unreachable.add(rooms[index]!);
				continue;
			}
			for (const row of rows) observeDigest(observed, row.room, row.user_id, row.digest);
		}
		return observed;
	}

	private async awaitNodeVersion(node: VoiceQosNodeRef, pushed: VoiceQosNodePolicy): Promise<void> {
		const deadline = this.timers.now() + VOICE_QOS_ROLLING_CHECK_MS;
		while (this.timers.now() < deadline) {
			const summary = await this.control.summary(node);
			if (
				summary.status === 'ok' &&
				compareVoiceQosVersion(voiceQosVersionOf(summary.value.node_policy.version), pushed.nv) >= 0
			) {
				return;
			}
			await this.timers.sleep(ROLLING_POLL_MS);
		}
	}

	private async timed<T>(
		method: VoiceQosPushMethod,
		send: () => Promise<FluxerVoiceControlResult<T>>,
	): Promise<FluxerVoiceControlResult<T>> {
		const started = performance.now();
		const result = await send();
		countVoiceQosPush(method, outcomeOf(result), (performance.now() - started) / 1000);
		return result;
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {type ChannelID, createGuildID, type GuildID, type MessageID, type UserID} from '@app/api/BrandedTypes';
import {executeEach} from '@app/api/database/CassandraQueryExecution';
import type {PreparedQuery} from '@app/api/database/CassandraTypes';
import type {RecentMentionRow} from '@app/api/database/types/UserTypes';
import {Logger} from '@app/api/Logger';
import {type BulkMentionEvent, fetchReadStateRow, planBulkMentionCount} from '@app/api/read_state/ReadStateRepository';
import {RecentMentions} from '@app/api/Tables';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {
	mentionFanoutBudget,
	newWindowHealth,
	readCost,
	timed,
	type WindowHealth,
	writeCost,
} from '@app/api/worker/tasks/MentionFanoutBudget';
import {
	type AudienceEntry,
	isLive,
	type MentionFanoutEvent,
	type MentionFanoutGuildState,
	type MentionFanoutProgress,
	MentionFanoutRegistry,
} from '@app/api/worker/tasks/MentionFanoutRegistry';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerDependencies} from '@app/api/worker/WorkerDependencies';
import {registerCounter, registerGauge, registerHistogram} from '@fluxer/hono/src/middleware/Metrics';
import {generateSnowflake, snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {WorkerTaskHandler, WorkerTaskHelpers} from '@pkgs/worker/src/contracts/WorkerTask';
import {seconds} from 'itty-time';
import {z} from 'zod';

const SLICE_MEMBERS = 256;
const MAX_WINDOW_EVENTS = 16;
const STATEMENT_CONCURRENCY = 32;
const JOB_BUDGET_MS = 8000;
const LEASE_SECONDS = 60;
const LEASE_RENEW_MS = 10_000;
const LEASE_SAFETY_MS = 20_000;
const MAX_LOCAL_RUNNERS = 4;
const SHADOW_SAMPLE_PER_SLICE = 8;
const RECENT_MENTION_TTL_SECONDS = seconds('7 days');
const MIN_REMAINING_TTL_SECONDS = seconds('1 hour');
const MAX_EVENT_AGE_MS = 6 * 86_400_000;
const END_OF_RING = -1n;

export class LeaseLostError extends Error {
	constructor() {
		super('Guild mention runner lost its lease');
		this.name = 'LeaseLostError';
	}
}

const PayloadSchema = z.object({guildId: z.string()});

const rowsWritten = registerCounter(
	'fluxer_api_mention_fanout_rows_total',
	'Rows the guild mention runner wrote, by table',
);
const slicesTotal = registerCounter(
	'fluxer_api_mention_fanout_slices_total',
	'Guild mention runner slices, by outcome',
);
const eventsFinished = registerCounter(
	'fluxer_api_mention_fanout_events_finished_total',
	'Bulk mentions finished, by outcome',
);
const shadowRows = registerCounter(
	'fluxer_api_mention_fanout_shadow_rows_total',
	'Rows the shadow runner would have written',
);
const shadowMismatches = registerCounter(
	'fluxer_api_mention_fanout_shadow_mismatch_total',
	'Shadow samples that differ from what the paced path stored, by kind',
);
const lagSeconds = registerHistogram(
	'fluxer_api_mention_fanout_lag_seconds',
	'Time from a bulk mention being sent to the end of its run',
	[1, 5, 15, 60, 300, 900, 1800, 3600, 7200, 21600, 86400],
);
let localRunners = 0;
registerGauge(
	'fluxer_api_mention_fanout_local_runners',
	'Guild mention runners active in this process',
	() => localRunners,
);

export class Lease {
	private validUntil: number;
	private lost = false;
	private renewing = false;
	private readonly timer: NodeJS.Timeout;

	private constructor(
		private readonly kv: IKVProvider,
		private readonly key: string,
		private readonly token: string,
		sentAt: number,
	) {
		this.validUntil = sentAt + LEASE_SECONDS * 1000;
		this.timer = setInterval(() => void this.renew(), LEASE_RENEW_MS);
		this.timer.unref();
	}

	static async acquire(kv: IKVProvider, key: string): Promise<Lease | null> {
		const token = randomUUID();
		const sentAt = performance.now();
		if (!(await kv.acquireLock(key, token, LEASE_SECONDS))) return null;
		return new Lease(kv, key, token, sentAt);
	}

	assertHeld(): void {
		if (this.lost || performance.now() > this.validUntil - LEASE_SAFETY_MS) throw new LeaseLostError();
	}

	async release(): Promise<void> {
		clearInterval(this.timer);
		if (this.lost) return;
		this.lost = true;
		await this.kv.releaseLock(this.key, this.token).catch(() => false);
	}

	private async renew(): Promise<void> {
		if (this.renewing || this.lost) return;
		this.renewing = true;
		const sentAt = performance.now();
		try {
			if (await this.kv.extendLock(this.key, this.token, LEASE_SECONDS)) {
				this.validUntil = sentAt + LEASE_SECONDS * 1000;
			} else {
				this.lost = true;
			}
		} catch (error) {
			Logger.warn({error, key: this.key}, 'Could not renew a guild mention runner lease');
		} finally {
			this.renewing = false;
		}
	}
}

interface Sources {
	everyone: boolean;
	role: boolean;
	userIds: ReadonlySet<bigint>;
}

interface WindowEvent {
	event: MentionFanoutEvent;
	sources: Sources;
	entries: Array<AudienceEntry>;
}

interface MemberEntry {
	event: MentionFanoutEvent;
	direct: boolean;
	role: boolean;
	everyone: boolean;
}

interface CountedMention {
	userId: UserID;
	event: MentionFanoutEvent;
	isEveryone: boolean;
	isRole: boolean;
}

function messageTimeMs(messageId: MessageID): number {
	return snowflakeToDate(messageId).getTime();
}

function remainingTtlSeconds(messageId: MessageID, nowMs: number): number {
	return RECENT_MENTION_TTL_SECONDS - Math.ceil((nowMs - messageTimeMs(messageId)) / 1000);
}

async function currentSources(deps: WorkerDependencies, event: MentionFanoutEvent): Promise<Sources | null> {
	const message = await deps.channelRepository.messages.getMessage(event.channelId, event.messageId);
	if (!message) return null;
	const sources: Sources = {
		everyone: (event.mentionEveryone || event.mentionHere) && message.mentionEveryone,
		role: event.roleIds.some((roleId) => message.mentionedRoleIds.has(roleId)),
		userIds: new Set(event.userIds.filter((userId) => message.mentionedUserIds.has(userId))),
	};
	return sources.everyone || sources.role || sources.userIds.size > 0 ? sources : null;
}

function firstChunkAfter(chunkEnds: ReadonlyArray<bigint>, cursor: bigint): number {
	let low = 0;
	let high = chunkEnds.length;
	while (low < high) {
		const middle = (low + high) >> 1;
		if (chunkEnds[middle]! <= cursor) low = middle + 1;
		else high = middle;
	}
	return low;
}

class ChunkCache {
	private readonly chunks = new Map<string, Promise<Array<AudienceEntry>>>();

	constructor(private readonly registry: MentionFanoutRegistry) {}

	get(event: MentionFanoutEvent, chunk: number): Promise<Array<AudienceEntry>> {
		const key = `${event.messageId}:${chunk}`;
		let found = this.chunks.get(key);
		if (!found) {
			found = this.registry.readChunk(event.guildId, event.messageId, chunk);
			this.chunks.set(key, found);
			found.catch(() => this.chunks.delete(key));
		}
		return found;
	}
}

function hasEntriesAfter(event: MentionFanoutEvent, cursor: bigint): boolean {
	return firstChunkAfter(event.chunkEnds, cursor) < event.chunkEnds.length;
}

function isExhausted(event: MentionFanoutEvent, cursor: bigint): boolean {
	if (event.wrapped) return cursor >= event.startCursor || !hasEntriesAfter(event, cursor);
	if (hasEntriesAfter(event, cursor)) return false;
	return event.startCursor === 0n || event.chunkEnds.length === 0;
}

async function resolveWindow(
	cursor: bigint,
	events: ReadonlyArray<{event: MentionFanoutEvent; sources: Sources}>,
	cache: ChunkCache,
): Promise<{windowEvents: Array<WindowEvent>; end: bigint}> {
	let end = END_OF_RING;
	const located = events.map(({event, sources}) => {
		const chunk = firstChunkAfter(event.chunkEnds, cursor);
		const limits = [
			...(chunk < event.chunkEnds.length ? [event.chunkEnds[chunk]!] : []),
			...(event.wrapped ? [event.startCursor] : []),
		];
		for (const limit of limits) if (end === END_OF_RING || limit < end) end = limit;
		return {event, sources, chunk};
	});
	const windowEvents = await Promise.all(
		located.map(async ({event, sources, chunk}) => {
			if (chunk >= event.chunkEnds.length) return {event, sources, entries: []};
			const entries = (await cache.get(event, chunk)).filter(
				(entry) => entry.userId > cursor && (end === END_OF_RING || entry.userId <= end),
			);
			return {event, sources, entries};
		}),
	);
	return {windowEvents, end};
}

function mergeMembers(windowEvents: ReadonlyArray<WindowEvent>): Array<[UserID, Array<MemberEntry>]> {
	const members = new Map<UserID, Array<MemberEntry>>();
	for (const {event, sources, entries} of windowEvents) {
		for (const entry of entries) {
			const direct = entry.direct && sources.userIds.has(entry.userId);
			const role = entry.role && sources.role;
			const everyone = entry.everyone && sources.everyone;
			if (!direct && !role && !everyone) continue;
			let list = members.get(entry.userId);
			if (!list) {
				list = [];
				members.set(entry.userId, list);
			}
			list.push({event, direct, role, everyone});
		}
	}
	return [...members].sort(([a], [b]) => (a < b ? -1 : Number(a > b)));
}

async function countedMentions(
	deps: WorkerDependencies,
	guildId: GuildID,
	slice: ReadonlyArray<[UserID, Array<MemberEntry>]>,
	health: WindowHealth,
): Promise<Array<CountedMention>> {
	const needsSettings = slice.filter(([, entries]) => entries.some((entry) => entry.everyone || entry.role));
	await mentionFanoutBudget(deps.kvClient).take(readCost(needsSettings.length), 'bulk');
	const settings = new Map(
		await mapWithConcurrency(needsSettings, STATEMENT_CONCURRENCY, async ([userId]) => {
			const found = await timed(health, () => deps.userRepository.findGuildSettings(userId, guildId));
			return [
				userId,
				{suppressEveryone: found?.suppressEveryone ?? false, suppressRoles: found?.suppressRoles ?? false},
			] as const;
		}),
	);
	const counted: Array<CountedMention> = [];
	for (const [userId, entries] of slice) {
		const flags = settings.get(userId);
		for (const entry of entries) {
			const isEveryone = entry.everyone && !flags?.suppressEveryone;
			const isRole = entry.role && !flags?.suppressRoles;
			if (entry.direct || isEveryone || isRole) counted.push({userId, event: entry.event, isEveryone, isRole});
		}
	}
	return counted;
}

async function compareShadow(
	deps: WorkerDependencies,
	counted: ReadonlyArray<CountedMention>,
	health: WindowHealth,
): Promise<void> {
	shadowRows.inc('', counted.length);
	const sample = counted.slice(0, SHADOW_SAMPLE_PER_SLICE);
	await mentionFanoutBudget(deps.kvClient).take(readCost(sample.length), 'bulk');
	await mapWithConcurrency(sample, STATEMENT_CONCURRENCY, async (mention) => {
		const stored = await timed(health, () =>
			deps.userRepository.getRecentMention(mention.userId, mention.event.messageId),
		);
		if (stored === null) shadowMismatches.inc('kind="missing"');
		else if (stored.isEveryone !== mention.isEveryone || stored.isRole !== mention.isRole) {
			shadowMismatches.inc('kind="flags"');
		}
	});
}

function recentMentionWrite(mention: CountedMention, guildId: GuildID, nowMs: number): PreparedQuery | null {
	const ttl = remainingTtlSeconds(mention.event.messageId, nowMs);
	if (ttl < MIN_REMAINING_TTL_SECONDS) return null;
	const row: RecentMentionRow = {
		user_id: mention.userId,
		channel_id: mention.event.channelId,
		message_id: mention.event.messageId,
		guild_id: guildId,
		is_everyone: mention.isEveryone,
		is_role: mention.isRole,
	};
	return RecentMentions.upsertAllAt(row, BigInt(messageTimeMs(mention.event.messageId)) * 1000n, ttl);
}

function readStateGroups(
	counted: ReadonlyArray<CountedMention>,
): Array<{userId: UserID; channelId: ChannelID; events: Array<BulkMentionEvent>}> {
	const byKey = new Map<string, {userId: UserID; channelId: ChannelID; events: Array<BulkMentionEvent>}>();
	for (const mention of counted) {
		if (mention.event.seq === null) continue;
		const key = `${mention.userId}:${mention.event.channelId}`;
		let group = byKey.get(key);
		if (!group) {
			group = {userId: mention.userId, channelId: mention.event.channelId, events: []};
			byKey.set(key, group);
		}
		group.events.push({messageId: mention.event.messageId, seq: mention.event.seq});
	}
	return [...byKey.values()];
}

async function writeSlice(
	deps: WorkerDependencies,
	guildId: GuildID,
	live: ReadonlyArray<CountedMention>,
	lease: Lease,
	health: WindowHealth,
	written: Map<MentionFanoutEvent, number>,
): Promise<void> {
	const nowMs = Date.now();
	const recentWrites: Array<PreparedQuery> = [];
	for (const mention of live) {
		const query = recentMentionWrite(mention, guildId, nowMs);
		if (query === null) continue;
		recentWrites.push(query);
		written.set(mention.event, (written.get(mention.event) ?? 0) + 1);
	}
	const groups = readStateGroups(live);
	await mentionFanoutBudget(deps.kvClient).take(
		readCost(groups.length) + writeCost(groups.length + recentWrites.length),
		'bulk',
	);
	const execute = (query: PreparedQuery) => {
		lease.assertHeld();
		return timed(health, () => executeEach([query], 1));
	};
	let stateWrites = 0;
	await mapWithConcurrency(groups, STATEMENT_CONCURRENCY, async (group) => {
		lease.assertHeld();
		const state = await timed(health, () => fetchReadStateRow(group.userId, group.channelId));
		const query = planBulkMentionCount(group.userId, group.channelId, state, group.events);
		if (query === null) return;
		await execute(query);
		stateWrites++;
	});
	await mapWithConcurrency(recentWrites, STATEMENT_CONCURRENCY, execute);
	rowsWritten.inc('table="read_states"', stateWrites);
	rowsWritten.inc('table="recent_mentions"', recentWrites.length);
}

async function processSlice(
	deps: WorkerDependencies,
	guildId: GuildID,
	slice: ReadonlyArray<[UserID, Array<MemberEntry>]>,
	lease: Lease,
	written: Map<MentionFanoutEvent, number>,
): Promise<void> {
	const budget = mentionFanoutBudget(deps.kvClient);
	const health = newWindowHealth();
	try {
		const counted = await countedMentions(deps, guildId, slice, health);
		const shadow = counted.filter((mention) => mention.event.shadow);
		if (shadow.length > 0) await compareShadow(deps, shadow, health);
		const live = counted.filter((mention) => !mention.event.shadow);
		if (live.length > 0) await writeSlice(deps, guildId, live, lease, health, written);
		slicesTotal.inc('outcome="ok"');
	} catch (error) {
		slicesTotal.inc('outcome="failed"');
		throw error;
	} finally {
		await budget.report(health);
	}
}

function finishedOutcome(event: MentionFanoutEvent): string {
	return event.shadow ? 'shadow' : 'done';
}

async function admit(
	registry: MentionFanoutRegistry,
	guildId: GuildID,
	state: MentionFanoutGuildState,
	active: Array<MentionFanoutEvent>,
	lease: Lease,
): Promise<Array<MentionFanoutEvent>> {
	const room = MAX_WINDOW_EVENTS - active.length;
	const ready = state.events
		.filter((event) => event.status === 'ready')
		.sort((a, b) => (a.messageId < b.messageId ? -1 : 1))
		.slice(0, Math.max(0, room));
	if (ready.length === 0) return active;
	let lastSeq = state.events.reduce((max, event) => (event.seq !== null && event.seq > max ? event.seq : max), 0n);
	const updates = ready.map((event) => {
		const generated = generateSnowflake();
		lastSeq = generated > lastSeq ? generated : lastSeq + 1n;
		const progress: MentionFanoutProgress = {
			status: 'active',
			seq: lastSeq,
			startCursor: state.ringCursor,
			wrapped: false,
		};
		return {event, progress};
	});
	await registry.commit(guildId, {}, updates, () => lease.assertHeld());
	return [
		...active,
		...updates.map(({event, progress}) => ({
			...event,
			status: 'active' as const,
			seq: progress.seq!,
			startCursor: state.ringCursor,
			wrapped: false,
		})),
	];
}

async function runWindow(
	deps: WorkerDependencies,
	registry: MentionFanoutRegistry,
	guildId: GuildID,
	lease: Lease,
	cache: ChunkCache,
	deadline: number,
): Promise<boolean> {
	const state = await registry.loadGuild(guildId);
	const terminal: Array<{event: MentionFanoutEvent; progress: MentionFanoutProgress}> = [];
	const candidates: Array<MentionFanoutEvent> = [];
	for (const event of state.events.filter(isLive)) {
		if (Date.now() - messageTimeMs(event.messageId) > MAX_EVENT_AGE_MS) {
			terminal.push({event, progress: {status: 'cancelled'}});
			eventsFinished.inc('outcome="expired"');
			Logger.error(
				{guildId: guildId.toString(), messageId: event.messageId.toString(), status: event.status},
				'Cancelled a bulk mention that did not finish in time',
			);
			continue;
		}
		candidates.push(event);
	}
	const cursor = state.ringCursor;
	let active = candidates
		.filter((event) => event.status === 'active')
		.sort((a, b) => ((a.seq ?? 0n) < (b.seq ?? 0n) ? -1 : 1));
	const finishedNow = active.filter((event) => isExhausted(event, cursor));
	for (const event of finishedNow) {
		terminal.push({event, progress: {status: 'done'}});
		eventsFinished.inc(`outcome="${finishedOutcome(event)}"`);
		lagSeconds.observe((Date.now() - messageTimeMs(event.messageId)) / 1000);
	}
	active = active.filter((event) => !finishedNow.includes(event)).slice(0, MAX_WINDOW_EVENTS);
	const withSources: Array<{event: MentionFanoutEvent; sources: Sources}> = [];
	for (const event of active) {
		const sources = await currentSources(deps, event);
		if (sources === null) {
			terminal.push({event, progress: {status: 'cancelled'}});
			eventsFinished.inc('outcome="cancelled"');
		} else {
			withSources.push({event, sources});
		}
	}
	if (terminal.length > 0) {
		const remainingLive = candidates.filter((event) => !terminal.some((done) => done.event === event));
		await registry.commit(guildId, {liveFrom: registry.liveFromAfter(state, remainingLive)}, terminal, () =>
			lease.assertHeld(),
		);
		return true;
	}
	const admitted = await admit(
		registry,
		guildId,
		state,
		withSources.map(({event}) => event),
		lease,
	);
	if (admitted.length > withSources.length) return true;
	if (withSources.length === 0) return false;
	const {windowEvents, end} = await resolveWindow(cursor, withSources, cache);
	const members = mergeMembers(windowEvents);
	const written = new Map<MentionFanoutEvent, number>();
	for (let offset = 0; offset < members.length; offset += SLICE_MEMBERS) {
		const slice = members.slice(offset, offset + SLICE_MEMBERS);
		await processSlice(deps, guildId, slice, lease, written);
		if (offset + SLICE_MEMBERS < members.length) {
			await registry.commit(guildId, {ringCursor: slice.at(-1)![0]}, [], () => lease.assertHeld());
			if (Date.now() > deadline) return true;
		}
	}
	const updates = withSources.flatMap(({event}) => {
		const rows = event.rowsWritten + BigInt(written.get(event) ?? 0);
		const progress: MentionFanoutProgress = {rowsWritten: rows};
		if (end === END_OF_RING) progress.wrapped = true;
		return rows === event.rowsWritten && progress.wrapped === undefined ? [] : [{event, progress}];
	});
	await registry.commit(guildId, {ringCursor: end === END_OF_RING ? 0n : end}, updates, () => lease.assertHeld());
	return true;
}

export async function enqueueMentionGuildRunner(addJob: WorkerTaskHelpers['addJob'], guildId: GuildID): Promise<void> {
	await addJob('mentionGuildRunner', {guildId: guildId.toString()}, {skipLedger: true});
}

async function hasRunnableEvents(registry: MentionFanoutRegistry, guildId: GuildID): Promise<boolean> {
	return (await registry.loadGuild(guildId)).events.some(
		(event) => event.status === 'ready' || event.status === 'active',
	);
}

const mentionGuildRunner: WorkerTaskHandler = async (payload, helpers) => {
	const {guildId: rawGuildId} = PayloadSchema.parse(payload);
	const guildId = createGuildID(BigInt(rawGuildId));
	const deps = getWorkerDependencies();
	if (localRunners >= MAX_LOCAL_RUNNERS) return;
	localRunners++;
	const lease = await Lease.acquire(deps.kvClient, `mention_fanout:runner:${guildId}`).catch((error: unknown) => {
		localRunners--;
		throw error;
	});
	if (lease === null) {
		localRunners--;
		return;
	}
	const registry = new MentionFanoutRegistry();
	const cache = new ChunkCache(registry);
	try {
		await registry.touchGuild(guildId);
		const deadline = Date.now() + JOB_BUDGET_MS;
		while (await runWindow(deps, registry, guildId, lease, cache, deadline)) {
			if (Date.now() > deadline) {
				await lease.release();
				await enqueueMentionGuildRunner(helpers.addJob, guildId);
				return;
			}
		}
		await lease.release();
		if (await hasRunnableEvents(registry, guildId)) await enqueueMentionGuildRunner(helpers.addJob, guildId);
	} catch (error) {
		if (!(error instanceof LeaseLostError)) throw error;
		Logger.warn({guildId: guildId.toString()}, 'Guild mention runner lost its lease, another runner continues');
	} finally {
		localRunners--;
		await lease.release();
	}
};

export default mentionGuildRunner;

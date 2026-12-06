// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {
	type ChannelID,
	createGuildID,
	type GuildID,
	type MessageID,
	type RoleID,
	type UserID,
} from '@app/api/BrandedTypes';
import {executeEach} from '@app/api/database/CassandraQueryExecution';
import type {PreparedQuery} from '@app/api/database/CassandraTypes';
import type {RecentMentionRow} from '@app/api/database/types/UserTypes';
import type {GatewayMentionSourceEntry} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import {type BulkMentionEvent, fetchReadStateRow, planBulkMentionCount} from '@app/api/read_state/ReadStateRepository';
import {RecentMentions} from '@app/api/Tables';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {mentionFanoutBudget, readCost, type WindowHealth, writeCost} from '@app/api/worker/tasks/MentionFanoutBudget';
import {mentionFanoutRunnersEnabled} from '@app/api/worker/tasks/MentionFanoutControl';
import {type MentionFanoutEvent, MentionFanoutRegistry} from '@app/api/worker/tasks/MentionFanoutRegistry';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerDependencies} from '@app/api/worker/WorkerDependencies';
import {registerCounter, registerGauge, registerHistogram} from '@fluxer/hono/src/middleware/Metrics';
import {generateSnowflake, snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import type {WorkerTaskHandler, WorkerTaskHelpers} from '@pkgs/worker/src/contracts/WorkerTask';
import {seconds} from 'itty-time';
import {z} from 'zod';

const PAGE_SIZE = 5000;
const SLICE_MEMBERS = 256;
const STATEMENT_CONCURRENCY = 32;
const JOB_BUDGET_MS = 8000;
const LEASE_SECONDS = 30;
const MAX_LOCAL_RUNNERS = 4;
const LOCAL_RUNNER_RETRY_MS = 2000;
const SHADOW_SAMPLE_PER_WINDOW = 50;
const RECENT_MENTION_TTL_SECONDS = seconds('7 days');
const MIN_REMAINING_TTL_SECONDS = seconds('1 hour');
const END_OF_RING = -1n;
const MAX_EVENT_AGE_MS = 86_400_000;

class LeaseLostError extends Error {
	constructor() {
		super('Guild mention runner lost its lease');
		this.name = 'LeaseLostError';
	}
}

const PayloadSchema = z.object({guildId: z.string()});

const rowsWritten = registerCounter('mention_fanout_rows_total', 'Rows the guild mention runner wrote, by table');
const windowsTotal = registerCounter('mention_fanout_windows_total', 'Guild mention runner windows, by outcome');
const eventsFinished = registerCounter('mention_fanout_events_finished_total', 'Bulk mentions finished, by outcome');
const shadowRows = registerCounter('mention_fanout_shadow_rows_total', 'Rows the shadow runner would have written');
const shadowMismatches = registerCounter(
	'mention_fanout_shadow_mismatch_total',
	'Shadow samples that differ from what the paced path stored, by kind',
);
const lagSeconds = registerHistogram(
	'mention_fanout_lag_seconds',
	'Time from a bulk mention being sent to the end of its run',
	[1, 5, 15, 60, 300, 900, 1800, 3600, 7200],
);
let localRunners = 0;
registerGauge('mention_fanout_local_runners', 'Guild mention runners active in this process', () => localRunners);

interface MemberEntry {
	event: MentionFanoutEvent;
	direct: boolean;
	role: boolean;
	everyone: boolean;
}

interface WindowEvent {
	event: MentionFanoutEvent;
	sources: {mentionEveryone: boolean; mentionHere: boolean; roleIds: Array<RoleID>; userIds: Array<UserID>};
	entries: Array<GatewayMentionSourceEntry>;
	end: bigint;
}

interface StatementTimer {
	latenciesMs: Array<number>;
	overloaded: boolean;
	timedOut: boolean;
}

const RESPONSE_OVERLOADED = 0x1001;
const RESPONSE_UNAVAILABLE = 0x1000;
const RESPONSE_WRITE_TIMEOUT = 0x1100;
const RESPONSE_READ_TIMEOUT = 0x1200;

function classify(error: unknown, timer: StatementTimer): void {
	let current: unknown = error;
	for (let depth = 0; current != null && depth < 5; depth++) {
		const {code, name} = current as {code?: unknown; name?: unknown};
		if (code === RESPONSE_OVERLOADED || code === RESPONSE_UNAVAILABLE) timer.overloaded = true;
		if (code === RESPONSE_WRITE_TIMEOUT || code === RESPONSE_READ_TIMEOUT || name === 'OperationTimedOutError') {
			timer.timedOut = true;
		}
		current = (current as {cause?: unknown}).cause;
	}
}

async function timed<T>(timer: StatementTimer, run: () => Promise<T>): Promise<T> {
	const started = performance.now();
	try {
		return await run();
	} catch (error) {
		classify(error, timer);
		throw error;
	} finally {
		timer.latenciesMs.push(performance.now() - started);
	}
}

function messageTimeMs(messageId: MessageID): number {
	return snowflakeToDate(messageId).getTime();
}

function remainingTtlSeconds(messageId: MessageID, nowMs: number): number {
	return RECENT_MENTION_TTL_SECONDS - Math.ceil((nowMs - messageTimeMs(messageId)) / 1000);
}

function intersect<T extends bigint>(wanted: ReadonlyArray<T>, present: ReadonlySet<bigint>): Array<T> {
	return wanted.filter((value) => present.has(value));
}

async function currentSources(
	deps: WorkerDependencies,
	event: MentionFanoutEvent,
): Promise<WindowEvent['sources'] | null> {
	const message = await deps.channelRepository.messages.getMessage(event.channelId, event.messageId);
	if (!message) return null;
	const sources = {
		mentionEveryone: event.mentionEveryone && message.mentionEveryone,
		mentionHere: event.mentionHere && message.mentionEveryone,
		roleIds: intersect(event.roleIds, message.mentionedRoleIds),
		userIds: intersect(event.userIds, message.mentionedUserIds),
	};
	const empty =
		!sources.mentionEveryone && !sources.mentionHere && sources.roleIds.length === 0 && sources.userIds.length === 0;
	return empty ? null : sources;
}

function ringUpperBound(event: MentionFanoutEvent): bigint | null {
	return event.wrapped ? event.startCursor : null;
}

async function resolveWindow(
	deps: WorkerDependencies,
	guildId: GuildID,
	cursor: bigint,
	events: Array<MentionFanoutEvent>,
	registry: MentionFanoutRegistry,
): Promise<{windowEvents: Array<WindowEvent>; end: bigint}> {
	const windowEvents: Array<WindowEvent> = [];
	for (const event of events) {
		const sources = await currentSources(deps, event);
		if (sources === null) {
			await registry.saveProgress(event, {status: 'cancelled'});
			eventsFinished.inc('outcome="cancelled"');
			continue;
		}
		const page = await deps.gatewayService.resolveMentionSourcesPage({
			guildId,
			channelId: event.channelId,
			authorId: event.authorId,
			mentionEveryone: sources.mentionEveryone,
			mentionHere: sources.mentionHere,
			roleIds: sources.roleIds,
			userIds: sources.userIds,
			limit: PAGE_SIZE,
			maxJoinedAtMs: messageTimeMs(event.messageId),
			...(cursor > 0n && {cursor: cursor.toString()}),
		});
		const last = page.mentions.at(-1);
		const end = page.nextCursor !== null && last !== undefined ? BigInt(last.userId) : END_OF_RING;
		windowEvents.push({event, sources, entries: page.mentions, end});
	}
	let end = END_OF_RING;
	for (const windowEvent of windowEvents) {
		if (windowEvent.end !== END_OF_RING && (end === END_OF_RING || windowEvent.end < end)) end = windowEvent.end;
	}
	for (const windowEvent of windowEvents) {
		const upper = ringUpperBound(windowEvent.event);
		windowEvent.entries = windowEvent.entries.filter((entry) => {
			const user = BigInt(entry.userId);
			return (end === END_OF_RING || user <= end) && (upper === null || user <= upper);
		});
	}
	return {windowEvents, end};
}

function mergeMembers(windowEvents: ReadonlyArray<WindowEvent>): Map<UserID, Array<MemberEntry>> {
	const members = new Map<UserID, Array<MemberEntry>>();
	for (const {event, entries} of windowEvents) {
		for (const entry of entries) {
			let list = members.get(entry.userId);
			if (!list) {
				list = [];
				members.set(entry.userId, list);
			}
			list.push({event, direct: entry.direct, role: entry.role, everyone: entry.everyone});
		}
	}
	return members;
}

interface CountedMention {
	userId: UserID;
	event: MentionFanoutEvent;
	isEveryone: boolean;
	isRole: boolean;
}

async function countedMentions(
	deps: WorkerDependencies,
	guildId: GuildID,
	slice: Array<[UserID, Array<MemberEntry>]>,
	timer: StatementTimer,
): Promise<Array<CountedMention>> {
	const needsSettings = slice.filter(([, entries]) => entries.some((entry) => entry.everyone || entry.role));
	const settings = new Map(
		await mapWithConcurrency(needsSettings, STATEMENT_CONCURRENCY, async ([userId]) => {
			const found = await timed(timer, () => deps.userRepository.findGuildSettings(userId, guildId));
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
	timer: StatementTimer,
): Promise<void> {
	shadowRows.inc('', counted.length);
	const sample = counted.slice(0, SHADOW_SAMPLE_PER_WINDOW);
	await mapWithConcurrency(sample, STATEMENT_CONCURRENCY, async (mention) => {
		const stored = await timed(timer, () =>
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

async function readStateWrites(
	counted: ReadonlyArray<CountedMention>,
	timer: StatementTimer,
): Promise<{reads: number; writes: Array<PreparedQuery>}> {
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
	const groups = [...byKey.values()];
	const planned = await mapWithConcurrency(groups, STATEMENT_CONCURRENCY, async (group) =>
		planBulkMentionCount(
			group.userId,
			group.channelId,
			await timed(timer, () => fetchReadStateRow(group.userId, group.channelId)),
			group.events,
		),
	);
	return {reads: groups.length, writes: planned.filter((query) => query !== null)};
}

async function writeAll(writes: ReadonlyArray<PreparedQuery>, timer: StatementTimer): Promise<void> {
	await mapWithConcurrency(writes, STATEMENT_CONCURRENCY, (query) => timed(timer, () => executeEach([query], 1)));
}

async function processWindow(
	deps: WorkerDependencies,
	guildId: GuildID,
	windowEvents: ReadonlyArray<WindowEvent>,
	renew: () => Promise<void>,
): Promise<Map<MentionFanoutEvent, number>> {
	const budget = mentionFanoutBudget(deps.kvClient);
	const written = new Map<MentionFanoutEvent, number>();
	const members = [...mergeMembers(windowEvents)];
	for (let offset = 0; offset < members.length; offset += SLICE_MEMBERS) {
		const slice = members.slice(offset, offset + SLICE_MEMBERS);
		const timer: StatementTimer = {latenciesMs: [], overloaded: false, timedOut: false};
		try {
			const settingsReads = slice.filter(([, entries]) => entries.some((entry) => entry.everyone || entry.role)).length;
			await budget.take(readCost(settingsReads), 'bulk');
			const counted = await countedMentions(deps, guildId, slice, timer);
			const live = counted.filter((mention) => !mention.event.shadow);
			const shadow = counted.filter((mention) => mention.event.shadow);
			if (shadow.length > 0) {
				await budget.take(readCost(Math.min(shadow.length, SHADOW_SAMPLE_PER_WINDOW)), 'bulk');
				await compareShadow(deps, shadow, timer);
			}
			if (live.length === 0) continue;
			await budget.take(readCost(new Set(live.map((m) => `${m.userId}:${m.event.channelId}`)).size), 'bulk');
			const {writes: stateWrites} = await readStateWrites(live, timer);
			const nowMs = Date.now();
			const recentWrites = live.flatMap((mention) => {
				const query = recentMentionWrite(mention, guildId, nowMs);
				if (query !== null) written.set(mention.event, (written.get(mention.event) ?? 0) + 1);
				return query === null ? [] : [query];
			});
			await budget.take(writeCost(stateWrites.length + recentWrites.length), 'bulk');
			await writeAll(stateWrites, timer);
			await writeAll(recentWrites, timer);
			rowsWritten.inc('table="read_states"', stateWrites.length);
			rowsWritten.inc('table="recent_mentions"', recentWrites.length);
		} finally {
			await budget.report(timer satisfies WindowHealth);
		}
		await renew();
	}
	return written;
}

function nextGroup(events: ReadonlyArray<MentionFanoutEvent>): {cursor: bigint; members: Array<MentionFanoutEvent>} {
	const active = events.filter((event) => event.status === 'active');
	if (active.length === 0) return {cursor: 0n, members: []};
	const stalest = active.reduce((oldest, event) => (event.updatedAt < oldest.updatedAt ? event : oldest));
	return {cursor: stalest.cursor, members: active.filter((event) => event.cursor === stalest.cursor)};
}

async function admit(
	registry: MentionFanoutRegistry,
	events: Array<MentionFanoutEvent>,
	cursor: bigint,
): Promise<Array<MentionFanoutEvent>> {
	const admitted: Array<MentionFanoutEvent> = [];
	let lastSeq = events.reduce((max, event) => (event.seq !== null && event.seq > max ? event.seq : max), 0n);
	for (const event of events.filter((candidate) => candidate.status === 'pending')) {
		const generated = generateSnowflake();
		const seq = generated > lastSeq ? generated : lastSeq + 1n;
		lastSeq = seq;
		await registry.saveProgress(event, {status: 'active', seq, startCursor: cursor, cursor, wrapped: false});
		admitted.push({...event, status: 'active', seq, startCursor: cursor, cursor, wrapped: false});
	}
	return admitted;
}

async function advance(
	registry: MentionFanoutRegistry,
	windowEvents: ReadonlyArray<WindowEvent>,
	end: bigint,
	written: ReadonlyMap<MentionFanoutEvent, number>,
): Promise<void> {
	for (const {event} of windowEvents) {
		const rows = event.rowsWritten + BigInt(written.get(event) ?? 0);
		const finished =
			end === END_OF_RING ? event.wrapped || event.startCursor === 0n : event.wrapped && end >= event.startCursor;
		if (finished) {
			await registry.saveProgress(event, {status: 'done', cursor: end, rowsWritten: rows});
			eventsFinished.inc(`outcome="${event.shadow ? 'shadow' : 'done'}"`);
			lagSeconds.observe((Date.now() - messageTimeMs(event.messageId)) / 1000);
		} else if (end === END_OF_RING) {
			await registry.saveProgress(event, {cursor: 0n, wrapped: true, rowsWritten: rows});
		} else {
			await registry.saveProgress(event, {cursor: end, rowsWritten: rows});
		}
	}
}

async function runWindow(
	deps: WorkerDependencies,
	registry: MentionFanoutRegistry,
	guildId: GuildID,
	helpers: WorkerTaskHelpers,
	renew: () => Promise<void>,
): Promise<boolean> {
	const listed = await registry.listGuild(guildId);
	const events: Array<MentionFanoutEvent> = [];
	for (const event of listed) {
		const live = event.status === 'pending' || event.status === 'active';
		if (live && Date.now() - messageTimeMs(event.messageId) > MAX_EVENT_AGE_MS) {
			await registry.saveProgress(event, {status: 'cancelled'});
			eventsFinished.inc('outcome="expired"');
			continue;
		}
		events.push(event);
	}
	const group = nextGroup(events);
	const admitted = await admit(registry, events, group.cursor);
	const members = [...group.members, ...admitted];
	if (members.length === 0) return false;
	const {windowEvents, end} = await resolveWindow(deps, guildId, group.cursor, members, registry);
	let written = new Map<MentionFanoutEvent, number>();
	try {
		written = await processWindow(deps, guildId, windowEvents, renew);
		windowsTotal.inc('outcome="ok"');
	} catch (error) {
		if (error instanceof LeaseLostError || helpers.attempt?.isLastAttempt !== true) throw error;
		windowsTotal.inc('outcome="dead"');
		Logger.error(
			{error, guildId: guildId.toString(), from: group.cursor.toString(), to: end.toString()},
			'Skipped a guild mention window after its last attempt',
		);
	}
	await advance(registry, windowEvents, end, written);
	return true;
}

async function hasLiveEvents(registry: MentionFanoutRegistry, guildId: GuildID): Promise<boolean> {
	const events = await registry.listGuild(guildId);
	return events.some((event) => event.status === 'pending' || event.status === 'active');
}

export async function enqueueMentionGuildRunner(
	addJob: WorkerTaskHelpers['addJob'],
	guildId: GuildID,
	runAt?: Date,
): Promise<void> {
	await addJob('mentionGuildRunner', {guildId: guildId.toString()}, {skipLedger: true, ...(runAt && {runAt})});
}

const mentionGuildRunner: WorkerTaskHandler = async (payload, helpers) => {
	const {guildId: rawGuildId} = PayloadSchema.parse(payload);
	const guildId = createGuildID(BigInt(rawGuildId));
	const deps = getWorkerDependencies();
	if (!(await mentionFanoutRunnersEnabled(deps.kvClient))) return;
	if (localRunners >= MAX_LOCAL_RUNNERS) {
		await enqueueMentionGuildRunner(helpers.addJob, guildId, new Date(Date.now() + LOCAL_RUNNER_RETRY_MS));
		return;
	}
	const registry = new MentionFanoutRegistry();
	const leaseKey = `mention_fanout:runner:${guildId}`;
	const token = randomUUID();
	if (!(await deps.kvClient.acquireLock(leaseKey, token, LEASE_SECONDS))) return;
	localRunners++;
	let leased = true;
	try {
		await registry.touchGuild(guildId);
		const deadline = Date.now() + JOB_BUDGET_MS;
		const renew = async () => {
			if (!(await deps.kvClient.extendLock(leaseKey, token, LEASE_SECONDS))) throw new LeaseLostError();
		};
		while (await runWindow(deps, registry, guildId, helpers, renew)) {
			await renew();
			if (Date.now() > deadline) {
				await deps.kvClient.releaseLock(leaseKey, token);
				leased = false;
				await enqueueMentionGuildRunner(helpers.addJob, guildId);
				return;
			}
		}
		await deps.kvClient.releaseLock(leaseKey, token);
		leased = false;
		if (await hasLiveEvents(registry, guildId)) await enqueueMentionGuildRunner(helpers.addJob, guildId);
	} catch (error) {
		if (!(error instanceof LeaseLostError)) throw error;
		leased = false;
		Logger.warn({guildId: guildId.toString()}, 'Guild mention runner lost its lease, another runner continues');
	} finally {
		localRunners--;
		if (leased) await deps.kvClient.releaseLock(leaseKey, token).catch(() => false);
	}
};

export default mentionGuildRunner;

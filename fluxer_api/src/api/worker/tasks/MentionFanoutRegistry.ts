// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, MessageID, RoleID, UserID} from '@app/api/BrandedTypes';
import {createGuildID} from '@app/api/BrandedTypes';
import {BatchBuilder, fetchMany, fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import {Db, type DbOp, type PreparedQuery} from '@app/api/database/CassandraTypes';
import type {GatewayMentionSourceEntry} from '@app/api/infrastructure/IGatewayService';
import {MentionFanoutAudience, MentionFanoutGuilds, type MentionFanoutRow, MentionFanouts} from '@app/api/Tables';
import {createSnowflakeFromTimestamp} from '@fluxer/snowflake/src/Snowflake';

type MentionFanoutStatus = 'snapshot' | 'ready' | 'active' | 'done' | 'cancelled';

export interface MentionFanoutEvent {
	guildId: GuildID;
	messageId: MessageID;
	channelId: ChannelID;
	authorId: UserID;
	mentionEveryone: boolean;
	mentionHere: boolean;
	roleIds: ReadonlyArray<RoleID>;
	userIds: ReadonlyArray<UserID>;
	shadow: boolean;
	status: MentionFanoutStatus;
	seq: bigint | null;
	startCursor: bigint;
	wrapped: boolean;
	audience: number;
	chunkEnds: ReadonlyArray<bigint>;
	snapshotCursor: bigint | null;
	rowsWritten: bigint;
	updatedAt: number;
}

export interface MentionFanoutProgress {
	status?: MentionFanoutStatus;
	seq?: bigint;
	startCursor?: bigint;
	wrapped?: boolean;
	audience?: number;
	chunkEnds?: ReadonlyArray<bigint>;
	snapshotCursor?: bigint;
	rowsWritten?: bigint;
}

export interface AudienceEntry {
	userId: UserID;
	direct: boolean;
	role: boolean;
	everyone: boolean;
}

export interface MentionFanoutGuildState {
	ringCursor: bigint;
	events: Array<MentionFanoutEvent>;
	listedAt: number;
}

export const MENTION_FANOUT_REGISTER_MAX_AGE_MS = 3_600_000;
const LISTING_GRACE_MS = 2 * MENTION_FANOUT_REGISTER_MAX_AGE_MS;
const LIST_PAGE_ROWS = 500;
const GUILD_STATE_ROW = 0n;
const SHADOW_PREFIX = 'shadow_';
const DAY_MS = 86_400_000;
export const AUDIENCE_ENTRY_BYTES = 9;
const FLAG_DIRECT = 1;
const FLAG_ROLE = 2;
const FLAG_EVERYONE = 4;
const STATUSES: ReadonlySet<string> = new Set<MentionFanoutStatus>([
	'snapshot',
	'ready',
	'active',
	'done',
	'cancelled',
]);

const GET_EVENT_CQL = MentionFanouts.selectCql({
	where: [MentionFanouts.where.eq('guild_id'), MentionFanouts.where.eq('message_id')],
});
const GET_GUILD_STATE_CQL = MentionFanouts.selectCql({
	columns: ['ring_cursor', 'live_from'],
	where: [MentionFanouts.where.eq('guild_id'), MentionFanouts.where.eq('message_id')],
});
const LIST_EVENTS_CQL = MentionFanouts.selectCql({
	where: [MentionFanouts.where.eq('guild_id'), MentionFanouts.where.gte('message_id')],
	limit: LIST_PAGE_ROWS,
});
const LIST_ACTIVE_GUILDS_CQL = MentionFanoutGuilds.selectCql({
	columns: ['guild_id'],
	where: MentionFanoutGuilds.where.eq('bucket'),
});
const GET_CHUNK_CQL = MentionFanoutAudience.selectCql({
	columns: ['packed'],
	where: [
		MentionFanoutAudience.where.eq('guild_id'),
		MentionFanoutAudience.where.eq('message_id'),
		MentionFanoutAudience.where.eq('chunk'),
	],
});

function storedStatus(status: MentionFanoutStatus, shadow: boolean): string {
	return shadow ? `${SHADOW_PREFIX}${status}` : status;
}

function parseStatus(raw: string | null): {status: MentionFanoutStatus; shadow: boolean} | null {
	if (raw === null) return null;
	const shadow = raw.startsWith(SHADOW_PREFIX);
	const status = shadow ? raw.slice(SHADOW_PREFIX.length) : raw;
	return STATUSES.has(status) ? {status: status as MentionFanoutStatus, shadow} : null;
}

function toEvent(row: MentionFanoutRow): MentionFanoutEvent | null {
	const parsed = parseStatus(row.status);
	if (parsed === null || row.channel_id === null || row.author_id === null) return null;
	return {
		guildId: row.guild_id,
		messageId: row.message_id as MessageID,
		channelId: row.channel_id,
		authorId: row.author_id,
		mentionEveryone: row.mention_everyone === true,
		mentionHere: row.mention_here === true,
		roleIds: [...(row.role_ids ?? [])] as Array<RoleID>,
		userIds: [...(row.user_ids ?? [])] as Array<UserID>,
		shadow: parsed.shadow,
		status: parsed.status,
		seq: row.seq,
		startCursor: row.start_cursor ?? 0n,
		wrapped: row.wrapped === true,
		audience: row.audience ?? 0,
		chunkEnds: [...(row.chunk_ends ?? [])],
		snapshotCursor: row.snapshot_cursor,
		rowsWritten: row.rows_written ?? 0n,
		updatedAt: (row.updated_at ?? row.created_at)?.getTime() ?? 0,
	};
}

function encodeAudience(entries: ReadonlyArray<GatewayMentionSourceEntry>): Buffer {
	const buffer = Buffer.alloc(entries.length * AUDIENCE_ENTRY_BYTES);
	entries.forEach((entry, index) => {
		const offset = index * AUDIENCE_ENTRY_BYTES;
		buffer.writeBigUInt64BE(BigInt(entry.userId), offset);
		buffer.writeUInt8(
			(entry.direct ? FLAG_DIRECT : 0) | (entry.role ? FLAG_ROLE : 0) | (entry.everyone ? FLAG_EVERYONE : 0),
			offset + 8,
		);
	});
	return buffer;
}

function decodeAudience(buffer: Buffer): Array<AudienceEntry> {
	const entries: Array<AudienceEntry> = [];
	for (let offset = 0; offset + AUDIENCE_ENTRY_BYTES <= buffer.length; offset += AUDIENCE_ENTRY_BYTES) {
		const flags = buffer.readUInt8(offset + 8);
		entries.push({
			userId: buffer.readBigUInt64BE(offset) as UserID,
			direct: (flags & FLAG_DIRECT) !== 0,
			role: (flags & FLAG_ROLE) !== 0,
			everyone: (flags & FLAG_EVERYONE) !== 0,
		});
	}
	return entries;
}

function dayBucket(nowMs = Date.now()): number {
	return Math.floor(nowMs / DAY_MS);
}

export function isLive(event: MentionFanoutEvent): boolean {
	return event.status !== 'done' && event.status !== 'cancelled';
}

function progressPatch(event: MentionFanoutEvent, progress: MentionFanoutProgress): PreparedQuery {
	const patch: Record<string, DbOp<unknown>> = {updated_at: Db.set(new Date())};
	if (progress.status !== undefined) patch.status = Db.set(storedStatus(progress.status, event.shadow));
	if (progress.seq !== undefined) patch.seq = Db.set(progress.seq);
	if (progress.startCursor !== undefined) patch.start_cursor = Db.set(progress.startCursor);
	if (progress.wrapped !== undefined) patch.wrapped = Db.set(progress.wrapped);
	if (progress.audience !== undefined) patch.audience = Db.set(progress.audience);
	if (progress.chunkEnds !== undefined) patch.chunk_ends = Db.set([...progress.chunkEnds]);
	if (progress.snapshotCursor !== undefined) patch.snapshot_cursor = Db.set(progress.snapshotCursor);
	if (progress.rowsWritten !== undefined) patch.rows_written = Db.set(progress.rowsWritten);
	return MentionFanouts.patchByPk({guild_id: event.guildId, message_id: event.messageId}, patch);
}

export class MentionFanoutRegistry {
	async register(event: {
		guildId: GuildID;
		messageId: MessageID;
		channelId: ChannelID;
		authorId: UserID;
		mentionEveryone: boolean;
		mentionHere: boolean;
		roleIds: ReadonlyArray<RoleID>;
		userIds: ReadonlyArray<UserID>;
		shadow: boolean;
	}): Promise<boolean> {
		const existing = await fetchOne<MentionFanoutRow>(GET_EVENT_CQL, {
			guild_id: event.guildId,
			message_id: event.messageId,
		});
		if (existing) return false;
		const now = new Date();
		await upsertOne(
			MentionFanouts.patchByPk(
				{guild_id: event.guildId, message_id: event.messageId},
				{
					channel_id: Db.set(event.channelId),
					author_id: Db.set(event.authorId),
					mention_everyone: Db.set(event.mentionEveryone),
					mention_here: Db.set(event.mentionHere),
					...(event.roleIds.length > 0 && {role_ids: Db.set(new Set<bigint>(event.roleIds))}),
					...(event.userIds.length > 0 && {user_ids: Db.set(new Set<bigint>(event.userIds))}),
					status: Db.set(storedStatus('snapshot', event.shadow)),
					created_at: Db.set(now),
					updated_at: Db.set(now),
				},
			),
		);
		const state = await fetchOne<Pick<MentionFanoutRow, 'live_from'>>(GET_GUILD_STATE_CQL, {
			guild_id: event.guildId,
			message_id: GUILD_STATE_ROW,
		});
		if (state?.live_from == null) {
			await upsertOne(
				MentionFanouts.patchByPk(
					{guild_id: event.guildId, message_id: GUILD_STATE_ROW},
					{live_from: Db.set(event.messageId)},
				),
			);
		}
		await this.touchGuild(event.guildId);
		return true;
	}

	async touchGuild(guildId: GuildID): Promise<void> {
		await upsertOne(MentionFanoutGuilds.upsertAll({bucket: dayBucket(), guild_id: guildId, updated_at: new Date()}));
	}

	async getEvent(guildId: GuildID, messageId: MessageID): Promise<MentionFanoutEvent | null> {
		const row = await fetchOne<MentionFanoutRow>(GET_EVENT_CQL, {guild_id: guildId, message_id: messageId});
		return row ? toEvent(row) : null;
	}

	async loadGuild(guildId: GuildID): Promise<MentionFanoutGuildState> {
		const listedAt = Date.now();
		const state = await fetchOne<Pick<MentionFanoutRow, 'ring_cursor' | 'live_from'>>(GET_GUILD_STATE_CQL, {
			guild_id: guildId,
			message_id: GUILD_STATE_ROW,
		});
		const graceFloor = createSnowflakeFromTimestamp(listedAt - LISTING_GRACE_MS);
		const stored = state?.live_from ?? null;
		let from = stored !== null && stored < graceFloor ? stored : graceFloor;
		if (from <= GUILD_STATE_ROW) from = GUILD_STATE_ROW + 1n;
		const events: Array<MentionFanoutEvent> = [];
		for (let lower = from; ; ) {
			const rows = await fetchMany<MentionFanoutRow>(LIST_EVENTS_CQL, {guild_id: guildId, message_id: lower});
			for (const row of rows) {
				const event = toEvent(row);
				if (event !== null) events.push(event);
			}
			if (rows.length < LIST_PAGE_ROWS) break;
			lower = rows.at(-1)!.message_id + 1n;
		}
		return {ringCursor: state?.ring_cursor ?? 0n, events, listedAt};
	}

	liveFromAfter(state: MentionFanoutGuildState, live: ReadonlyArray<MentionFanoutEvent>): bigint {
		const graceFloor = createSnowflakeFromTimestamp(state.listedAt - LISTING_GRACE_MS);
		let next = graceFloor;
		for (const event of live) if (event.messageId < next) next = event.messageId;
		return next;
	}

	async listRecentGuilds(): Promise<Array<GuildID>> {
		const today = dayBucket();
		const seen = new Set<bigint>();
		for (const bucket of [today, today - 1]) {
			const rows = await fetchMany<{guild_id: bigint}>(LIST_ACTIVE_GUILDS_CQL, {bucket});
			for (const row of rows) seen.add(row.guild_id);
		}
		return [...seen].map((guildId) => createGuildID(guildId));
	}

	async saveProgress(event: MentionFanoutEvent, progress: MentionFanoutProgress): Promise<void> {
		await upsertOne(progressPatch(event, progress));
	}

	async commit(
		guildId: GuildID,
		guild: {ringCursor?: bigint; liveFrom?: bigint},
		updates: ReadonlyArray<{event: MentionFanoutEvent; progress: MentionFanoutProgress}>,
		beforeWrite: () => void,
	): Promise<void> {
		const batch = new BatchBuilder();
		const guildPatch: Record<string, DbOp<unknown>> = {};
		if (guild.ringCursor !== undefined) guildPatch.ring_cursor = Db.set(guild.ringCursor);
		if (guild.liveFrom !== undefined) guildPatch.live_from = Db.set(guild.liveFrom);
		if (Object.keys(guildPatch).length > 0) {
			batch.addPrepared(MentionFanouts.patchByPk({guild_id: guildId, message_id: GUILD_STATE_ROW}, guildPatch));
		}
		for (const {event, progress} of updates) batch.addPrepared(progressPatch(event, progress));
		beforeWrite();
		await batch.execute(false);
	}

	async writeChunk(
		guildId: GuildID,
		messageId: MessageID,
		chunk: number,
		entries: ReadonlyArray<GatewayMentionSourceEntry>,
	): Promise<void> {
		await upsertOne(
			MentionFanoutAudience.upsertAll({
				guild_id: guildId,
				message_id: messageId,
				chunk,
				packed: encodeAudience(entries),
			}),
		);
	}

	async readChunk(guildId: GuildID, messageId: MessageID, chunk: number): Promise<Array<AudienceEntry>> {
		const row = await fetchOne<{packed: Buffer | null}>(GET_CHUNK_CQL, {
			guild_id: guildId,
			message_id: messageId,
			chunk,
		});
		return decodeAudience(row?.packed ?? Buffer.alloc(0));
	}
}

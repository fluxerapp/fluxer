// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, MessageID, RoleID, UserID} from '@app/api/BrandedTypes';
import {createGuildID} from '@app/api/BrandedTypes';
import {fetchMany, fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import {Db, type DbOp} from '@app/api/database/CassandraTypes';
import {MentionFanoutGuilds, type MentionFanoutRow, MentionFanouts} from '@app/api/Tables';

type MentionFanoutStatus = 'pending' | 'active' | 'done' | 'cancelled';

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
	cursor: bigint;
	wrapped: boolean;
	rowsWritten: bigint;
	updatedAt: number;
}

export interface MentionFanoutProgress {
	status?: MentionFanoutStatus;
	seq?: bigint;
	startCursor?: bigint;
	cursor?: bigint;
	wrapped?: boolean;
	rowsWritten?: bigint;
}

const SHADOW_PREFIX = 'shadow_';
const DAY_MS = 86_400_000;

const LIST_GUILD_CQL = MentionFanouts.selectCql({where: MentionFanouts.where.eq('guild_id')});
const GET_EVENT_CQL = MentionFanouts.selectCql({
	columns: ['message_id'],
	where: [MentionFanouts.where.eq('guild_id'), MentionFanouts.where.eq('message_id')],
});
const LIST_ACTIVE_GUILDS_CQL = MentionFanoutGuilds.selectCql({
	columns: ['guild_id'],
	where: MentionFanoutGuilds.where.eq('bucket'),
});

function storedStatus(status: MentionFanoutStatus, shadow: boolean): string {
	return shadow ? `${SHADOW_PREFIX}${status}` : status;
}

function parseStatus(raw: string | null): {status: MentionFanoutStatus; shadow: boolean} | null {
	if (raw === null) return null;
	const shadow = raw.startsWith(SHADOW_PREFIX);
	const status = shadow ? raw.slice(SHADOW_PREFIX.length) : raw;
	if (status !== 'pending' && status !== 'active' && status !== 'done' && status !== 'cancelled') return null;
	return {status, shadow};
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
		cursor: row.cursor ?? 0n,
		wrapped: row.wrapped === true,
		rowsWritten: row.rows_written ?? 0n,
		updatedAt: (row.updated_at ?? row.created_at)?.getTime() ?? 0,
	};
}

function dayBucket(nowMs = Date.now()): number {
	return Math.floor(nowMs / DAY_MS);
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
	}): Promise<void> {
		const existing = await fetchOne<{message_id: bigint}>(GET_EVENT_CQL, {
			guild_id: event.guildId,
			message_id: event.messageId,
		});
		if (existing) return;
		const now = new Date();
		await upsertOne(
			MentionFanouts.upsertAll({
				guild_id: event.guildId,
				message_id: event.messageId,
				channel_id: event.channelId,
				author_id: event.authorId,
				mention_everyone: event.mentionEveryone,
				mention_here: event.mentionHere,
				role_ids: event.roleIds.length > 0 ? new Set(event.roleIds) : null,
				user_ids: event.userIds.length > 0 ? new Set(event.userIds) : null,
				status: storedStatus('pending', event.shadow),
				seq: null,
				start_cursor: null,
				cursor: null,
				wrapped: false,
				rows_written: 0n,
				created_at: now,
				updated_at: now,
			}),
		);
		await this.touchGuild(event.guildId);
	}

	async touchGuild(guildId: GuildID): Promise<void> {
		await upsertOne(MentionFanoutGuilds.upsertAll({bucket: dayBucket(), guild_id: guildId, updated_at: new Date()}));
	}

	async listGuild(guildId: GuildID): Promise<Array<MentionFanoutEvent>> {
		const rows = await fetchMany<MentionFanoutRow>(LIST_GUILD_CQL, {guild_id: guildId});
		return rows.flatMap((row) => {
			const event = toEvent(row);
			return event === null ? [] : [event];
		});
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
		const patch: Record<string, DbOp<unknown>> = {updated_at: Db.set(new Date())};
		if (progress.status !== undefined) patch.status = Db.set(storedStatus(progress.status, event.shadow));
		if (progress.seq !== undefined) patch.seq = Db.set(progress.seq);
		if (progress.startCursor !== undefined) patch.start_cursor = Db.set(progress.startCursor);
		if (progress.cursor !== undefined) patch.cursor = Db.set(progress.cursor);
		if (progress.wrapped !== undefined) patch.wrapped = Db.set(progress.wrapped);
		if (progress.rowsWritten !== undefined) patch.rows_written = Db.set(progress.rowsWritten);
		await upsertOne(MentionFanouts.patchByPk({guild_id: event.guildId, message_id: event.messageId}, patch));
	}
}

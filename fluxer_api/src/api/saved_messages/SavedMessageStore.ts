// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {createSavedMessageItemID, type MessageID, type SavedMessageItemID, type UserID} from '@app/api/BrandedTypes';
import {
	deleteOneOrMany,
	executeEach,
	fetchMany,
	hasDatabaseQueryExecutor,
	upsertOne,
} from '@app/api/database/CassandraQueryExecution';
import type {SavedMessageItemRow, SavedMessageSnapshotRow} from '@app/api/database/types/SavedMessageItemTypes';
import type {SavedMessageRow} from '@app/api/database/types/UserTypes';
import {bucketForItemId, compareBigInt} from '@app/api/favorites/FavoritesKeys';
import {SavedMessageItemBuckets, SavedMessageItems, SavedMessageSnapshots, SavedMessages} from '@app/api/Tables';
import {createSnowflakeFromTimestamp, TIMESTAMP_SHIFT} from '@fluxer/snowflake/src/Snowflake';

const LOCAL_QUORUM = {consistency: 'localQuorum'} as const;
const IN_CHUNK = 100;
const ITEM_PAGE = 500;
const READ_CONCURRENCY = 16;
const LOW_BITS_MASK = (1n << TIMESTAMP_SHIFT) - 1n;
const ITEM_DELETE_LEAD_MICROS = 1_000_000n;

const INDEX_ROW = SavedMessages.select({
	where: [SavedMessages.where.eq('user_id'), SavedMessages.where.eq('message_id')],
	limit: 1,
});
const INDEX_ROWS = SavedMessages.select({
	where: [SavedMessages.where.eq('user_id'), SavedMessages.where.in('message_id', 'message_ids')],
});
const INDEX_PAGE = SavedMessages.select({
	where: SavedMessages.where.eq('user_id'),
	orderBy: {col: 'message_id', direction: 'DESC'},
	limit: ITEM_PAGE,
});
const INDEX_PAGE_BEFORE = SavedMessages.select({
	where: [SavedMessages.where.eq('user_id'), SavedMessages.where.lt('message_id')],
	orderBy: {col: 'message_id', direction: 'DESC'},
	limit: ITEM_PAGE,
});
const INDEX_ROW_WRITTEN_CQL =
	'SELECT user_id, message_id, channel_id, saved_at, item_id, WRITETIME(saved_at) AS saved_written, WRITETIME(item_id) AS item_written FROM saved_messages WHERE user_id = :user_id AND message_id = :message_id LIMIT 1;';
const SWEEP_PAGE = 200;
const INDEX_USERS_FIRST = SavedMessages.select({columns: ['user_id'], limit: SWEEP_PAGE});
const INDEX_USERS_AFTER = SavedMessages.select({
	columns: ['user_id'],
	where: SavedMessages.where.tokenGt('user_id', 'after_user_id'),
	limit: SWEEP_PAGE,
});
const INDEX_USERS_FIRST_CQL = `SELECT DISTINCT user_id FROM saved_messages LIMIT ${SWEEP_PAGE};`;
const INDEX_USERS_AFTER_CQL = `SELECT DISTINCT user_id FROM saved_messages WHERE token(user_id) > token(:after_user_id) LIMIT ${SWEEP_PAGE};`;
const ITEM_ROW = SavedMessageItems.select({
	where: [
		SavedMessageItems.where.eq('user_id'),
		SavedMessageItems.where.eq('bucket'),
		SavedMessageItems.where.eq('item_id'),
	],
	limit: 1,
});
const ITEM_BUCKET = SavedMessageItems.select({
	where: [SavedMessageItems.where.eq('user_id'), SavedMessageItems.where.eq('bucket')],
	orderBy: {col: 'item_id', direction: 'DESC'},
	limit: ITEM_PAGE,
});
const ITEM_BUCKET_BEFORE = SavedMessageItems.select({
	where: [
		SavedMessageItems.where.eq('user_id'),
		SavedMessageItems.where.eq('bucket'),
		SavedMessageItems.where.lt('item_id'),
	],
	orderBy: {col: 'item_id', direction: 'DESC'},
	limit: ITEM_PAGE,
});
const ITEM_BUCKETS = SavedMessageItemBuckets.select({
	where: SavedMessageItemBuckets.where.eq('user_id'),
	orderBy: {col: 'bucket', direction: 'DESC'},
});
const SNAPSHOT_ROW = SavedMessageSnapshots.select({
	where: [SavedMessageSnapshots.where.eq('user_id'), SavedMessageSnapshots.where.eq('item_id')],
	limit: 1,
});

export interface IndexRow {
	row: SavedMessageRow;
	writtenAtMicros: bigint | null;
}

export function nowMicros(): bigint {
	return BigInt(Date.now()) * 1000n;
}

function itemDeleteMicros(): bigint {
	return nowMicros() + ITEM_DELETE_LEAD_MICROS;
}

export function backfillItemId(userId: UserID, messageId: MessageID, savedAt: Date): SavedMessageItemID {
	const base = createSnowflakeFromTimestamp(savedAt.getTime());
	const low = createHash('sha256').update(`${userId}:${messageId}`).digest().readBigUInt64BE(0) & LOW_BITS_MASK;
	return createSavedMessageItemID((base & ~LOW_BITS_MASK) | low);
}

function laterOf(a: bigint | null, b: bigint | null): bigint | null {
	if (a === null) return b;
	if (b === null) return a;
	return a > b ? a : b;
}

function isWholeItem(row: SavedMessageItemRow | null): row is SavedMessageItemRow {
	return row != null && row.saved_at != null && row.message_id != null;
}

function chunks<T>(values: ReadonlyArray<T>, size: number): Array<Array<T>> {
	const out: Array<Array<T>> = [];
	for (let i = 0; i < values.length; i += size) out.push(values.slice(i, i + size));
	return out;
}

export async function mapLimited<T, R>(
	values: ReadonlyArray<T>,
	limit: number,
	run: (value: T) => Promise<R>,
): Promise<Array<R>> {
	const out = new Array<R>(values.length);
	let next = 0;
	await Promise.all(
		Array.from({length: Math.min(limit, values.length)}, async () => {
			while (next < values.length) {
				const index = next++;
				out[index] = await run(values[index]!);
			}
		}),
	);
	return out;
}

export const SavedMessageStore = {
	async readIndex(userId: UserID, messageId: MessageID): Promise<IndexRow | null> {
		if (hasDatabaseQueryExecutor()) {
			const [row] = await fetchMany<SavedMessageRow>(INDEX_ROW.bind({user_id: userId, message_id: messageId}));
			return row ? {row, writtenAtMicros: null} : null;
		}
		const [row] = await fetchMany<SavedMessageRow & {saved_written: bigint | null; item_written: bigint | null}>(
			INDEX_ROW_WRITTEN_CQL,
			{user_id: userId, message_id: messageId},
			LOCAL_QUORUM,
		);
		if (!row) return null;
		const savedWritten = row.saved_written == null ? null : BigInt(row.saved_written);
		const itemWritten = row.item_written == null ? null : BigInt(row.item_written);
		return {
			row: {
				user_id: row.user_id,
				message_id: row.message_id,
				channel_id: row.channel_id,
				saved_at: row.saved_at,
				item_id: row.item_id ?? null,
			},
			writtenAtMicros: laterOf(savedWritten, itemWritten),
		};
	},

	async readIndexMany(userId: UserID, messageIds: ReadonlyArray<MessageID>): Promise<Map<string, SavedMessageRow>> {
		const unique = [...new Set(messageIds.map((id) => id.toString()))].map((id) => BigInt(id) as MessageID);
		const rows = (
			await Promise.all(
				chunks(unique, IN_CHUNK).map((chunk) =>
					fetchMany<SavedMessageRow>(INDEX_ROWS.bind({user_id: userId, message_ids: chunk}), undefined, LOCAL_QUORUM),
				),
			)
		).flat();
		return new Map(rows.map((row) => [row.message_id.toString(), row]));
	},

	async *walkIndex(userId: UserID): AsyncGenerator<Array<SavedMessageRow>> {
		let before: MessageID | null = null;
		for (;;) {
			const rows: Array<SavedMessageRow> = await fetchMany<SavedMessageRow>(
				before === null
					? INDEX_PAGE.bind({user_id: userId})
					: INDEX_PAGE_BEFORE.bind({user_id: userId, message_id: before}),
				undefined,
				LOCAL_QUORUM,
			);
			if (rows.length > 0) yield rows;
			if (rows.length < ITEM_PAGE) return;
			before = rows.at(-1)!.message_id;
		}
	},

	async pageIndexUsers(after: UserID | null): Promise<Array<UserID>> {
		const rows = hasDatabaseQueryExecutor()
			? await fetchMany<{user_id: UserID}>(
					after === null ? INDEX_USERS_FIRST.bind({}) : INDEX_USERS_AFTER.bind({after_user_id: after}),
				)
			: await fetchMany<{user_id: UserID}>(
					after === null ? INDEX_USERS_FIRST_CQL : INDEX_USERS_AFTER_CQL,
					after === null ? {} : {after_user_id: after},
				);
		return [...new Set(rows.map((row) => row.user_id.toString()))].map((id) => BigInt(id) as UserID);
	},

	async writeIndex(row: SavedMessageRow, atMicros?: bigint): Promise<void> {
		await upsertOne(
			atMicros === undefined ? SavedMessages.upsertAll(row) : SavedMessages.upsertAllAt(row, atMicros, 0),
		);
	},

	async deleteIndex(userId: UserID, messageId: MessageID, observed: IndexRow): Promise<void> {
		const now = nowMicros();
		const after = observed.writtenAtMicros === null ? now : observed.writtenAtMicros + 1n;
		await deleteOneOrMany(
			SavedMessages.deleteByPkAt({user_id: userId, message_id: messageId}, after > now ? after : now),
		);
	},

	async deleteAllIndex(userId: UserID): Promise<void> {
		await deleteOneOrMany(SavedMessages.delete({where: SavedMessages.where.eq('user_id')}).bind({user_id: userId}));
	},

	async getItem(userId: UserID, itemId: SavedMessageItemID): Promise<SavedMessageItemRow | null> {
		const [row] = await fetchMany<SavedMessageItemRow>(
			ITEM_ROW.bind({user_id: userId, bucket: bucketForItemId(itemId), item_id: itemId}),
			undefined,
			LOCAL_QUORUM,
		);
		return isWholeItem(row ?? null) ? row! : null;
	},

	async getItems(userId: UserID, itemIds: ReadonlyArray<SavedMessageItemID>): Promise<Array<SavedMessageItemRow>> {
		const rows = await mapLimited(itemIds, READ_CONCURRENCY, (itemId) => SavedMessageStore.getItem(userId, itemId));
		return rows.filter((row): row is SavedMessageItemRow => row !== null);
	},

	async listBuckets(userId: UserID): Promise<Array<number>> {
		const rows = await fetchMany<{bucket: number}>(ITEM_BUCKETS.bind({user_id: userId}));
		return rows.map((row) => row.bucket).sort((a, b) => b - a);
	},

	async pageItems(
		userId: UserID,
		options: {before: SavedMessageItemID | null; limit: number; buckets?: ReadonlyArray<number>},
	): Promise<{rows: Array<SavedMessageItemRow>; exhausted: boolean}> {
		const buckets = options.buckets ?? (await SavedMessageStore.listBuckets(userId));
		const rows: Array<SavedMessageItemRow> = [];
		let before = options.before;
		for (const bucket of buckets) {
			if (before !== null && bucket > bucketForItemId(before)) continue;
			for (;;) {
				const page = (
					await fetchMany<SavedMessageItemRow>(
						before !== null && bucket === bucketForItemId(before)
							? ITEM_BUCKET_BEFORE.bind({user_id: userId, bucket, item_id: before})
							: ITEM_BUCKET.bind({user_id: userId, bucket}),
					)
				).sort((a, b) => compareBigInt(b.item_id, a.item_id));
				for (const row of page) {
					before = row.item_id;
					if (!isWholeItem(row)) continue;
					rows.push(row);
					if (rows.length >= options.limit) return {rows, exhausted: false};
				}
				if (page.length < ITEM_PAGE) break;
			}
		}
		return {rows, exhausted: true};
	},

	async *walkItems(userId: UserID): AsyncGenerator<Array<SavedMessageItemRow>> {
		const buckets = await SavedMessageStore.listBuckets(userId);
		let before: SavedMessageItemID | null = null;
		for (;;) {
			const page = await SavedMessageStore.pageItems(userId, {before, limit: ITEM_PAGE, buckets});
			if (page.rows.length > 0) yield page.rows;
			if (page.exhausted || page.rows.length === 0) return;
			before = page.rows.at(-1)!.item_id;
		}
	},

	async writeItem(item: SavedMessageItemRow): Promise<void> {
		await executeEach(
			[
				SavedMessageItems.upsertAll(item),
				SavedMessageItemBuckets.upsertAll({user_id: item.user_id, bucket: item.bucket}),
			],
			2,
		);
	},

	async patchItem(item: SavedMessageItemRow): Promise<void> {
		await upsertOne(SavedMessageItems.upsertAll(item));
	},

	async getSnapshot(userId: UserID, itemId: SavedMessageItemID): Promise<SavedMessageSnapshotRow | null> {
		const [row] = await fetchMany<SavedMessageSnapshotRow>(SNAPSHOT_ROW.bind({user_id: userId, item_id: itemId}));
		return row?.snapshot ? row : null;
	},

	async getSnapshots(
		userId: UserID,
		itemIds: ReadonlyArray<SavedMessageItemID>,
	): Promise<Map<string, SavedMessageSnapshotRow>> {
		const rows = await mapLimited(itemIds, READ_CONCURRENCY, (itemId) => SavedMessageStore.getSnapshot(userId, itemId));
		return new Map(
			rows.filter((row): row is SavedMessageSnapshotRow => row !== null).map((row) => [row.item_id.toString(), row]),
		);
	},

	async writeSnapshot(row: SavedMessageSnapshotRow): Promise<void> {
		await upsertOne(SavedMessageSnapshots.upsertAll(row));
	},

	async deleteItemRows(item: SavedMessageItemRow): Promise<void> {
		const at = itemDeleteMicros();
		await deleteOneOrMany(SavedMessageSnapshots.deleteByPkAt({user_id: item.user_id, item_id: item.item_id}, at));
		await deleteOneOrMany(
			SavedMessageItems.deleteByPkAt({user_id: item.user_id, bucket: item.bucket, item_id: item.item_id}, at),
		);
	},

	async deleteBuckets(userId: UserID): Promise<void> {
		await deleteOneOrMany(SavedMessageItemBuckets.deletePartition({user_id: userId}));
	},
};

// SPDX-License-Identifier: AGPL-3.0-or-later

import {type AttachmentID, createAttachmentID, type FavoriteItemID, type UserID} from '@app/api/BrandedTypes';
import {
	BatchBuilder,
	deleteOneOrMany,
	executeConditional,
	executeEach,
	fetchMany,
	fetchOne,
	upsertOne,
} from '@app/api/database/CassandraQueryExecution';
import type {DbOp, PreparedQuery} from '@app/api/database/CassandraTypes';
import type {
	FavoriteItemRow,
	FavoritesFileRow,
	FavoritesKeyRow,
	FavoritesSourceRow,
	FavoritesStateRow,
} from '@app/api/database/types/FavoritesTypes';
import type {UserSettingsRow} from '@app/api/database/types/UserTypes';
import {referencedAttachmentId} from '@app/api/favorites/FavoriteItem';
import {bucketForItemId, compareBigInt, sourceAttachmentId} from '@app/api/favorites/FavoritesKeys';
import {
	FavoriteItems,
	FavoritesBuckets,
	FavoritesFiles,
	FavoritesKeys,
	FavoritesSources,
	FavoritesState,
	UserSettings,
} from '@app/api/Tables';

const WRITE_CONCURRENCY = 16;
const BUCKET_PAGE = 500;

const GET_ITEM = FavoriteItems.selectCql({
	where: [FavoriteItems.where.eq('user_id'), FavoriteItems.where.eq('bucket'), FavoriteItems.where.eq('item_id')],
	limit: 1,
});
const PAGE_BUCKET = FavoriteItems.select({
	where: [FavoriteItems.where.eq('user_id'), FavoriteItems.where.eq('bucket')],
	orderBy: {col: 'item_id', direction: 'DESC'},
	limit: BUCKET_PAGE,
});
const PAGE_BUCKET_BEFORE = FavoriteItems.select({
	where: [FavoriteItems.where.eq('user_id'), FavoriteItems.where.eq('bucket'), FavoriteItems.where.lt('item_id')],
	orderBy: {col: 'item_id', direction: 'DESC'},
	limit: BUCKET_PAGE,
});
const LIST_BUCKETS = FavoritesBuckets.selectCql({
	where: FavoritesBuckets.where.eq('user_id'),
	orderBy: {col: 'bucket', direction: 'DESC'},
});
const GET_KEY = FavoritesKeys.selectCql({
	where: [FavoritesKeys.where.eq('user_id'), FavoritesKeys.where.eq('dedupe_key')],
	limit: 1,
});
const GET_FILE = FavoritesFiles.selectCql({
	where: [FavoritesFiles.where.eq('user_id'), FavoritesFiles.where.eq('attachment_id')],
	limit: 1,
});
const LIST_SOURCE_REFS = FavoritesSources.select({where: FavoritesSources.where.eq('attachment_id')});
const STATE_USERS_FIRST = FavoritesState.select({columns: ['user_id'], limit: 500});
const STATE_USERS_AFTER = FavoritesState.select({
	columns: ['user_id'],
	where: FavoritesState.where.tokenGt('user_id', 'after_user_id'),
	limit: 500,
});
const GET_STATE = FavoritesState.selectCql({where: FavoritesState.where.eq('user_id'), limit: 1});
const GET_SETTINGS_PREFERENCES = UserSettings.selectCql({
	columns: ['user_id', 'synced_preferences', 'version'],
	where: UserSettings.where.eq('user_id'),
	limit: 1,
});

type ItemPatch = Partial<{
	[K in Exclude<keyof FavoriteItemRow, 'user_id' | 'bucket' | 'item_id'>]: DbOp<FavoriteItemRow[K]>;
}>;
type StatePatch = Partial<{[K in Exclude<keyof FavoritesStateRow, 'user_id'>]: DbOp<FavoritesStateRow[K]>}>;

export interface FavoritesPage {
	rows: Array<FavoriteItemRow>;
	exhausted: boolean;
}

function isWholeRow(row: FavoriteItemRow): boolean {
	return row.favorited_at != null && row.kind != null;
}

export class FavoritesRepository {
	async getItem(userId: UserID, itemId: FavoriteItemID): Promise<FavoriteItemRow | null> {
		const row = await fetchOne<FavoriteItemRow>(GET_ITEM, {
			user_id: userId,
			bucket: bucketForItemId(itemId),
			item_id: itemId,
		});
		return row && isWholeRow(row) ? row : null;
	}

	async getItems(userId: UserID, itemIds: ReadonlyArray<FavoriteItemID>): Promise<Array<FavoriteItemRow>> {
		const rows = await Promise.all(itemIds.map((itemId) => this.getItem(userId, itemId)));
		return rows.filter((row): row is FavoriteItemRow => row !== null);
	}

	async listBuckets(userId: UserID): Promise<Array<number>> {
		const rows = await fetchMany<{bucket: number}>(LIST_BUCKETS, {user_id: userId});
		return rows.map((row) => row.bucket).sort((a, b) => b - a);
	}

	async pageItems(
		userId: UserID,
		options: {before?: FavoriteItemID | null; limit: number; buckets?: ReadonlyArray<number>},
	): Promise<FavoritesPage> {
		const buckets = options.buckets ?? (await this.listBuckets(userId));
		const rows: Array<FavoriteItemRow> = [];
		for await (const page of this.scanItems(userId, buckets, options.before ?? null)) {
			rows.push(...page);
			if (rows.length > options.limit) return {rows: rows.slice(0, options.limit), exhausted: false};
		}
		return {rows, exhausted: true};
	}

	async *walkItems(userId: UserID, pageSize = BUCKET_PAGE): AsyncGenerator<Array<FavoriteItemRow>> {
		let pending: Array<FavoriteItemRow> = [];
		for await (const page of this.scanItems(userId, await this.listBuckets(userId), null)) {
			pending.push(...page);
			while (pending.length >= pageSize) {
				yield pending.slice(0, pageSize);
				pending = pending.slice(pageSize);
			}
		}
		if (pending.length > 0) yield pending;
	}

	private async *scanItems(
		userId: UserID,
		buckets: ReadonlyArray<number>,
		before: FavoriteItemID | null,
	): AsyncGenerator<Array<FavoriteItemRow>> {
		const startBucket = before === null ? null : bucketForItemId(before);
		for (const bucket of buckets) {
			if (startBucket !== null && bucket > startBucket) continue;
			let cursor = bucket === startBucket ? before : null;
			for (;;) {
				const rows = (
					await fetchMany<FavoriteItemRow>(
						cursor === null
							? PAGE_BUCKET.bind({user_id: userId, bucket})
							: PAGE_BUCKET_BEFORE.bind({user_id: userId, bucket, item_id: cursor}),
					)
				).sort((a, b) => compareBigInt(b.item_id, a.item_id));
				const whole = rows.filter(isWholeRow);
				if (whole.length > 0) yield whole;
				if (rows.length < BUCKET_PAGE) break;
				cursor = rows.at(-1)!.item_id;
			}
		}
	}

	itemWrites(row: FavoriteItemRow, keys: ReadonlyArray<string>, writtenAtMicros?: bigint): Array<PreparedQuery> {
		const queries: Array<PreparedQuery> = [
			writtenAtMicros === undefined ? FavoriteItems.upsertAll(row) : FavoriteItems.upsertAllAt(row, writtenAtMicros, 0),
			FavoritesBuckets.upsertAll({user_id: row.user_id, bucket: row.bucket}),
		];
		for (const key of keys) {
			const keyRow: FavoritesKeyRow = {user_id: row.user_id, dedupe_key: key, item_id: row.item_id};
			queries.push(
				writtenAtMicros === undefined
					? FavoritesKeys.upsertAll(keyRow)
					: FavoritesKeys.upsertAllAt(keyRow, writtenAtMicros, 0),
			);
		}
		for (const ref of sourceRefsOf([row])) {
			queries.push(
				writtenAtMicros === undefined
					? FavoritesSources.upsertAll(ref)
					: FavoritesSources.upsertAllAt(ref, writtenAtMicros, 0),
			);
		}
		return queries;
	}

	async writeItem(row: FavoriteItemRow, keys: ReadonlyArray<string>): Promise<void> {
		const batch = new BatchBuilder();
		for (const query of this.itemWrites(row, keys)) batch.addPrepared(query);
		await batch.execute();
	}

	async writeMany(queries: ReadonlyArray<PreparedQuery>): Promise<void> {
		await executeEach(queries, WRITE_CONCURRENCY);
	}

	async patchItem(userId: UserID, itemId: FavoriteItemID, patch: ItemPatch): Promise<void> {
		await upsertOne(
			FavoriteItems.patchByPk({user_id: userId, bucket: bucketForItemId(itemId), item_id: itemId}, patch),
		);
	}

	patchItemQuery(userId: UserID, itemId: FavoriteItemID, patch: ItemPatch): PreparedQuery {
		return FavoriteItems.patchByPk({user_id: userId, bucket: bucketForItemId(itemId), item_id: itemId}, patch);
	}

	async deleteItem(row: FavoriteItemRow): Promise<void> {
		const keys = [...(row.dedupe_keys ?? [])];
		const owners = await Promise.all(keys.map((key) => this.findKey(row.user_id, key)));
		const batch = new BatchBuilder();
		batch.addPrepared(this.deleteItemRowQuery(row));
		for (const [index, key] of keys.entries()) {
			if (owners[index] !== row.item_id) continue;
			batch.addPrepared(FavoritesKeys.deleteByPk({user_id: row.user_id, dedupe_key: key}));
		}
		if (row.stored_attachment_id !== null) {
			batch.addPrepared(FavoritesFiles.deleteByPk({user_id: row.user_id, attachment_id: row.stored_attachment_id}));
		}
		for (const ref of sourceRefsOf([row], {includeStored: true})) batch.addPrepared(FavoritesSources.deleteByPk(ref));
		await batch.execute();
	}

	async sourceRefs(attachmentId: AttachmentID): Promise<Array<FavoritesSourceRow>> {
		return fetchMany<FavoritesSourceRow>(LIST_SOURCE_REFS.bind({attachment_id: attachmentId}));
	}

	async writeSourceRefs(rows: ReadonlyArray<FavoriteItemRow>): Promise<void> {
		await executeEach(
			sourceRefsOf(rows).map((ref) => FavoritesSources.upsertAll(ref)),
			WRITE_CONCURRENCY,
		);
	}

	async deleteSourceRefs(refs: ReadonlyArray<FavoritesSourceRow>): Promise<void> {
		await executeEach(
			refs.map((ref) => FavoritesSources.deleteByPk(ref)),
			WRITE_CONCURRENCY,
		);
	}

	async deleteItemRow(row: FavoriteItemRow): Promise<void> {
		await deleteOneOrMany(this.deleteItemRowQuery(row));
	}

	private deleteItemRowQuery(row: FavoriteItemRow): PreparedQuery {
		return FavoriteItems.deleteByPk({user_id: row.user_id, bucket: row.bucket, item_id: row.item_id});
	}

	async keyIndex(userId: UserID, rows: Iterable<FavoriteItemRow>): Promise<Map<string, FavoriteItemID>> {
		const claims = new Map<string, Array<FavoriteItemID>>();
		for (const row of rows) {
			for (const key of row.dedupe_keys ?? []) claims.set(key, [...(claims.get(key) ?? []), row.item_id]);
		}
		const index = new Map<string, FavoriteItemID>();
		const contested: Array<string> = [];
		for (const [key, itemIds] of claims) {
			if (itemIds.length === 1) index.set(key, itemIds[0]!);
			else contested.push(key);
		}
		for (let i = 0; i < contested.length; i += WRITE_CONCURRENCY) {
			const chunk = contested.slice(i, i + WRITE_CONCURRENCY);
			const owners = await Promise.all(chunk.map((key) => this.findKey(userId, key)));
			for (const [offset, owner] of owners.entries()) {
				if (owner !== null) index.set(chunk[offset]!, owner);
			}
		}
		return index;
	}

	async findKey(userId: UserID, key: string): Promise<FavoriteItemID | null> {
		const row = await fetchOne<FavoritesKeyRow>(GET_KEY, {user_id: userId, dedupe_key: key});
		return row?.item_id ?? null;
	}

	async findByKeys(userId: UserID, keys: ReadonlyArray<string>): Promise<FavoriteItemRow | null> {
		const hits = await Promise.all(keys.map((key) => this.findKey(userId, key)));
		for (const itemId of hits) {
			if (itemId === null) continue;
			const row = await this.getItem(userId, itemId);
			if (row) return row;
		}
		return null;
	}

	async addKeys(userId: UserID, itemId: FavoriteItemID, keys: ReadonlyArray<string>): Promise<void> {
		await executeEach(
			keys.map((key) => FavoritesKeys.upsertAll({user_id: userId, dedupe_key: key, item_id: itemId})),
			WRITE_CONCURRENCY,
		);
	}

	storedFileWrites(file: FavoritesFileRow, writtenAtMicros?: bigint): Array<PreparedQuery> {
		return [
			writtenAtMicros === undefined
				? FavoritesFiles.upsertAll(file)
				: FavoritesFiles.upsertAllAt(file, writtenAtMicros, 0),
		];
	}

	async deleteStoredFile(userId: UserID, attachmentId: AttachmentID): Promise<void> {
		await deleteOneOrMany(FavoritesFiles.deleteByPk({user_id: userId, attachment_id: attachmentId}));
	}

	async getFile(userId: UserID, attachmentId: AttachmentID): Promise<FavoritesFileRow | null> {
		return fetchOne<FavoritesFileRow>(GET_FILE, {user_id: userId, attachment_id: attachmentId});
	}

	async readSettings(userId: UserID): Promise<Pick<UserSettingsRow, 'synced_preferences' | 'version'> | null> {
		return fetchOne<Pick<UserSettingsRow, 'synced_preferences' | 'version'>>(GET_SETTINGS_PREFERENCES, {
			user_id: userId,
		});
	}

	async getState(userId: UserID): Promise<FavoritesStateRow | null> {
		return fetchOne<FavoritesStateRow>(GET_STATE, {user_id: userId});
	}

	async createState(row: FavoritesStateRow): Promise<boolean> {
		return executeConditional(FavoritesState.insertIfNotExists(row));
	}

	async compareAndSetState(userId: UserID, expectedEpoch: bigint, patch: StatePatch): Promise<boolean> {
		return executeConditional(
			FavoritesState.conditionalPatchByPk({user_id: userId}, patch, {state_epoch: expectedEpoch}),
		);
	}

	async deleteState(userId: UserID, expectedEpoch: bigint): Promise<boolean> {
		return executeConditional(FavoritesState.conditionalDeleteByPk({user_id: userId}, {state_epoch: expectedEpoch}));
	}

	async stateUsersAfter(after: UserID | null): Promise<Array<UserID>> {
		const rows = await fetchMany<{user_id: UserID}>(
			after === null ? STATE_USERS_FIRST.bind({}) : STATE_USERS_AFTER.bind({after_user_id: after}),
		);
		return rows.map((row) => row.user_id);
	}

	async *walkStateUsers(): AsyncGenerator<Array<UserID>> {
		let after: UserID | null = null;
		for (;;) {
			const userIds = await this.stateUsersAfter(after);
			if (userIds.length === 0) return;
			yield userIds;
			after = userIds.at(-1)!;
		}
	}

	async deleteUserRows(userId: UserID): Promise<Array<FavoriteItemRow>> {
		const stored: Array<FavoriteItemRow> = [];
		for (const bucket of await this.listBuckets(userId)) {
			let before: FavoriteItemID | null = null;
			for (;;) {
				const rows: Array<FavoriteItemRow> = await fetchMany<FavoriteItemRow>(
					before === null
						? PAGE_BUCKET.bind({user_id: userId, bucket})
						: PAGE_BUCKET_BEFORE.bind({user_id: userId, bucket, item_id: before}),
				);
				stored.push(...rows.filter((row) => row.stored_attachment_id !== null));
				await executeEach(
					rows.flatMap((row) =>
						[...(row.dedupe_keys ?? [])].map((key) => FavoritesKeys.deleteByPk({user_id: userId, dedupe_key: key})),
					),
					WRITE_CONCURRENCY,
				);
				await this.deleteSourceRefs(sourceRefsOf(rows, {includeStored: true}));
				if (rows.length < BUCKET_PAGE) break;
				before = rows.reduce((min, row) => (compareBigInt(row.item_id, min) < 0 ? row.item_id : min), rows[0]!.item_id);
			}
			await deleteOneOrMany(FavoriteItems.deletePartition({user_id: userId, bucket}));
		}
		await executeEach(
			stored.map((row) => FavoritesFiles.deleteByPk({user_id: userId, attachment_id: row.stored_attachment_id!})),
			WRITE_CONCURRENCY,
		);
		await deleteOneOrMany(FavoritesBuckets.deletePartition({user_id: userId}));
		return stored;
	}
}

function sourceRefsOf(
	rows: ReadonlyArray<FavoriteItemRow>,
	options: {includeStored?: boolean} = {},
): Array<FavoritesSourceRow> {
	const refs: Array<FavoritesSourceRow> = [];
	for (const row of rows) {
		const attachmentId = options.includeStored ? sourceAttachmentId(row) : referencedAttachmentId(row);
		if (attachmentId === null) continue;
		refs.push({attachment_id: createAttachmentID(attachmentId), user_id: row.user_id, item_id: row.item_id});
	}
	return refs;
}

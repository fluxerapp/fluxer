// SPDX-License-Identifier: AGPL-3.0-or-later

import {createSavedMessageItemID, type SavedMessageItemID, type UserID} from '@app/api/BrandedTypes';
import type {SavedMessageItemRow} from '@app/api/database/types/SavedMessageItemTypes';
import {Logger} from '@app/api/Logger';
import {getSavedMessageSearchService} from '@app/api/SearchFactory';
import {
	decodeSnapshot,
	type SavedMessageSnapshot,
	snapshotSearchText,
} from '@app/api/saved_messages/SavedMessageSnapshot';
import {SavedMessageStore} from '@app/api/saved_messages/SavedMessageStore';
import type {
	SavedMessageSearchFilters,
	SearchableSavedMessage,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';

const FALLBACK_SCAN = 500;
const FALLBACK_BUDGET_MS = 250;

function savedMessageDocument(item: SavedMessageItemRow, snapshot: SavedMessageSnapshot): SearchableSavedMessage {
	const text = snapshotSearchText(snapshot);
	const origin = snapshot.origin;
	const author = snapshot.message.author;
	return {
		id: item.item_id.toString(),
		userId: item.user_id.toString(),
		name: item.name ?? '',
		tags: [...(item.tags ?? [])],
		content: text.content,
		mentionNames: text.mentionNames,
		mentionUserIds: snapshot.message.mentions.map((user) => user.id),
		embedText: text.embedText,
		authorId: author.id,
		authorName: [author.username, author.global_name].filter(Boolean).join(' '),
		guildId: item.guild_id?.toString() ?? '',
		channelId: item.channel_id.toString(),
		originName: [
			origin.guild?.name,
			origin.channel.name,
			origin.thread_parent?.name,
			...(origin.recipients ?? []).flatMap((user) => [user.username, user.global_name]),
		]
			.filter((part): part is string => typeof part === 'string' && part.length > 0)
			.join(' '),
		filename: text.filenames,
		hasAttachment: text.filenames.length > 0,
		messageAt: new Date(snapshot.message.timestamp).getTime(),
		savedAt: item.saved_at.getTime(),
	};
}

export async function indexSavedMessageItems(
	userId: UserID,
	itemIds: ReadonlyArray<SavedMessageItemID>,
	removeIds: ReadonlyArray<string>,
): Promise<void> {
	const search = getSavedMessageSearchService();
	if (!search) return;
	await search.ready();
	if (removeIds.length > 0) await search.deleteDocuments([...removeIds]);
	if (itemIds.length === 0) return;
	const items = await SavedMessageStore.getItems(userId, itemIds);
	const snapshots = await SavedMessageStore.getSnapshots(
		userId,
		items.map((item) => item.item_id),
	);
	const docs: Array<SearchableSavedMessage> = [];
	const indexed: Array<SavedMessageItemRow> = [];
	for (const item of items) {
		const row = snapshots.get(item.item_id.toString());
		const snapshot = row ? decodeSnapshot(row.snapshot) : null;
		if (!snapshot) continue;
		docs.push(savedMessageDocument(item, snapshot));
		indexed.push(item);
	}
	const gone = itemIds.map(String).filter((id) => !indexed.some((item) => item.item_id.toString() === id));
	if (docs.length > 0) await search.bulkIndexDocuments(docs);
	if (gone.length > 0) await search.deleteDocuments(gone);
}

async function reindexSavedMessagesForUser(userId: UserID): Promise<number> {
	const search = getSavedMessageSearchService();
	if (!search) return 0;
	await search.ready();
	let count = 0;
	for await (const items of SavedMessageStore.walkItems(userId)) {
		const snapshots = await SavedMessageStore.getSnapshots(
			userId,
			items.map((item) => item.item_id),
		);
		const docs = items.flatMap((item) => {
			const row = snapshots.get(item.item_id.toString());
			const snapshot = row ? decodeSnapshot(row.snapshot) : null;
			return snapshot ? [savedMessageDocument(item, snapshot)] : [];
		});
		if (docs.length > 0) await search.bulkIndexDocuments(docs);
		count += docs.length;
	}
	return count;
}

function fold(value: string): string {
	return value
		.normalize('NFKD')
		.replace(/\p{Diacritic}/gu, '')
		.toLowerCase();
}

function score(doc: SearchableSavedMessage, words: ReadonlyArray<string>): number {
	const fields = [
		{text: fold(doc.name), weight: 4},
		{text: fold(doc.tags.join(' ')), weight: 3},
		{text: fold(doc.content), weight: 3},
		{text: fold(doc.authorName), weight: 2},
		{text: fold(doc.originName), weight: 2},
		{text: fold(doc.mentionNames), weight: 1},
		{text: fold(doc.embedText), weight: 1},
		{text: fold(doc.filename.join(' ')), weight: 1},
	];
	let total = 0;
	for (const word of words) {
		let best = 0;
		for (const field of fields) {
			const index = field.text.indexOf(word);
			if (index < 0) continue;
			const atWordStart = index === 0 || /[\s\-_.]/.test(field.text[index - 1]!);
			best = Math.max(best, field.weight * (atWordStart ? 2 : 1));
		}
		if (best === 0) return 0;
		total += best;
	}
	return total;
}

function matchesFilters(doc: SearchableSavedMessage, filters: SavedMessageSearchFilters): boolean {
	if (filters.guildId && doc.guildId !== filters.guildId) return false;
	if (filters.channelId && doc.channelId !== filters.channelId) return false;
	if (filters.authorId && doc.authorId !== filters.authorId) return false;
	if (filters.hasAttachment && !doc.hasAttachment) return false;
	return true;
}

export async function searchSavedMessages(
	query: string,
	filters: SavedMessageSearchFilters,
	options: {limit: number; cursor?: Array<string>},
): Promise<{ids: Array<SavedMessageItemID>; cursor: Array<string> | null; partial: boolean; scanned: number}> {
	const search = getSavedMessageSearchService();
	if (search) {
		try {
			await search.ready();
			const result = await search.search(query, filters, {limit: options.limit, cursor: options.cursor});
			return {
				ids: result.hits.map((hit) => createSavedMessageItemID(BigInt(hit.id))),
				cursor: result.hits.length >= options.limit && result.cursor ? result.cursor : null,
				partial: false,
				scanned: 0,
			};
		} catch (error) {
			Logger.warn({error}, 'Bookmark search failed, scanning instead');
		}
	}
	return scanSavedMessages(query, filters, options.limit);
}

async function scanSavedMessages(
	query: string,
	filters: SavedMessageSearchFilters,
	limit: number,
): Promise<{ids: Array<SavedMessageItemID>; cursor: null; partial: boolean; scanned: number}> {
	const startedAt = Date.now();
	const userId = BigInt(filters.userId) as UserID;
	const words = fold(query)
		.split(/\s+/)
		.filter((word) => word.length > 0);
	const hits: Array<{id: SavedMessageItemID; score: number}> = [];
	let scanned = 0;
	let partial = false;
	const page = await SavedMessageStore.pageItems(userId, {before: null, limit: FALLBACK_SCAN});
	const snapshots = await SavedMessageStore.getSnapshots(
		userId,
		page.rows.map((item) => item.item_id),
	);
	for (const item of page.rows) {
		if (Date.now() - startedAt > FALLBACK_BUDGET_MS) {
			partial = true;
			break;
		}
		scanned++;
		const row = snapshots.get(item.item_id.toString());
		const snapshot = row ? decodeSnapshot(row.snapshot) : null;
		if (!snapshot) continue;
		const doc = savedMessageDocument(item, snapshot);
		if (!matchesFilters(doc, filters)) continue;
		const value = score(doc, words);
		if (value > 0) hits.push({id: item.item_id, score: value});
	}
	if (!page.exhausted) partial = true;
	hits.sort((a, b) => b.score - a.score || (a.id > b.id ? -1 : 1));
	return {ids: hits.slice(0, limit).map((hit) => hit.id), cursor: null, partial, scanned};
}

export async function reindexAllSavedMessages(onUser: () => Promise<void>): Promise<number> {
	const search = getSavedMessageSearchService();
	if (!search) return 0;
	await search.ready();
	await search.deleteAllDocuments();
	let indexed = 0;
	let after: UserID | null = null;
	for (;;) {
		const users: Array<UserID> = await SavedMessageStore.pageIndexUsers(after);
		if (users.length === 0) return indexed;
		for (const userId of users) {
			indexed += await reindexSavedMessagesForUser(userId);
			await onUser();
		}
		after = users.at(-1)!;
	}
}

export function itemIdsOf(values: ReadonlyArray<string>): Array<SavedMessageItemID> {
	return values.map((value) => createSavedMessageItemID(BigInt(value)));
}

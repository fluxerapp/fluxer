// SPDX-License-Identifier: AGPL-3.0-or-later

import {Readable} from 'node:stream';
import type {UserID} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import {SavedMessage} from '@app/api/models/SavedMessage';
import {getSavedMessageSearchService} from '@app/api/SearchFactory';
import type {SavedMessageService} from '@app/api/saved_messages/SavedMessageService';
import {SavedMessageStore} from '@app/api/saved_messages/SavedMessageStore';

export async function deleteSavedMessageAccountData(userId: UserID): Promise<void> {
	for (let pass = 0; pass < 2; pass++) {
		for await (const items of SavedMessageStore.walkItems(userId)) {
			for (const item of items) await SavedMessageStore.deleteItemRows(item);
		}
	}
	await SavedMessageStore.deleteAllIndex(userId);
	await SavedMessageStore.deleteBuckets(userId);
	const search = getSavedMessageSearchService();
	if (!search) return;
	await search
		.ready()
		.then(() => search.deleteUserDocuments(userId.toString()))
		.catch((error) => Logger.warn({error}, 'Failed to delete bookmark search documents of a deleted account'));
}

export function savedMessagesExport(userId: UserID, service: SavedMessageService): Readable {
	async function* pages(): AsyncGenerator<string> {
		yield '[';
		let first = true;
		for await (const items of SavedMessageStore.walkItems(userId)) {
			const snapshots = await SavedMessageStore.getSnapshots(
				userId,
				items.map((item) => item.item_id),
			);
			for (const item of items) {
				const entry = service.frozenResponse(item, snapshots.get(item.item_id.toString()) ?? null);
				yield `${first ? '' : ','}\n${JSON.stringify(entry)}`;
				first = false;
			}
		}
		yield '\n]\n';
	}
	return Readable.from(pages());
}

export async function savedMessageIndexRows(userId: UserID): Promise<Array<SavedMessage>> {
	const rows: Array<SavedMessage> = [];
	for await (const page of SavedMessageStore.walkIndex(userId)) rows.push(...page.map((row) => new SavedMessage(row)));
	return rows;
}

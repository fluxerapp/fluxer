// SPDX-License-Identifier: AGPL-3.0-or-later

import type {CountedSetManager} from '@app/features/messaging/state/CountedSetManager';
import type {UserPartial} from '@fluxer/schema/src/domains/user/UserResponseSchemas';

export interface CountedSetUsersPage {
	items: ReadonlyArray<UserPartial>;
	hasMore?: boolean;
	nextAfter?: string | null;
}

export interface CountedSetUsersQuery {
	limit?: number;
	after?: string;
}

export interface CountedSetUsersFetchOptions extends CountedSetUsersQuery {
	totalCount?: number;
}

export type CountedSetUsersRequest = (query: CountedSetUsersQuery) => Promise<CountedSetUsersPage>;

export async function fetchCountedSetUsers<K, W>(
	store: CountedSetManager<K, W>,
	messageId: string,
	item: K,
	options: CountedSetUsersFetchOptions,
	request: CountedSetUsersRequest,
): Promise<ReadonlyArray<UserPartial>> {
	const {limit, after, totalCount} = options;
	const requestId = store.handleFetchPending(messageId, item);
	try {
		const page = await request({limit, after});
		store.handleFetchSuccess(
			after !== undefined ? 'append' : 'replace',
			messageId,
			page.items,
			item,
			limit,
			page.hasMore,
			totalCount,
			requestId,
			page.nextAfter,
		);
		return page.items;
	} catch (error) {
		store.handleFetchError(messageId, item, requestId);
		throw error;
	}
}

export async function loadMoreCountedSetUsers<K, W>(
	store: CountedSetManager<K, W>,
	messageId: string,
	item: K,
	options: {limit: number; totalCount?: number},
	request: CountedSetUsersRequest,
): Promise<void> {
	if (store.getFetchStatus(messageId, item) === 'pending') return;
	if (!store.getHasMore(messageId, item)) return;
	const after = store.getLastUserId(messageId, item);
	if (!after) return;
	try {
		await fetchCountedSetUsers(store, messageId, item, {...options, after}, request);
	} catch {}
}

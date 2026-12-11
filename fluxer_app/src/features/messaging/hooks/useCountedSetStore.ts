// SPDX-License-Identifier: AGPL-3.0-or-later

import type {CountedSetManager, FetchStatus} from '@app/features/messaging/state/CountedSetManager';
import type {User} from '@app/features/user/models/User';
import {useCallback, useEffect, useSyncExternalStore} from 'react';

export interface CountedSetUsersSnapshot {
	users: ReadonlyArray<User>;
	fetchStatus: FetchStatus;
	hasMore: boolean;
	initialFetchLimit: number;
}

export function useCountedSetItems<K, W>(store: CountedSetManager<K, W>, messageId: string): ReadonlyArray<W> {
	const subscribe = useCallback(
		(listener: () => void) => store.subscribeMessage(messageId, listener),
		[store, messageId],
	);
	const getSnapshot = useCallback(() => store.getItems(messageId), [store, messageId]);
	return useSyncExternalStore(subscribe, getSnapshot, getSnapshot);
}

export function useCountedSetUsers<K, W>(
	store: CountedSetManager<K, W>,
	messageId: string,
	item: K | null,
): CountedSetUsersSnapshot {
	const subscribe = useCallback(
		(listener: () => void) => (item === null ? () => {} : store.subscribeItem(messageId, item, listener)),
		[store, item, messageId],
	);
	const getSnapshot = useCallback(
		() => (item === null ? 0 : store.getUsersVersion(messageId, item)),
		[store, item, messageId],
	);
	useSyncExternalStore(subscribe, getSnapshot, getSnapshot);
	if (item === null) return {users: [], fetchStatus: 'idle', hasMore: false, initialFetchLimit: 0};
	return {
		users: store.getUsers(messageId, item),
		fetchStatus: store.getFetchStatus(messageId, item),
		hasMore: store.getHasMore(messageId, item),
		initialFetchLimit: store.getInitialFetchLimit(messageId, item),
	};
}

interface CountedSetUsersPageOptions<K, W> {
	store: CountedSetManager<K, W>;
	messageId: string;
	item: K | null;
	totalCount: number;
	initialLimit: number;
	isOpen: boolean;
	fetchFirstPage: (item: K) => Promise<unknown>;
	fetchNextPage: (item: K) => void;
}

export interface CountedSetUsersPage {
	users: ReadonlyArray<User>;
	fetchStatus: FetchStatus;
	isLoading: boolean;
	hasMore: boolean;
	loadMore: () => void;
}

export function useCountedSetUsersPage<K, W>({
	store,
	messageId,
	item,
	totalCount,
	initialLimit,
	isOpen,
	fetchFirstPage,
	fetchNextPage,
}: CountedSetUsersPageOptions<K, W>): CountedSetUsersPage {
	const {users, fetchStatus, hasMore, initialFetchLimit} = useCountedSetUsers(store, messageId, item);
	useEffect(() => {
		if (!isOpen || item === null || fetchStatus === 'pending' || totalCount <= 0) return;
		const desiredInitialLimit = Math.min(initialLimit, totalCount);
		if (
			fetchStatus !== 'idle' &&
			(fetchStatus !== 'success' || initialFetchLimit >= desiredInitialLimit || users.length >= desiredInitialLimit)
		) {
			return;
		}
		fetchFirstPage(item).catch(() => {});
	}, [fetchFirstPage, fetchStatus, initialFetchLimit, initialLimit, isOpen, item, totalCount, users.length]);
	const loadMore = useCallback(() => {
		if (item !== null) fetchNextPage(item);
	}, [fetchNextPage, item]);
	return {users, fetchStatus, isLoading: fetchStatus === 'pending', hasMore, loadMore};
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {CountedSetManager, FetchStatus} from '@app/features/messaging/state/CountedSetManager';
import type {User} from '@app/features/user/models/User';
import {useCallback, useEffect, useRef, useState, useSyncExternalStore} from 'react';

export interface CountedSetUsersSnapshot {
	users: ReadonlyArray<User>;
	fetchStatus: FetchStatus;
	hasMore: boolean;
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
	if (item === null) return {users: [], fetchStatus: 'idle', hasMore: false};
	return {
		users: store.getUsers(messageId, item),
		fetchStatus: store.getFetchStatus(messageId, item),
		hasMore: store.getHasMore(messageId, item),
	};
}

interface CountedSetUsersPageOptions<K, W> {
	store: CountedSetManager<K, W>;
	messageId: string;
	item: K | null;
	totalCount: number;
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
	isOpen,
	fetchFirstPage,
	fetchNextPage,
}: CountedSetUsersPageOptions<K, W>): CountedSetUsersPage {
	const {users, fetchStatus, hasMore} = useCountedSetUsers(store, messageId, item);
	const revalidatedKeys = useRef(new Set<string>());
	const [revalidatingInBackground, setRevalidatingInBackground] = useState(false);
	const hasCachedUsers = users.length > 0;
	useEffect(() => {
		if (!isOpen) {
			revalidatedKeys.current.clear();
			return;
		}
		if (item === null || fetchStatus === 'pending' || totalCount <= 0) return;
		const key = store.entryKey(messageId, item);
		if (fetchStatus !== 'idle' && revalidatedKeys.current.has(key)) return;
		revalidatedKeys.current.add(key);
		setRevalidatingInBackground(hasCachedUsers);
		fetchFirstPage(item).catch(() => {});
	}, [fetchFirstPage, fetchStatus, hasCachedUsers, isOpen, item, messageId, store, totalCount]);
	const loadMore = useCallback(() => {
		if (item === null) return;
		setRevalidatingInBackground(false);
		fetchNextPage(item);
	}, [fetchNextPage, item]);
	return {
		users,
		fetchStatus,
		isLoading: fetchStatus === 'pending' && !revalidatingInBackground,
		hasMore,
		loadMore,
	};
}

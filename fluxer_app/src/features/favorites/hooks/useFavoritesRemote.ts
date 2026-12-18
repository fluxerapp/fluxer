// SPDX-License-Identifier: AGPL-3.0-or-later

import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import FavoriteItems, {type FavoriteKindFilter} from '@app/features/favorites/state/FavoriteItems';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {useCallback, useEffect, useRef, useState} from 'react';

const SEARCH_DEBOUNCE_MS = 120;
const MIN_QUERY_LENGTH = 2;
const logger = new Logger('FavoritesRemote');

interface FavoritesRemoteResults {
	items: ReadonlyArray<FavoriteItem>;
	partial: boolean;
	scanned: number;
	pending: boolean;
	exhausted: boolean;
	failed: boolean;
	loadMore: () => void;
}

interface RemoteState {
	items: ReadonlyArray<FavoriteItem>;
	partial: boolean;
	scanned: number;
	pending: boolean;
	cursor: string | null;
	exhausted: boolean;
	failed: boolean;
}

const EMPTY: RemoteState = {
	items: [],
	partial: false,
	scanned: 0,
	pending: false,
	cursor: null,
	exhausted: true,
	failed: false,
};

function startState(paging: boolean, searching: boolean): RemoteState {
	if (paging) return {...EMPTY, cursor: FavoriteItems.oldestHeldId, exhausted: false};
	return {...EMPTY, pending: searching};
}

function isAbort(error: unknown): boolean {
	return error instanceof DOMException && error.name === 'AbortError';
}

export function useFavoritesRemote({
	enabled,
	query,
	kind,
	searchLimit = 25,
}: {
	enabled: boolean;
	query: string;
	kind: FavoriteKindFilter;
	searchLimit?: number;
}): FavoritesRemoteResults {
	const trimmed = query.trim();
	const searching = enabled && trimmed.length >= MIN_QUERY_LENGTH;
	const paging = enabled && trimmed.length === 0;
	const configKey = `${searching}|${paging}|${kind}|${searchLimit}|${trimmed}`;
	const [state, setState] = useState<RemoteState>(() => startState(paging, searching));
	const [stateKey, setStateKey] = useState(configKey);
	if (stateKey !== configKey) {
		setStateKey(configKey);
		setState(startState(paging, searching));
	}
	const controllerRef = useRef<AbortController | null>(null);
	const loadingRef = useRef(false);

	useEffect(() => {
		const reset = () => {
			controllerRef.current?.abort();
			controllerRef.current = null;
			loadingRef.current = false;
		};
		if (!searching) return reset;
		const controller = new AbortController();
		controllerRef.current = controller;
		const timer = setTimeout(() => {
			FavoriteItemCommands.search(trimmed, kind, controller.signal, searchLimit)
				.then((response) => {
					if (controller.signal.aborted) return;
					setState({
						items: response.items.map((wire) => new FavoriteItem(wire)),
						partial: response.partial,
						scanned: response.scanned,
						pending: false,
						cursor: null,
						exhausted: true,
						failed: false,
					});
				})
				.catch((error: unknown) => {
					if (isAbort(error)) return;
					logger.warn('Favorites search failed:', error);
					setState((previous) => ({...previous, pending: false}));
				});
		}, SEARCH_DEBOUNCE_MS);
		return () => {
			clearTimeout(timer);
			reset();
		};
	}, [searching, paging, trimmed, kind, searchLimit]);

	const loadMore = useCallback(() => {
		if (!paging || loadingRef.current || state.exhausted) return;
		const controller = new AbortController();
		controllerRef.current = controller;
		loadingRef.current = true;
		setState((previous) => (previous.failed ? {...previous, failed: false} : previous));
		FavoriteItemCommands.fetchPage({kind, cursor: state.cursor, signal: controller.signal})
			.then((page) => {
				if (controller.signal.aborted) return;
				setState((previous) => ({
					...previous,
					items: [...previous.items, ...page.items.map((wire) => new FavoriteItem(wire))],
					cursor: page.next_cursor,
					exhausted: page.next_cursor === null,
				}));
			})
			.catch((error: unknown) => {
				if (isAbort(error) || controller.signal.aborted) return;
				logger.warn('Favorites paging failed:', error);
				setState((previous) => ({...previous, failed: true}));
			})
			.finally(() => {
				if (controllerRef.current === controller) loadingRef.current = false;
			});
	}, [paging, kind, state.cursor, state.exhausted]);

	return {
		items: state.items,
		partial: state.partial,
		scanned: state.scanned,
		pending: state.pending,
		exhausted: state.exhausted,
		failed: state.failed,
		loadMore,
	};
}

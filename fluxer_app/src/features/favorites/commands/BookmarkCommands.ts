// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import Bookmarks, {type BookmarkItem} from '@app/features/favorites/state/Bookmarks';
import SavedMessageState from '@app/features/messaging/state/SavedMessageState';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {ME} from '@fluxer/constants/src/AppConstants';
import type {
	FavoriteItemCreateEvent,
	FavoriteItemDeleteEvent,
	FavoriteItemUpdateEvent,
	SavedMessageItemCreateEvent,
	SavedMessageItemDeleteEvent,
	SavedMessageItemListResponse,
	SavedMessageItemUpdateEvent,
	SavedMessageSearchResponse,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';

const PAGE_SIZE = 50;
const SEARCH_LIMIT = 25;
const SEARCH_DEBOUNCE_MS = 120;
const logger = new Logger('Bookmarks');

let searchTimer: ReturnType<typeof setTimeout> | null = null;
let searchController: AbortController | null = null;

function isAbort(error: unknown): boolean {
	return error instanceof DOMException && error.name === 'AbortError';
}

async function requestPage(cursor: string | null): Promise<SavedMessageItemListResponse> {
	const response = await http.get<SavedMessageItemListResponse>(Endpoints.USER_FAVORITES(ME), {
		query: {kind: 'message', limit: PAGE_SIZE, ...(cursor ? {cursor} : {})},
	});
	return response.body;
}

export async function load(): Promise<void> {
	const generation = Bookmarks.beginLoad();
	try {
		Bookmarks.pageLoaded(generation, await requestPage(null), false);
	} catch (error) {
		Bookmarks.pageFailed(generation, false);
		logger.warn('Failed to load bookmarks:', error);
	}
}

export async function loadMore(): Promise<void> {
	const generation = Bookmarks.beginLoadMore();
	if (generation === null) return;
	try {
		Bookmarks.pageLoaded(generation, await requestPage(Bookmarks.cursor), true);
	} catch (error) {
		Bookmarks.pageFailed(generation, true);
		logger.warn('Failed to load more bookmarks:', error);
	}
}

function cancelSearch(): void {
	if (searchTimer !== null) clearTimeout(searchTimer);
	searchTimer = null;
	searchController?.abort();
	searchController = null;
}

function runSearch(): void {
	cancelSearch();
	if (!Bookmarks.searchActive) {
		Bookmarks.clearSearch();
		return;
	}
	const generation = Bookmarks.beginSearch();
	searchTimer = setTimeout(() => {
		searchTimer = null;
		const controller = new AbortController();
		searchController = controller;
		http
			.get<SavedMessageSearchResponse>(Endpoints.USER_FAVORITES_SEARCH(ME), {
				query: {
					kind: 'message',
					q: Bookmarks.query.trim(),
					limit: SEARCH_LIMIT,
					...(Bookmarks.onlyWithFiles ? {has: 'attachment'} : {}),
				},
				signal: controller.signal,
			})
			.then((response) => Bookmarks.searchLoaded(generation, response.body))
			.catch((error: unknown) => {
				if (isAbort(error)) return;
				Bookmarks.searchFailed(generation);
				logger.warn('Bookmark search failed:', error);
			});
	}, SEARCH_DEBOUNCE_MS);
}

function resync(): void {
	cancelSearch();
	Bookmarks.invalidate();
	if (Bookmarks.searchActive) runSearch();
}

export function setQuery(query: string): void {
	Bookmarks.setQuery(query);
	runSearch();
}

export function setOnlyWithFiles(value: boolean): void {
	Bookmarks.setOnlyWithFiles(value);
	if (Bookmarks.searchActive) runSearch();
}

export function closeView(): void {
	cancelSearch();
	Bookmarks.setQuery('');
	Bookmarks.clearSearch();
}

export async function remove(item: BookmarkItem): Promise<void> {
	const optimisticAsOf = SavedMessageState.setOptimistic(item.source.message_id, item.source.channel_id, false);
	Bookmarks.remove([item.id]);
	try {
		await http.delete(Endpoints.USER_FAVORITE_ITEM(ME, item.id));
	} catch (error) {
		SavedMessageState.rollback(item.source.message_id, true, optimisticAsOf);
		Bookmarks.upsert(item);
		throw error;
	}
}

export async function rename(item: BookmarkItem, name: string): Promise<void> {
	const label = name.trim();
	Bookmarks.replace({...item, name: label.length > 0 ? label : null});
	try {
		const response = await http.patch<BookmarkItem>(Endpoints.USER_FAVORITE_ITEM(ME, item.id), {
			body: {name: label.length > 0 ? label : null},
		});
		Bookmarks.replace(response.body);
	} catch (error) {
		Bookmarks.replace(item);
		throw error;
	}
}

export function markMessagesGone(messageIds: ReadonlyArray<string>): void {
	const gone = new Set(messageIds);
	Bookmarks.markUnavailable((item) => gone.has(item.source.message_id));
}

function resyncIfShown(matches: (item: BookmarkItem) => boolean): void {
	if (Bookmarks.has(matches)) resync();
}

export function handleChannelRemoved(channelId: string): void {
	resyncIfShown((item) => item.source.channel_id === channelId);
}

export function handleChannelAdded(channelId: string): void {
	resyncIfShown((item) => item.source.channel_id === channelId && !item.available);
}

export function handleGuildRemoved(guildId: string): void {
	resyncIfShown((item) => item.source.guild_id === guildId);
}

export function handleGuildAdded(guildId: string): void {
	resyncIfShown((item) => item.source.guild_id === guildId && !item.available);
}

function isMessageCreate(
	event: FavoriteItemCreateEvent | SavedMessageItemCreateEvent,
): event is SavedMessageItemCreateEvent {
	return event.item.kind === 'message';
}

function isMessageUpdate(
	event: FavoriteItemUpdateEvent | SavedMessageItemUpdateEvent,
): event is SavedMessageItemUpdateEvent {
	return event.item.kind === 'message';
}

function isMessageDelete(
	event: FavoriteItemDeleteEvent | SavedMessageItemDeleteEvent,
): event is SavedMessageItemDeleteEvent {
	return 'kind' in event && event.kind === 'message';
}

export function handleItemCreate(event: FavoriteItemCreateEvent | SavedMessageItemCreateEvent): void {
	if (!isMessageCreate(event)) {
		FavoriteItemCommands.handleItemCreate(event);
		return;
	}
	SavedMessageState.handleEvent(event.item.source.message_id, event.item.source.channel_id, true);
	Bookmarks.upsert(event.item);
}

export function handleItemUpdate(event: FavoriteItemUpdateEvent | SavedMessageItemUpdateEvent): void {
	if (!isMessageUpdate(event)) {
		FavoriteItemCommands.handleItemUpdate(event);
		return;
	}
	Bookmarks.replace(event.item);
}

export function handleItemDelete(event: FavoriteItemDeleteEvent | SavedMessageItemDeleteEvent): void {
	if (!isMessageDelete(event)) {
		FavoriteItemCommands.handleItemDelete(event);
		return;
	}
	if (event.resync) {
		SavedMessageState.handleGatewayReady();
		resync();
		return;
	}
	for (const messageId of event.message_ids) SavedMessageState.handleEvent(messageId, null, false);
	Bookmarks.remove(event.item_ids);
}

export function handleGatewayReady(): void {
	resync();
}

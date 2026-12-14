// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import type {
	SavedMessageItemListResponse,
	SavedMessageItemResponse,
	SavedMessageSearchResponse,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {MessageEmbedResponse} from '@fluxer/schema/src/domains/message/EmbedSchemas';
import {makeAutoObservable, observableRef} from 'mobx';

export type BookmarkItem = SavedMessageItemResponse;

type ListStatus = 'idle' | 'loading' | 'loaded' | 'failed';

function compareIds(a: string, b: string): number {
	if (a.length !== b.length) return a.length - b.length;
	if (a === b) return 0;
	return a < b ? -1 : 1;
}

function newestFirst(a: BookmarkItem, b: BookmarkItem): number {
	return compareIds(b.id, a.id);
}

function embedWithoutMedia(embed: MessageEmbedResponse): MessageEmbedResponse {
	return {
		...embed,
		html: null,
		image: null,
		thumbnail: null,
		video: null,
		audio: null,
		author: embed.author ? {...embed.author, icon_url: null, proxy_icon_url: null} : embed.author,
		footer: embed.footer ? {...embed.footer, icon_url: null, proxy_icon_url: null} : embed.footer,
		children: null,
	};
}

function withoutLiveParts(item: BookmarkItem): BookmarkItem {
	if (!item.available) return item;
	const {edited_since_saved: _edited, ...rest} = item;
	const message = item.message;
	return {
		...rest,
		available: false,
		message: message
			? {
					...message,
					attachments: (message.attachments ?? []).map((attachment) => ({
						...attachment,
						url: null,
						proxy_url: null,
						expires_at: null,
						expired: null,
					})),
					embeds: (message.embeds ?? []).map(embedWithoutMedia),
					message_snapshots: (message.message_snapshots ?? []).map((forward) => ({
						...forward,
						attachments: (forward.attachments ?? []).map((attachment) => ({
							...attachment,
							url: null,
							proxy_url: null,
						})),
						embeds: (forward.embeds ?? []).map(embedWithoutMedia),
					})),
				}
			: null,
		origin: {...item.origin, guild: item.origin.guild ? {...item.origin.guild, icon: null} : null},
	};
}

function mergeNewestFirst(
	current: ReadonlyArray<BookmarkItem>,
	incoming: ReadonlyArray<BookmarkItem>,
): Array<BookmarkItem> {
	const byMessage = new Map<string, BookmarkItem>();
	for (const item of [...current, ...incoming]) {
		const existing = byMessage.get(item.source.message_id);
		if (!existing || compareIds(item.id, existing.id) >= 0) byMessage.set(item.source.message_id, item);
	}
	return [...byMessage.values()].sort(newestFirst);
}

class Bookmarks {
	items: Array<BookmarkItem> = [];
	status: ListStatus = 'idle';
	cursor: string | null = null;
	loadingMore = false;
	query = '';
	onlyWithFiles = false;
	results: Array<BookmarkItem> | null = null;
	searching = false;
	partial = false;
	private listGeneration = 0;
	private searchGeneration = 0;
	private removedWhileLoading = new Set<string>();
	private addedWhileLoading: Array<BookmarkItem> = [];

	constructor() {
		makeAutoObservable(this, {items: observableRef, results: observableRef}, {autoBind: true});
	}

	get searchActive(): boolean {
		return this.query.trim().length >= 2;
	}

	get visible(): ReadonlyArray<BookmarkItem> {
		if (this.searchActive) return this.results ?? [];
		if (!this.onlyWithFiles) return this.items;
		return this.items.filter((item) => (item.message?.attachments?.length ?? 0) > 0);
	}

	get hasMore(): boolean {
		return !this.searchActive && this.cursor !== null;
	}

	beginLoad(): number {
		this.status = 'loading';
		this.loadingMore = false;
		this.removedWhileLoading.clear();
		this.addedWhileLoading = [];
		return ++this.listGeneration;
	}

	beginLoadMore(): number | null {
		if (this.status !== 'loaded' || this.loadingMore || this.cursor === null) return null;
		this.loadingMore = true;
		return this.listGeneration;
	}

	pageLoaded(generation: number, page: SavedMessageItemListResponse, append: boolean): void {
		if (generation !== this.listGeneration) return;
		const fresh = page.items.filter((item) => !this.removedWhileLoading.has(item.id));
		this.items = append ? mergeNewestFirst(this.items, fresh) : mergeNewestFirst(this.addedWhileLoading, fresh);
		this.removedWhileLoading.clear();
		this.addedWhileLoading = [];
		this.cursor = page.next_cursor;
		this.status = 'loaded';
		this.loadingMore = false;
	}

	pageFailed(generation: number, append: boolean): void {
		if (generation !== this.listGeneration) return;
		this.loadingMore = false;
		if (!append) this.status = 'failed';
	}

	setQuery(query: string): void {
		this.query = query;
	}

	setOnlyWithFiles(value: boolean): void {
		this.onlyWithFiles = value;
	}

	beginSearch(): number {
		this.searching = true;
		return ++this.searchGeneration;
	}

	clearSearch(): void {
		this.searchGeneration++;
		this.results = null;
		this.searching = false;
		this.partial = false;
	}

	searchLoaded(generation: number, response: SavedMessageSearchResponse): void {
		if (generation !== this.searchGeneration) return;
		this.results = mergeNewestFirst([], response.items);
		this.partial = response.partial;
		this.searching = false;
	}

	searchFailed(generation: number): void {
		if (generation !== this.searchGeneration) return;
		this.searching = false;
	}

	upsert(item: BookmarkItem): void {
		this.removedWhileLoading.delete(item.id);
		if (this.status === 'loading') this.addedWhileLoading = mergeNewestFirst(this.addedWhileLoading, [item]);
		if (this.status === 'loaded') this.items = mergeNewestFirst(this.items, [item]);
	}

	replace(item: BookmarkItem): void {
		const swap = (list: Array<BookmarkItem>) => list.map((entry) => (entry.id === item.id ? item : entry));
		this.items = swap(this.items);
		if (this.results) this.results = swap(this.results);
	}

	remove(itemIds: ReadonlyArray<string>): void {
		const gone = new Set(itemIds);
		if (this.status === 'loading' || this.loadingMore) {
			for (const id of itemIds) this.removedWhileLoading.add(id);
			this.addedWhileLoading = this.addedWhileLoading.filter((item) => !gone.has(item.id));
		}
		this.items = this.items.filter((item) => !gone.has(item.id));
		if (this.results) this.results = this.results.filter((item) => !gone.has(item.id));
	}

	has(matches: (item: BookmarkItem) => boolean): boolean {
		return this.items.some(matches) || (this.results?.some(matches) ?? false);
	}

	find(itemId: string): BookmarkItem | undefined {
		return this.items.find((item) => item.id === itemId) ?? this.results?.find((item) => item.id === itemId);
	}

	markUnavailable(matches: (item: BookmarkItem) => boolean): void {
		const update = (list: Array<BookmarkItem>) =>
			list.some((item) => item.available && matches(item))
				? list.map((item) => (item.available && matches(item) ? withoutLiveParts(item) : item))
				: list;
		this.items = update(this.items);
		if (this.results) this.results = update(this.results);
	}

	invalidate(): void {
		this.listGeneration++;
		this.searchGeneration++;
		this.items = [];
		this.removedWhileLoading.clear();
		this.addedWhileLoading = [];
		this.status = 'idle';
		this.cursor = null;
		this.loadingMore = false;
		this.results = null;
		this.searching = false;
		this.partial = false;
	}

	reset(): void {
		this.invalidate();
		this.query = '';
		this.onlyWithFiles = false;
	}
}

const bookmarks = new Bookmarks();
ResettableStates.register(bookmarks, bookmarks.reset);
export default bookmarks;

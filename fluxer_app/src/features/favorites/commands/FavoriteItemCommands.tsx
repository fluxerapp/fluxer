// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {Endpoints} from '@app/features/app/constants/Endpoints';
import {ResettableStates} from '@app/features/app/state/ResettableStates';
import MemesPicker from '@app/features/emoji/state/MemesPicker';
import {ToastWithAction} from '@app/features/favorites/components/FavoritesToast';
import type {FavoriteItem, FavoriteItemWire} from '@app/features/favorites/models/FavoriteItem';
import FavoriteItems, {type FavoriteKindFilter} from '@app/features/favorites/state/FavoriteItems';
import {readFavoritesCache, writeFavoritesCache} from '@app/features/favorites/state/FavoritesCache';
import FavoritesIntro from '@app/features/favorites/state/FavoritesIntro';
import FavoritesRollout from '@app/features/favorites/state/FavoritesRollout';
import {favoriteFileSize} from '@app/features/favorites/utils/FavoriteFileSize';
import {linkTarget} from '@app/features/favorites/utils/FavoriteLinks';
import {sameTags} from '@app/features/favorites/utils/FavoriteTags';
import {
	buildFavoriteRequest,
	buildOptimisticWire,
	type FavoriteTarget,
	favoriteTargetFromItem,
} from '@app/features/favorites/utils/FavoriteTargets';
import {mapLimited} from '@app/features/favorites/utils/MapLimited';
import {openFavoritesPicker} from '@app/features/favorites/utils/OpenFavoritesPicker';
import SessionManager from '@app/features/platform/state/AuthSession';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ME} from '@fluxer/constants/src/AppConstants';
import {Headers as HttpHeaders} from '@fluxer/constants/src/Headers';
import type {
	FavoriteItemCreateEvent,
	FavoriteItemDeleteEvent,
	FavoriteItemListResponse,
	FavoriteItemsUpdateEvent,
	FavoriteItemUpdateEvent,
	FavoritesSearchResponse,
	FavoritesStateResponse,
	FavoritesStateUpdateEvent,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import * as SnowflakeUtils from '@fluxer/snowflake/src/SnowflakeUtils';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const COULD_NOT_ADD_DESCRIPTOR = msg({
	message: "Couldn't add that to Favorites. Try again.",
	comment: 'Toast shown when adding an image, GIF, video, sticker or link to Favorites failed.',
});
const COULD_NOT_REMOVE_DESCRIPTOR = msg({
	message: "Couldn't remove that from Favorites. Try again.",
	comment: 'Toast shown when removing an item from Favorites failed.',
});
const COULD_NOT_REMOVE_MANY_DESCRIPTOR = msg({
	message:
		"{count, plural, one {Couldn't remove # favorite. Try again.} other {Couldn't remove # favorites. Try again.}}",
	comment: 'Toast shown when removing several selected favorites failed for some of them.',
});
const COULD_NOT_SAVE_DESCRIPTOR = msg({
	message: "Couldn't save your changes. Try again.",
	comment: 'Toast shown when renaming or tagging a favorite failed.',
});
const ADDED_DESCRIPTOR = msg({
	message: 'Added to Favorites',
	comment: 'Toast shown after adding something to Favorites. Followed by an Open action.',
});
const OPEN_DESCRIPTOR = msg({
	message: 'Open',
	comment: 'Action in the Added to Favorites toast that opens the Favorites tab of the picker.',
});
const REMOVED_DESCRIPTOR = msg({
	message: 'Removed from Favorites',
	comment: 'Toast shown after an item was removed from Favorites. Followed by an Undo action.',
});
const REMOVED_MANY_DESCRIPTOR = msg({
	message: '{count, plural, one {Removed # favorite} other {Removed # favorites}}',
	comment: 'Toast shown after several items were removed from Favorites at once. Followed by an Undo action.',
});
const UNDO_DESCRIPTOR = msg({
	message: 'Undo',
	comment: 'Action in the toast after removing favorites that puts them back.',
});
const RESTORED_DESCRIPTOR = msg({
	message: 'Restored {name}',
	comment:
		'Toast shown after a missing file of a favorite was uploaded again from this computer. name is the favorite.',
});
const RESTORE_MISMATCH_DESCRIPTOR = msg({
	message: "Couldn't restore {name}. The copy on this computer is a different file.",
	comment: 'Toast shown when the local copy of a favorite does not match the file it had. name is the favorite.',
});
const RESTORE_TOO_LARGE_DESCRIPTOR = msg({
	message: '{name} is too large to restore. The limit is {limit}.',
	comment: 'Toast shown when the local copy of a favorite is over the upload limit. limit is a size such as 25 MB.',
});
const RESTORE_FAILED_DESCRIPTOR = msg({
	message: "Couldn't restore {name}. Try again.",
	comment: 'Toast shown when restoring the missing file of a favorite failed. name is the favorite.',
});

const logger = new Logger('Favorites');
const EXPORT_PAGE_SIZE = 500;
const BULK_DELETE_CHUNK = 100;
const UNDO_TIMEOUT_MS = 6_000;
const CACHE_WRITE_DELAY_MS = 1_000;
const PUT_BACK_CONCURRENCY = 4;
const LINK_RETRIES = 4;

let syncGeneration = 0;
let lastNonce = 0n;
const cancelledNonces = new Set<string>();
let cacheWriteTimer: ReturnType<typeof setTimeout> | null = null;

function scheduleCacheWrite(): void {
	if (cacheWriteTimer !== null) clearTimeout(cacheWriteTimer);
	cacheWriteTimer = setTimeout(() => {
		cacheWriteTimer = null;
		const userId = SessionManager.userId;
		const version = FavoriteItems.heldVersion;
		if (userId === null || version === null || FavoriteItems.status !== 'loaded') return;
		void writeFavoritesCache({userId, version, items: FavoriteItems.confirmedWires()});
	}, CACHE_WRITE_DELAY_MS);
}

ResettableStates.register(scheduleCacheWrite, () => {
	syncGeneration++;
	cancelledNonces.clear();
	if (cacheWriteTimer !== null) clearTimeout(cacheWriteTimer);
	cacheWriteTimer = null;
});

async function collectPages(
	fetchPageAt: (cursor: string | null) => Promise<FavoriteItemListResponse>,
): Promise<Array<FavoriteItemWire>> {
	const items: Array<FavoriteItemWire> = [];
	let cursor: string | null = null;
	do {
		const page: FavoriteItemListResponse = await fetchPageAt(cursor);
		items.push(...page.items);
		cursor = page.next_cursor;
	} while (cursor !== null);
	return items;
}

function fetchBootItems(): Promise<Array<FavoriteItemWire>> {
	return collectPages(async (cursor) => {
		const response = await http.get<FavoriteItemListResponse>(Endpoints.USER_FAVORITES_BOOT(ME), {
			query: cursor ? {cursor} : undefined,
		});
		return response.body;
	});
}

async function syncCollection(state: FavoritesStateResponse, force = false): Promise<void> {
	const generation = ++syncGeneration;
	FavoriteItems.setState(state);
	if (!state.ready) {
		if (FavoriteItems.status === 'idle') FavoriteItems.setStatus('loading');
		FavoriteItems.setLoadFailed(false);
		return;
	}
	if (!force && FavoriteItems.status === 'loaded' && FavoriteItems.heldVersion === state.version) return;
	const userId = SessionManager.userId;
	if (!force && userId !== null && FavoriteItems.status !== 'loaded') {
		const cached = await readFavoritesCache(userId);
		if (generation !== syncGeneration) return;
		if (cached !== null && cached.version === state.version) {
			FavoriteItems.replaceItems(cached.items, cached.version);
			FavoriteItems.setLoadFailed(false);
			return;
		}
	}
	if (FavoriteItems.status === 'idle') FavoriteItems.setStatus('loading');
	FavoriteItems.beginLoad();
	try {
		const items = await fetchBootItems();
		if (generation !== syncGeneration) return;
		FavoriteItems.replaceItems(items, state.version);
		FavoriteItems.setLoadFailed(false);
		scheduleCacheWrite();
	} catch (error) {
		logger.error('Failed to load favorites:', error);
		if (generation !== syncGeneration) return;
		FavoriteItems.abandonLoad();
		if (FavoriteItems.status === 'loading') FavoriteItems.setStatus('idle');
		FavoriteItems.setLoadFailed(true);
	}
}

export async function ensureLoaded(): Promise<void> {
	if (!FavoritesRollout.enabled || FavoriteItems.state !== null) return;
	const generation = syncGeneration;
	try {
		const response = await http.get<FavoritesStateResponse>(Endpoints.USER_FAVORITES_STATE(ME));
		if (generation !== syncGeneration) return;
		await syncCollection(response.body);
	} catch (error) {
		logger.error('Failed to load the favorites state:', error);
		if (generation === syncGeneration) FavoriteItems.setLoadFailed(true);
	}
}

export async function retryLoad(): Promise<void> {
	const state = FavoriteItems.state;
	if (state === null) await ensureLoaded();
	else await syncCollection(state, true);
}

export async function hydrateFromCache(): Promise<void> {
	const userId = SessionManager.userId;
	if (!FavoritesRollout.enabled || userId === null || collectionLoaded()) return;
	const generation = syncGeneration;
	const cached = await readFavoritesCache(userId);
	if (cached === null || generation !== syncGeneration || collectionLoaded()) return;
	FavoriteItems.replaceItems(cached.items, cached.version);
}

export function handleReadyState(state: FavoritesStateResponse | null | undefined): void {
	if (state == null) {
		if (FavoritesRollout.enabled) void ensureLoaded();
		return;
	}
	void syncCollection(state);
}

export function handleItemCreate(event: FavoriteItemCreateEvent): void {
	if (event.nonce && cancelledNonces.has(event.nonce)) return;
	if (event.nonce && FavoriteItems.hasNonce(event.nonce)) {
		FavoriteItems.settleNonce(event.nonce, event.item, event.version);
	} else {
		FavoriteItems.upsertItems([event.item], event.version);
	}
	scheduleCacheWrite();
}

export function handleItemUpdate(event: FavoriteItemUpdateEvent): void {
	FavoriteItems.upsertItems([event.item], event.version);
	scheduleCacheWrite();
}

export function handleItemsUpdate(event: FavoriteItemsUpdateEvent): void {
	FavoriteItems.upsertItems(event.items, event.version);
	scheduleCacheWrite();
}

export function handleItemDelete(event: FavoriteItemDeleteEvent): void {
	FavoriteItems.removeItems(event.item_ids, event.version);
	FavoritesIntro.noteRemoved(event.item_ids);
	scheduleCacheWrite();
}

export function handleStateUpdate(event: FavoritesStateUpdateEvent): void {
	const {resync, ...state} = event;
	if (resync || !collectionLoaded()) {
		void syncCollection(state, resync);
		return;
	}
	FavoriteItems.setState(state);
}

function collectionLoaded(): boolean {
	return FavoriteItems.status === 'loaded';
}

function newNonce(): string {
	const candidate = BigInt(SnowflakeUtils.fromTimestamp(Date.now()));
	lastNonce = candidate > lastNonce ? candidate : lastNonce + 1n;
	return lastNonce.toString();
}

function showActionToast({
	label,
	action,
	flx,
	timeout,
	onAction,
}: {
	label: string;
	action: string;
	flx: string;
	timeout?: number;
	onAction: () => void;
}): void {
	const toastId = ToastCommands.createToast({
		type: 'success',
		timeout,
		children: <ToastWithAction label={label} action={action} data-flx={flx} />,
		onClick: () => {
			ToastCommands.destroyToast(toastId);
			onAction();
		},
	});
}

function showUndoToast(label: string, i18n: I18n, undo: () => void): void {
	showActionToast({
		label,
		action: i18n._(UNDO_DESCRIPTOR),
		flx: 'favorites.favorite-item-commands.removed.toast',
		timeout: UNDO_TIMEOUT_MS,
		onAction: undo,
	});
}

export async function favorite(
	i18n: I18n,
	target: FavoriteTarget,
	options: {favoritedAt?: string; quiet?: boolean; nonce?: string} = {},
): Promise<FavoriteItem | null> {
	const nonce = options.nonce ?? newNonce();
	const first =
		!options.quiet && !FavoritesIntro.seen && FavoriteItems.status === 'loaded' && FavoriteItems.total === 0;
	if (options.nonce === undefined) {
		const optimisticAt = options.favoritedAt ?? new Date().toISOString();
		FavoriteItems.insertOptimistic(nonce, buildOptimisticWire(target, nonce, optimisticAt));
	}
	if (!options.quiet && !first) {
		showActionToast({
			label: i18n._(ADDED_DESCRIPTOR),
			action: i18n._(OPEN_DESCRIPTOR),
			flx: 'favorites.favorite-item-commands.added.toast',
			onAction: openFavoritesPicker,
		});
	}
	try {
		const response = await http.post<FavoriteItemWire>(Endpoints.USER_FAVORITES(ME), {
			body: buildFavoriteRequest(target, nonce, options.favoritedAt),
		});
		if (cancelledNonces.has(nonce)) {
			FavoriteItems.removeItems([response.body.id], null);
			await http.delete(Endpoints.USER_FAVORITE_ITEM(ME, response.body.id));
			return null;
		}
		if (FavoriteItems.hasNonce(nonce)) FavoriteItems.settleNonce(nonce, response.body, null);
		scheduleCacheWrite();
		if (first) FavoritesIntro.noteConfirmedAdd(response.body.id);
		return FavoriteItems.get(response.body.id);
	} catch (error) {
		logger.error('Failed to favorite an item:', error);
		FavoriteItems.settleNonce(nonce, null, null);
		if (!cancelledNonces.has(nonce)) ToastCommands.error(i18n._(COULD_NOT_ADD_DESCRIPTOR));
		return null;
	}
}

function canPutBack(item: FavoriteItem): boolean {
	return item.source.type !== 'upload';
}

function insertPutBack(item: FavoriteItem): string {
	const nonce = newNonce();
	FavoriteItems.insertOptimistic(nonce, {...item.wire, id: nonce});
	return nonce;
}

async function putBack(i18n: I18n, item: FavoriteItem, nonce: string): Promise<void> {
	const restored = await favorite(i18n, favoriteTargetFromItem(item.wire), {
		favoritedAt: item.wire.favorited_at,
		quiet: true,
		nonce,
	});
	if (restored === null) return;
	const {name, alt_text, tags} = item.wire;
	if (name === restored.name && alt_text === restored.altText && sameTags(tags, restored.tags)) return;
	await edit(i18n, restored, {name, altText: alt_text, tags});
}

async function putBackMany(i18n: I18n, items: ReadonlyArray<FavoriteItem>): Promise<void> {
	const pending = items.map((item) => ({item, nonce: insertPutBack(item)}));
	await mapLimited(pending, PUT_BACK_CONCURRENCY, ({item, nonce}) => putBack(i18n, item, nonce));
}

export async function unfavorite(i18n: I18n, item: FavoriteItem): Promise<void> {
	if (item.optimistic) {
		cancelledNonces.add(item.id);
		FavoriteItems.settleNonce(item.id, null, null);
		return;
	}
	FavoriteItems.removeItems([item.id], null);
	FavoritesIntro.noteRemoved([item.id]);
	try {
		await http.delete(Endpoints.USER_FAVORITE_ITEM(ME, item.id));
		scheduleCacheWrite();
	} catch (error) {
		logger.error(`Failed to unfavorite ${item.id}:`, error);
		FavoriteItems.upsertItems([item.wire], null);
		ToastCommands.error(i18n._(COULD_NOT_REMOVE_DESCRIPTOR));
		return;
	}
	if (!canPutBack(item)) {
		ToastCommands.success(i18n._(REMOVED_DESCRIPTOR));
		return;
	}
	showUndoToast(i18n._(REMOVED_DESCRIPTOR), i18n, () => void putBackMany(i18n, [item]));
}

export async function unfavoriteMany(i18n: I18n, items: ReadonlyArray<FavoriteItem>): Promise<Array<string>> {
	const confirmed = items.filter((item) => !item.optimistic);
	for (const item of items) if (item.optimistic) await unfavorite(i18n, item);
	if (confirmed.length === 0) return [];
	const ids = confirmed.map((item) => item.id);
	FavoriteItems.removeItems(ids, null);
	FavoritesIntro.noteRemoved(ids);
	const failed: Array<FavoriteItem> = [];
	for (let index = 0; index < confirmed.length; index += BULK_DELETE_CHUNK) {
		const chunk = confirmed.slice(index, index + BULK_DELETE_CHUNK);
		try {
			await http.post(Endpoints.USER_FAVORITES_BULK_DELETE(ME), {body: {item_ids: chunk.map((item) => item.id)}});
		} catch (error) {
			logger.error('Failed to unfavorite several items:', error);
			failed.push(...chunk);
		}
	}
	scheduleCacheWrite();
	if (failed.length > 0) {
		FavoriteItems.upsertItems(
			failed.map((item) => item.wire),
			null,
		);
		ToastCommands.error(i18n._(COULD_NOT_REMOVE_MANY_DESCRIPTOR, {count: failed.length}));
	}
	const removed = confirmed.filter((item) => !failed.includes(item));
	const restorable = removed.filter(canPutBack);
	if (removed.length > 0 && restorable.length === 0) {
		ToastCommands.success(i18n._(REMOVED_MANY_DESCRIPTOR, {count: removed.length}));
	} else if (removed.length > 0) {
		showUndoToast(i18n._(REMOVED_MANY_DESCRIPTOR, {count: removed.length}), i18n, () => {
			void putBackMany(i18n, restorable);
		});
	}
	return failed.map((item) => item.id);
}

export interface FavoriteEdit {
	name?: string;
	altText?: string | null;
	tags?: Array<string>;
}

export async function edit(i18n: I18n, item: FavoriteItem, changes: FavoriteEdit): Promise<boolean> {
	const optimistic: FavoriteItemWire = {
		...item.wire,
		name: changes.name ?? item.wire.name,
		alt_text: changes.altText === undefined ? item.wire.alt_text : changes.altText,
		tags: changes.tags ?? item.wire.tags,
	};
	FavoriteItems.upsertItems([optimistic], null);
	try {
		const response = await http.patch<FavoriteItemWire>(Endpoints.USER_FAVORITE_ITEM(ME, item.id), {
			body: {name: changes.name, alt_text: changes.altText, tags: changes.tags},
		});
		FavoriteItems.upsertItems([response.body], null);
		scheduleCacheWrite();
		return true;
	} catch (error) {
		logger.error(`Failed to edit ${item.id}:`, error);
		FavoriteItems.upsertItems([item.wire], null);
		ToastCommands.error(i18n._(COULD_NOT_SAVE_DESCRIPTOR));
		return false;
	}
}

export type RestoreOutcome = 'restored' | 'unchanged' | 'mismatch' | 'too_large' | 'failed';

function notifyRestore(i18n: I18n, outcome: RestoreOutcome, name: string, maxBytes: number): void {
	switch (outcome) {
		case 'restored':
			ToastCommands.success(i18n._(RESTORED_DESCRIPTOR, {name}));
			return;
		case 'mismatch':
			ToastCommands.error(i18n._(RESTORE_MISMATCH_DESCRIPTOR, {name}));
			return;
		case 'too_large':
			ToastCommands.error(i18n._(RESTORE_TOO_LARGE_DESCRIPTOR, {name, limit: favoriteFileSize(maxBytes)}));
			return;
		case 'failed':
			ToastCommands.error(i18n._(RESTORE_FAILED_DESCRIPTOR, {name}));
			return;
		case 'unchanged':
			return;
	}
}

async function uploadRestore(
	item: FavoriteItem,
	file: {data: Uint8Array; name: string; contentType: string},
	maxBytes: number,
): Promise<RestoreOutcome> {
	if (file.data.byteLength > maxBytes) return 'too_large';
	const contentType = file.contentType || 'application/octet-stream';
	try {
		const response = await http.put<FavoriteItemWire>(Endpoints.USER_FAVORITE_ITEM_FILE(ME, item.id), {
			mode: 'auto-retry',
			retries: 4,
			raw: new Blob([file.data as Uint8Array<ArrayBuffer>], {type: contentType}),
			headers: {
				'Content-Type': contentType,
				[HttpHeaders.X_FILENAME]: encodeURIComponent(file.name),
			},
		});
		FavoriteItems.upsertItems([response.body], null);
		scheduleCacheWrite();
		return response.body.stored ? 'restored' : 'unchanged';
	} catch (error) {
		logger.error(`Failed to restore the file of ${item.id}:`, error);
		const code = errorCodeOf(error);
		if (code === APIErrorCodes.FAVORITE_FILE_MISMATCH) return 'mismatch';
		if (code === APIErrorCodes.FILE_SIZE_TOO_LARGE) return 'too_large';
		return 'failed';
	}
}

export async function restoreFile(
	i18n: I18n,
	item: FavoriteItem,
	file: {data: Uint8Array; name: string; contentType: string},
	options: {maxBytes: number; quiet?: boolean},
): Promise<RestoreOutcome> {
	const outcome = await uploadRestore(item, file, options.maxBytes);
	if (!options.quiet) notifyRestore(i18n, outcome, item.name, options.maxBytes);
	return outcome;
}

export type UploadOutcome = 'added' | 'existing' | 'too_large' | 'unsupported' | 'blocked' | 'cancelled' | 'failed';

export async function uploadFile(
	file: File,
	options: {maxBytes: number; signal: AbortSignal; onProgress: (loaded: number) => void},
): Promise<UploadOutcome> {
	if (file.size > options.maxBytes) return 'too_large';
	const contentType = file.type || 'application/octet-stream';
	try {
		const response = await http.post<FavoriteItemWire>(Endpoints.USER_FAVORITES_UPLOAD(ME), {
			raw: file,
			headers: {
				'Content-Type': contentType,
				[HttpHeaders.X_FILENAME]: encodeURIComponent(file.name),
			},
			signal: options.signal,
			onProgress: (event) => options.onProgress(event.loaded),
		});
		FavoriteItems.upsertItems([response.body], null);
		scheduleCacheWrite();
		return response.status === 201 ? 'added' : 'existing';
	} catch (error) {
		if (options.signal.aborted) return 'cancelled';
		logger.error(`Failed to upload ${file.name} to favorites:`, error);
		switch (errorCodeOf(error)) {
			case APIErrorCodes.FILE_SIZE_TOO_LARGE:
				return 'too_large';
			case APIErrorCodes.MEDIA_METADATA_ERROR:
				return 'unsupported';
			case APIErrorCodes.CONTENT_BLOCKED:
				return 'blocked';
			default:
				return 'failed';
		}
	}
}

export type LinkOutcome = 'added' | 'existing' | 'invalid' | 'unsupported' | 'blocked' | 'cancelled' | 'failed';

export async function addLink(url: string, signal: AbortSignal): Promise<LinkOutcome> {
	try {
		const response = await http.post<FavoriteItemWire>(Endpoints.USER_FAVORITES(ME), {
			body: buildFavoriteRequest(linkTarget(url), newNonce()),
			mode: 'auto-retry',
			retries: LINK_RETRIES,
			suppressContentBlockedModal: true,
			signal,
		});
		FavoriteItems.upsertItems([response.body], null);
		scheduleCacheWrite();
		return response.status === 201 ? 'added' : 'existing';
	} catch (error) {
		if (signal.aborted) return 'cancelled';
		logger.error(`Failed to favorite the link ${url}:`, error);
		switch (errorCodeOf(error)) {
			case APIErrorCodes.INVALID_FORM_BODY:
				return 'invalid';
			case APIErrorCodes.MEDIA_METADATA_ERROR:
				return 'unsupported';
			case APIErrorCodes.CONTENT_BLOCKED:
				return 'blocked';
			default:
				return 'failed';
		}
	}
}

function errorCodeOf(error: unknown): string | null {
	const body = (error as {body?: {code?: unknown}} | null)?.body;
	return typeof body?.code === 'string' ? body.code : null;
}

interface FavoritesPageQuery {
	kind: FavoriteKindFilter;
	cursor?: string | null;
	limit?: number;
	signal?: AbortSignal;
}

export async function fetchPage({
	kind,
	cursor = null,
	limit = 200,
	signal,
}: FavoritesPageQuery): Promise<FavoriteItemListResponse> {
	const response = await http.get<FavoriteItemListResponse>(Endpoints.USER_FAVORITES(ME), {
		query: {
			limit,
			...(kind === 'all' ? {} : {kind}),
			...(cursor ? {cursor} : {}),
		},
		signal,
	});
	return response.body;
}

export async function search(
	query: string,
	kind: FavoriteKindFilter,
	signal: AbortSignal,
	limit = 25,
): Promise<FavoritesSearchResponse> {
	const response = await http.get<FavoritesSearchResponse>(Endpoints.USER_FAVORITES_SEARCH(ME), {
		query: {q: query, limit, ...(kind === 'all' ? {} : {kind})},
		signal,
	});
	return response.body;
}

export async function fetchAllWires(): Promise<Array<FavoriteItemWire>> {
	if (FavoriteItems.isComplete) return FavoriteItems.confirmedWires();
	return collectPages((cursor) => fetchPage({kind: 'all', cursor, limit: EXPORT_PAGE_SIZE}));
}

export function recordUse(item: FavoriteItem): void {
	MemesPicker.recordMemeUse(item.id);
}

export function send(item: FavoriteItem, options: {shiftKey: boolean; autoSend?: boolean; onClose?: () => void}): void {
	if (item.isUnavailable) return;
	const {shiftKey, onClose} = options;
	const autoSend = options.autoSend ?? Accessibility.autoSendKlipyGifs !== shiftKey;
	ComponentBus.dispatch('FAVORITE_ITEM_SELECT', {item, autoSend});
	if (!shiftKey) onClose?.();
}

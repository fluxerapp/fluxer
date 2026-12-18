// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import {AppStorageKey} from '@app/features/platform/state/AppStorageKeys';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {makeAutoObservable} from 'mobx';

function readFlag(key: AppStorageKey, fallback: boolean): boolean {
	const value = AppStorage.getItem(key);
	if (value === 'true') return true;
	if (value === 'false') return false;
	return fallback;
}

const PROVIDER_GIF_PROVIDERS = new Set(['klipy', 'tenor']);
const PROVIDER_GIF_DOMAINS = ['klipy.com', 'tenor.com'];

function isProviderGifUrl(url: string | null): boolean {
	if (!url || !URL.canParse(url)) return false;
	const {hostname} = new URL(url);
	return PROVIDER_GIF_DOMAINS.some((domain) => hostname === domain || hostname.endsWith(`.${domain}`));
}

export function isProviderGif(item: FavoriteItem): boolean {
	if (item.kind !== 'gif') return false;
	if (PROVIDER_GIF_PROVIDERS.has(item.source.provider?.toLowerCase() ?? '')) return true;
	const urls = [item.source.url, item.url, ...Object.values(item.media ?? {}).map((format) => format.src)];
	return urls.some(isProviderGifUrl);
}

class FavoritesPickerSettings {
	gifsProviderOnly = readFlag(AppStorageKey.FAVORITES_GIFS_PROVIDER_ONLY, false);
	showProviderGifs = readFlag(AppStorageKey.FAVORITES_PICKER_SHOW_PROVIDER_GIFS, true);

	constructor() {
		makeAutoObservable(this, {gifPickerItems: false, collectionItems: false}, {autoBind: true});
		AppStorage.subscribe(this.load, {key: AppStorageKey.FAVORITES_GIFS_PROVIDER_ONLY, source: 'external'});
		AppStorage.subscribe(this.load, {key: AppStorageKey.FAVORITES_PICKER_SHOW_PROVIDER_GIFS, source: 'external'});
	}

	private load(): void {
		this.gifsProviderOnly = readFlag(AppStorageKey.FAVORITES_GIFS_PROVIDER_ONLY, false);
		this.showProviderGifs = readFlag(AppStorageKey.FAVORITES_PICKER_SHOW_PROVIDER_GIFS, true);
	}

	setGifsProviderOnly(value: boolean): void {
		this.gifsProviderOnly = value;
		AppStorage.setItem(AppStorageKey.FAVORITES_GIFS_PROVIDER_ONLY, `${value}`);
	}

	setShowProviderGifs(value: boolean): void {
		this.showProviderGifs = value;
		AppStorage.setItem(AppStorageKey.FAVORITES_PICKER_SHOW_PROVIDER_GIFS, `${value}`);
	}

	gifPickerItems(items: ReadonlyArray<FavoriteItem>): ReadonlyArray<FavoriteItem> {
		return this.gifsProviderOnly ? items.filter(isProviderGif) : items;
	}

	collectionItems(items: ReadonlyArray<FavoriteItem>): ReadonlyArray<FavoriteItem> {
		return this.showProviderGifs ? items : items.filter((item) => !isProviderGif(item));
	}
}

export default new FavoritesPickerSettings();

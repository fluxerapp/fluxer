// SPDX-License-Identifier: AGPL-3.0-or-later

export const FAVORITES_COPIES_CHANNELS = {
	configure: 'favorites-copies:configure',
	status: 'favorites-copies:status',
	sync: 'favorites-copies:sync',
	retry: 'favorites-copies:retry',
	online: 'favorites-copies:online',
	chooseFolder: 'favorites-copies:choose-folder',
	openFolder: 'favorites-copies:open-folder',
	reveal: 'favorites-copies:reveal',
	readFile: 'favorites-copies:read-file',
	defaultFolder: 'favorites-copies:default-folder',
} as const;

export const FAVORITES_ARCHIVE_FORMAT = 'fluxer-favorites';
export const FAVORITES_ARCHIVE_VERSION = 1;
export const FAVORITES_MANIFEST_NAME = 'manifest.json';
export const FAVORITES_REMOVED_FOLDER = 'Removed';
export const FAVORITES_REMOVED_KEEP_DAYS = 30;

export type FavoritesManifestKind = 'image' | 'gif' | 'video' | 'audio' | 'sticker' | 'link';

export interface FavoritesManifestSource {
	channel_id: string | null;
	message_id: string | null;
	attachment_id: string | null;
	embed_index: number | null;
	provider: string | null;
	slug: string | null;
	url: string | null;
}

export interface FavoritesManifestItem {
	id: string;
	kind: FavoritesManifestKind;
	name: string;
	tags: Array<string>;
	alt_text: string | null;
	file: string | null;
	sha256: string | null;
	size: number | null;
	width: number | null;
	height: number | null;
	duration: number | null;
	content_type: string | null;
	url: string;
	source: FavoritesManifestSource;
	send_as: 'attachment' | 'link';
	favorited_at: string;
}

export interface FavoritesManifest {
	format: typeof FAVORITES_ARCHIVE_FORMAT;
	version: number;
	exported_at: string;
	account_id?: string;
	items: Array<FavoritesManifestItem>;
}

export interface FavoritesCopiesSyncItem {
	item: FavoritesManifestItem;
	fetchUrl: string | null;
}

export interface FavoritesCopiesConfig {
	accountId: string;
	enabled: boolean;
	folder: string | null;
	paused: boolean;
}

export type FavoritesCopiesState = 'off' | 'copying' | 'idle' | 'paused' | 'offline' | 'error';
export type FavoritesCopiesError = 'disk_full' | 'missing_folder' | 'no_permission' | 'other_account';

export interface FavoritesCopiesStatus {
	state: FavoritesCopiesState;
	error: FavoritesCopiesError | null;
	folder: string | null;
	files: number;
	bytes: number;
	done: number;
	total: number;
	lastSyncedAt: string | null;
	localIds: Array<string>;
	failedIds: Array<string>;
}

export interface FavoritesCopiesFile {
	data: Uint8Array;
	name: string;
	contentType: string;
}

export interface DesktopFavoritesCopiesAPI {
	configure(config: FavoritesCopiesConfig): Promise<FavoritesCopiesStatus>;
	sync(items: Array<FavoritesCopiesSyncItem>): void;
	retry(): Promise<FavoritesCopiesStatus>;
	setOnline(online: boolean): void;
	chooseFolder(): Promise<string | null>;
	openFolder(): Promise<void>;
	reveal(id: string): Promise<void>;
	readFile(id: string): Promise<FavoritesCopiesFile | null>;
	defaultFolder(accountId: string): Promise<string>;
	onStatus(callback: (status: FavoritesCopiesStatus) => void): () => void;
}

export const OFF_STATUS: FavoritesCopiesStatus = {
	state: 'off',
	error: null,
	folder: null,
	files: 0,
	bytes: 0,
	done: 0,
	total: 0,
	lastSyncedAt: null,
	localIds: [],
	failedIds: [],
};

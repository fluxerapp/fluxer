// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AttachmentID, ChannelID, FavoriteItemID, MessageID, UserID} from '@app/api/BrandedTypes';

export interface FavoriteItemRow {
	user_id: UserID;
	bucket: number;
	item_id: FavoriteItemID;
	kind: string;
	surfaces: number;
	status: string;
	source_type: string;
	source_url: string | null;
	source_channel_id: ChannelID | null;
	source_message_id: MessageID | null;
	source_attachment_id: AttachmentID | null;
	source_embed_index: number | null;
	source_embed_media: string | null;
	provider: string | null;
	provider_slug: string | null;
	name: string;
	alt_text: string | null;
	tags: Array<string> | null;
	search_terms: Array<string> | null;
	filename: string | null;
	content_type: string | null;
	content_hash: string | null;
	size: bigint | null;
	width: number | null;
	height: number | null;
	duration: number | null;
	is_gifv: boolean | null;
	nsfw: boolean | null;
	placeholder: string | null;
	proxy_url: string | null;
	media_formats: string | null;
	dedupe_keys: Set<string> | null;
	stored_attachment_id: AttachmentID | null;
	stored_filename: string | null;
	stored_size: bigint | null;
	stored_expires_at: Date | null;
	favorited_at: Date;
	last_used_at: Date | null;
	use_count: number | null;
	updated_at: Date | null;
}

export const FAVORITE_ITEM_COLUMNS = [
	'user_id',
	'bucket',
	'item_id',
	'kind',
	'surfaces',
	'status',
	'source_type',
	'source_url',
	'source_channel_id',
	'source_message_id',
	'source_attachment_id',
	'source_embed_index',
	'source_embed_media',
	'provider',
	'provider_slug',
	'name',
	'alt_text',
	'tags',
	'search_terms',
	'filename',
	'content_type',
	'content_hash',
	'size',
	'width',
	'height',
	'duration',
	'is_gifv',
	'nsfw',
	'placeholder',
	'proxy_url',
	'media_formats',
	'dedupe_keys',
	'stored_attachment_id',
	'stored_filename',
	'stored_size',
	'stored_expires_at',
	'favorited_at',
	'last_used_at',
	'use_count',
	'updated_at',
] as const satisfies ReadonlyArray<keyof FavoriteItemRow>;

export interface FavoritesBucketRow {
	user_id: UserID;
	bucket: number;
}

export const FAVORITES_BUCKET_COLUMNS = ['user_id', 'bucket'] as const satisfies ReadonlyArray<
	keyof FavoritesBucketRow
>;

export interface FavoritesKeyRow {
	user_id: UserID;
	dedupe_key: string;
	item_id: FavoriteItemID;
}

export const FAVORITES_KEY_COLUMNS = ['user_id', 'dedupe_key', 'item_id'] as const satisfies ReadonlyArray<
	keyof FavoritesKeyRow
>;

export interface FavoritesFileRow {
	user_id: UserID;
	attachment_id: AttachmentID;
	item_id: FavoriteItemID;
	filename: string;
}

export const FAVORITES_FILE_COLUMNS = [
	'user_id',
	'attachment_id',
	'item_id',
	'filename',
] as const satisfies ReadonlyArray<keyof FavoritesFileRow>;

export interface FavoritesSourceRow {
	attachment_id: AttachmentID;
	user_id: UserID;
	item_id: FavoriteItemID;
}

export const FAVORITES_SOURCE_COLUMNS = ['attachment_id', 'user_id', 'item_id'] as const satisfies ReadonlyArray<
	keyof FavoritesSourceRow
>;

export interface FavoritesStateRow {
	user_id: UserID;
	state_epoch: bigint;
	lease_owner: string | null;
	lease_until: Date | null;
	backfill_version: number | null;
	backfilled_at: Date | null;
	item_count: bigint | null;
	mode: string | null;
	collection_version: bigint | null;
	search_dirty: boolean | null;
	gif_mirror_hash: string | null;
}

export const FAVORITES_STATE_COLUMNS = [
	'user_id',
	'state_epoch',
	'lease_owner',
	'lease_until',
	'backfill_version',
	'backfilled_at',
	'item_count',
	'mode',
	'collection_version',
	'search_dirty',
	'gif_mirror_hash',
] as const satisfies ReadonlyArray<keyof FavoritesStateRow>;

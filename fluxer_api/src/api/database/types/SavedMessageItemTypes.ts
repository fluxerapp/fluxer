// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, MessageID, SavedMessageItemID, UserID} from '@app/api/BrandedTypes';

export interface SavedMessageItemRow {
	user_id: UserID;
	bucket: number;
	item_id: SavedMessageItemID;
	guild_id: GuildID | null;
	channel_id: ChannelID;
	message_id: MessageID;
	name: string | null;
	tags: Set<string> | null;
	saved_at: Date;
	updated_at: Date | null;
	has_snapshot: boolean | null;
	search_dirty: boolean | null;
}

export const SAVED_MESSAGE_ITEM_COLUMNS = [
	'user_id',
	'bucket',
	'item_id',
	'guild_id',
	'channel_id',
	'message_id',
	'name',
	'tags',
	'saved_at',
	'updated_at',
	'has_snapshot',
	'search_dirty',
] as const satisfies ReadonlyArray<keyof SavedMessageItemRow>;

export interface SavedMessageItemBucketRow {
	user_id: UserID;
	bucket: number;
}

export const SAVED_MESSAGE_ITEM_BUCKET_COLUMNS = ['user_id', 'bucket'] as const satisfies ReadonlyArray<
	keyof SavedMessageItemBucketRow
>;

export interface SavedMessageSnapshotRow {
	user_id: UserID;
	item_id: SavedMessageItemID;
	snapshot: string;
	snapshot_at: Date;
}

export const SAVED_MESSAGE_SNAPSHOT_COLUMNS = [
	'user_id',
	'item_id',
	'snapshot',
	'snapshot_at',
] as const satisfies ReadonlyArray<keyof SavedMessageSnapshotRow>;

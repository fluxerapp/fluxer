// SPDX-License-Identifier: AGPL-3.0-or-later

import {GifMediaFormat} from '@fluxer/schema/src/domains/gif/GifSchemas';
import {MessageResponseSchema} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {
	coerceNumberFromString,
	createStringType,
	Int32Type,
	NonNegativeSafeIntegerType,
	SnowflakeStringType,
	SnowflakeType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

export const FAVORITE_NAME_MAX_LENGTH = 100;
export const FAVORITE_ALT_TEXT_MAX_LENGTH = 500;
export const FAVORITE_TAG_MAX_LENGTH = 30;

export const FAVORITE_KINDS = ['image', 'video', 'gif', 'audio', 'sticker', 'link'] as const;
export const SAVED_MESSAGE_KIND = 'message';
const FAVORITE_QUERY_KINDS: ReadonlyArray<string> = [...FAVORITE_KINDS, SAVED_MESSAGE_KIND];
export const FavoriteKind = z.enum(FAVORITE_KINDS).describe('What kind of media the item is');
export type FavoriteKind = z.infer<typeof FavoriteKind>;

export const FavoriteItemStatus = z
	.enum(['ready', 'resolving', 'unavailable'])
	.describe('Whether the item can be shown and sent');
export type FavoriteItemStatus = z.infer<typeof FavoriteItemStatus>;

export const FavoritesMode = z
	.enum(['local', 'server'])
	.describe('local: keep every item in memory and search locally. server: keep the top items and ask the API');
export type FavoritesMode = z.infer<typeof FavoritesMode>;

const FavoriteTagsType = z
	.array(createStringType(1, FAVORITE_TAG_MAX_LENGTH))
	.max(1000)
	.transform((tags) => tags.map((tag) => tag.trim()).filter((tag) => tag.length > 0))
	.describe('Tags used to find the item');

const FavoriteSourceRequest = z.discriminatedUnion('type', [
	z.object({
		type: z.literal('attachment'),
		channel_id: SnowflakeType.describe('Channel of the message'),
		message_id: SnowflakeType.describe('Message that has the attachment'),
		attachment_id: SnowflakeType.describe('Attachment to favorite'),
	}),
	z.object({
		type: z.literal('embed'),
		channel_id: SnowflakeType.describe('Channel of the message'),
		message_id: SnowflakeType.describe('Message that has the embed'),
		embed_index: z.number().int().min(0).max(100).describe('Index of the embed in the message'),
		media: z.enum(['image', 'video', 'thumbnail']).nullish().describe('Which media of the embed to favorite'),
	}),
	z.object({
		type: z.literal('provider'),
		provider: createStringType(1, 32).describe('GIF provider name'),
		slug: createStringType(1, 300).describe('Provider slug of the GIF'),
		url: z.url().nullish().describe('Media URL the client shows for this GIF'),
	}),
	z.object({
		type: z.literal('url'),
		url: z.url().describe('URL of the media to favorite'),
	}),
	z.object({
		type: z.literal('message'),
		channel_id: SnowflakeType.describe('Channel of the message'),
		message_id: SnowflakeType.describe('Message to bookmark'),
	}),
]);
export type FavoriteSourceRequest = z.infer<typeof FavoriteSourceRequest>;

const FavoritesPreviewRequest = z.object({
	width: Int32Type.nullish(),
	height: Int32Type.nullish(),
	content_type: createStringType(1, 128).nullish(),
	proxy_url: z.url().nullish(),
	placeholder: createStringType(1, 512).nullish(),
	media: z.record(z.string(), GifMediaFormat).nullish(),
});

export const FavoriteItemRequest = z.object({
	source: FavoriteSourceRequest.describe('What to favorite'),
	kind: z
		.enum(['sticker', 'link'])
		.nullish()
		.describe('Set to sticker or link for a sticker or a link to a page. Leave it out for plain media'),
	name: createStringType(1, FAVORITE_NAME_MAX_LENGTH)
		.nullish()
		.describe('Name of the item. Filled in by the server when left out'),
	alt_text: createStringType(0, FAVORITE_ALT_TEXT_MAX_LENGTH).nullish().describe('Alternative text'),
	tags: FavoriteTagsType.nullish(),
	preview: FavoritesPreviewRequest.nullish().describe('What the client already shows, used until the server resolves'),
	nonce: createStringType(1, 64).nullish().describe('Echoed in the create event so the client can match its tile'),
	favorited_at: z.iso.datetime().nullish().describe('Only when undoing an unfavorite, keeps the item in its old place'),
});
export type FavoriteItemRequest = z.infer<typeof FavoriteItemRequest>;
export type FavoriteItemRequestInput = z.input<typeof FavoriteItemRequest>;
export type FavoriteSourceRequestInput = z.input<typeof FavoriteSourceRequest>;

export const UpdateFavoriteItemRequest = z.object({
	name: createStringType(1, FAVORITE_NAME_MAX_LENGTH).nullish(),
	alt_text: createStringType(0, FAVORITE_ALT_TEXT_MAX_LENGTH).nullish(),
	tags: FavoriteTagsType.nullish(),
});
export type UpdateFavoriteItemRequest = z.infer<typeof UpdateFavoriteItemRequest>;

export const BulkUnfavoriteRequest = z.object({
	item_ids: z.array(SnowflakeType).min(1).max(100).describe('Items to unfavorite'),
});
export type BulkUnfavoriteRequest = z.infer<typeof BulkUnfavoriteRequest>;

const KindListQuery = z
	.string()
	.max(64)
	.transform((value, ctx) => {
		const kinds = [...new Set(value.split(',').map((part) => part.trim()))].filter((part) => part.length > 0);
		for (const kind of kinds) {
			if (!FAVORITE_QUERY_KINDS.includes(kind)) {
				ctx.addIssue({code: 'custom', message: `Unknown kind ${kind}`});
				return z.NEVER;
			}
		}
		if (kinds.includes(SAVED_MESSAGE_KIND) && kinds.length > 1) {
			ctx.addIssue({code: 'custom', message: 'The message kind cannot be listed with other kinds'});
			return z.NEVER;
		}
		return kinds as Array<FavoriteKind | typeof SAVED_MESSAGE_KIND>;
	});

export const ListFavoritesQuery = z.object({
	cursor: SnowflakeType.optional().describe('Return items older than this item'),
	limit: coerceNumberFromString(Int32Type.min(1).max(500)).optional().describe('Items per page, default 200'),
	kind: KindListQuery.optional().describe('Comma list of kinds'),
});
export type ListFavoritesQuery = z.infer<typeof ListFavoritesQuery>;

export const FavoritesBootQuery = z.object({
	cursor: z
		.string()
		.regex(/^\d{1,19}:\d{1,9}$/u)
		.optional()
		.describe('Opaque cursor from the previous page'),
});
export type FavoritesBootQuery = z.infer<typeof FavoritesBootQuery>;

export const SearchFavoritesQuery = z.object({
	q: createStringType(1, 100).describe('Search text'),
	kind: KindListQuery.optional(),
	limit: coerceNumberFromString(Int32Type.min(1).max(50)).optional().describe('Results per page, default 25'),
	cursor: createStringType(1, 256).optional().describe('Opaque cursor from the previous page'),
	guild_id: SnowflakeType.optional().describe('With kind message, only bookmarks from this community'),
	channel_id: SnowflakeType.optional().describe('With kind message, only bookmarks from this channel'),
	author_id: SnowflakeType.optional().describe('With kind message, only bookmarks of messages by this user'),
	has: z.enum(['attachment']).optional().describe('With kind message, only bookmarks of messages with files'),
});
export type SearchFavoritesQuery = z.infer<typeof SearchFavoritesQuery>;

export const FavoriteItemIdParam = z.object({
	item_id: SnowflakeType.describe('Favorite ID'),
});

const FavoriteSourceResponse = z.object({
	type: z.enum(['attachment', 'embed', 'provider', 'url', 'upload']),
	channel_id: SnowflakeStringType.nullable(),
	message_id: SnowflakeStringType.nullable(),
	attachment_id: SnowflakeStringType.nullable(),
	embed_index: z.number().int().nullable(),
	embed_media: z.enum(['image', 'video', 'thumbnail']).nullable(),
	provider: z.string().nullable(),
	slug: z.string().nullable(),
	url: z.string().nullable(),
});

export const FavoriteItemResponse = z.object({
	id: SnowflakeStringType.describe('Item ID'),
	kind: FavoriteKind,
	name: z.string().describe('Name of the item'),
	alt_text: z.string().nullable(),
	tags: z.array(z.string()),
	url: z.string().describe('The stored copy when there is one, else the original'),
	proxy_url: z.string().nullable(),
	width: z.number().int().nullable(),
	height: z.number().int().nullable(),
	duration: z.number().nullable(),
	content_type: z.string().nullable(),
	content_hash: z.string().nullable().describe('SHA-256 of the file in hex, when known'),
	placeholder: z.string().nullable(),
	nsfw: z.boolean(),
	is_gifv: z.boolean(),
	media: z.record(z.string(), GifMediaFormat).nullable(),
	source: FavoriteSourceResponse,
	send_as: z.literal('link').describe('Always link. Clients put the link in the message'),
	status: FavoriteItemStatus,
	stored: z.boolean().describe('Whether the file is kept by Fluxer, for saved media copies and restored files'),
	kept_until: z.iso
		.datetime()
		.nullable()
		.describe('When the kept file expires unless the favorite is sent again, null when there is no expiry'),
	copy_expired: z.boolean().describe('Whether the kept file expired and was removed'),
	size: NonNegativeSafeIntegerType.describe('Size in bytes, 0 while unknown'),
	favorited_at: z.iso.datetime(),
	last_used_at: z.iso.datetime().nullable(),
});
export type FavoriteItemResponse = z.infer<typeof FavoriteItemResponse>;

export const FavoriteItemListResponse = z.object({
	items: z.array(FavoriteItemResponse),
	next_cursor: z.string().nullable().describe('Pass as cursor for the next page, null at the end'),
});
export type FavoriteItemListResponse = z.infer<typeof FavoriteItemListResponse>;

export const FavoritesSearchResponse = FavoriteItemListResponse.extend({
	partial: z.boolean().describe('True when only the newest items were searched'),
	scanned: NonNegativeSafeIntegerType.describe('How many of the newest items were searched when partial is true'),
});
export type FavoritesSearchResponse = z.infer<typeof FavoritesSearchResponse>;

export const FavoritesStateResponse = z.object({
	version: SnowflakeStringType.describe('Changes whenever the collection changes. Compare for equality only'),
	mode: FavoritesMode,
	total: NonNegativeSafeIntegerType.describe('Number of favorites'),
	ram_limit: NonNegativeSafeIntegerType.describe('How many items the client should keep in memory'),
	ready: z.boolean().describe('False while older saved items are still being brought in'),
});
export type FavoritesStateResponse = z.infer<typeof FavoritesStateResponse>;

export const FavoritesStateUpdateEvent = FavoritesStateResponse.extend({
	resync: z.boolean().describe('Refetch the item set from the boot route'),
});
export type FavoritesStateUpdateEvent = z.infer<typeof FavoritesStateUpdateEvent>;

export const FavoriteItemCreateEvent = z.object({
	item: FavoriteItemResponse,
	version: SnowflakeStringType,
	nonce: z.string().nullish(),
});
export type FavoriteItemCreateEvent = z.infer<typeof FavoriteItemCreateEvent>;

export const FavoriteItemUpdateEvent = z.object({
	item: FavoriteItemResponse,
	version: SnowflakeStringType,
});
export type FavoriteItemUpdateEvent = z.infer<typeof FavoriteItemUpdateEvent>;

export const FavoriteItemsUpdateEvent = z.object({
	items: z.array(FavoriteItemResponse),
	version: SnowflakeStringType,
});
export type FavoriteItemsUpdateEvent = z.infer<typeof FavoriteItemsUpdateEvent>;

export const FavoriteItemDeleteEvent = z.object({
	item_ids: z.array(SnowflakeStringType),
	version: SnowflakeStringType,
});

export const SavedMessageItemDeleteEvent = z.object({
	kind: z.literal(SAVED_MESSAGE_KIND),
	item_ids: z.array(SnowflakeStringType).describe('Bookmarks that were removed'),
	message_ids: z
		.array(SnowflakeStringType)
		.describe('Messages that are no longer bookmarked. Empty when only an older copy was removed'),
	resync: z.boolean().describe('Too many bookmarks changed at once. Reload the bookmark list and saved states'),
});
export type SavedMessageItemDeleteEvent = z.infer<typeof SavedMessageItemDeleteEvent>;
export type FavoriteItemDeleteEvent = z.infer<typeof FavoriteItemDeleteEvent>;

const SavedMessageNamed = z.object({
	id: SnowflakeStringType,
	name: z.string().nullable(),
	type: z.number().int(),
});

export const SavedMessageItemResponse = z.object({
	id: SnowflakeStringType.describe('Bookmark ID'),
	kind: z.literal(SAVED_MESSAGE_KIND),
	name: z.string().nullable().describe('Label the person gave the bookmark'),
	tags: z.array(z.string()),
	saved_at: z.iso.datetime(),
	snapshot_at: z.iso.datetime().nullable().describe('When the copy of the message was taken'),
	snapshot: z
		.enum(['full', 'none'])
		.describe('none for bookmarks brought over from before copies were kept, whose message could no longer be read'),
	snapshot_source: z
		.enum(['save', 'backfill'])
		.nullable()
		.describe('backfill when the copy was taken later than the save'),
	source: z.object({
		type: z.literal(SAVED_MESSAGE_KIND),
		guild_id: SnowflakeStringType.nullable(),
		channel_id: SnowflakeStringType,
		message_id: SnowflakeStringType,
	}),
	available: z
		.boolean()
		.describe('Whether the viewer can open the message now. A closed DM still counts. Never says why when it cannot'),
	edited_since_saved: z
		.boolean()
		.optional()
		.describe('Present when available, true when the message was edited after the save'),
	content_hidden: z.boolean().optional().describe('True when the viewer cannot see 18+ content'),
	message: MessageResponseSchema.omit({
		referenced_message: true,
		reactions: true,
		poll: true,
		thread: true,
		saved: true,
		nonce: true,
	})
		.extend({
			poll_question: z
				.string()
				.nullable()
				.describe('The question of the poll on the message, without its answers or votes. Null when there is no poll'),
		})
		.nullable()
		.describe('The message as it was when saved. Null when there is no copy'),
	origin: z.object({
		kind: z.enum(['guild', 'dm', 'group_dm']),
		guild: z.object({id: SnowflakeStringType, name: z.string(), icon: z.string().nullable()}).nullable(),
		channel: SavedMessageNamed,
		thread_parent: SavedMessageNamed.nullable(),
		recipients: z
			.array(UserPartialResponse)
			.nullable()
			.describe(
				'The other people in a DM or group DM as they are now, without the viewer. Null for community channels',
			),
	}),
});
export type SavedMessageItemResponse = z.infer<typeof SavedMessageItemResponse>;

export const SavedMessageItemListResponse = z.object({
	items: z.array(SavedMessageItemResponse),
	next_cursor: z.string().nullable().describe('Pass as cursor for the next page, null at the end'),
});
export type SavedMessageItemListResponse = z.infer<typeof SavedMessageItemListResponse>;

export const SavedMessageSearchResponse = SavedMessageItemListResponse.extend({
	partial: z.boolean().describe('True when only the newest bookmarks were searched'),
	scanned: NonNegativeSafeIntegerType.describe('How many of the newest bookmarks were searched when partial is true'),
});
export type SavedMessageSearchResponse = z.infer<typeof SavedMessageSearchResponse>;

export const AnyFavoriteItemResponse = z.union([FavoriteItemResponse, SavedMessageItemResponse]);

export const AnyFavoriteItemListResponse = z.union([FavoriteItemListResponse, SavedMessageItemListResponse]);

export const AnyFavoritesSearchResponse = z.union([FavoritesSearchResponse, SavedMessageSearchResponse]);

export const SavedMessageItemCreateEvent = z.object({
	item: SavedMessageItemResponse,
	nonce: z.string().nullish(),
});
export type SavedMessageItemCreateEvent = z.infer<typeof SavedMessageItemCreateEvent>;

export const SavedMessageItemUpdateEvent = z.object({
	item: SavedMessageItemResponse,
});
export type SavedMessageItemUpdateEvent = z.infer<typeof SavedMessageItemUpdateEvent>;

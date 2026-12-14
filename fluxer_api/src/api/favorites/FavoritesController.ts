// SPDX-License-Identifier: AGPL-3.0-or-later

import {Readable} from 'node:stream';
import type {ReadableStream as WebReadableStream} from 'node:stream/web';
import {mediaUrlForRequester} from '@app/api/attachment/AttachmentMediaAccess';
import {signAttachmentUrl} from '@app/api/attachment/AttachmentUrls';
import {createChannelID, createFavoriteItemID, createMessageID, createSavedMessageItemID} from '@app/api/BrandedTypes';
import {viewerFromCtx} from '@app/api/experiment/ChannelThreadsGate';
import {mapFavoriteItemToResponse} from '@app/api/favorites/FavoriteItem';
import {favoritesActiveForUser, favoritesIsTruth, favoritesIsWritten} from '@app/api/favorites/FavoritesConfig';
import {getFavorites} from '@app/api/favorites/FavoritesModule';
import {decodeCursor, encodeCursor, type FavoriteUpload} from '@app/api/favorites/FavoritesService';
import {resolveAttachmentMaxFileSize} from '@app/api/limits/AttachmentFileSizeLimit';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {RawUploadRoute} from '@app/api/middleware/RequestBodyLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {getLimitConfigService} from '@app/api/middleware/ServiceSingletons';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import {getSavedMessages} from '@app/api/saved_messages/SavedMessageModule';
import {searchSavedMessages} from '@app/api/saved_messages/SavedMessageSearch';
import {SavedMessageStore} from '@app/api/saved_messages/SavedMessageStore';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {Headers as HttpHeaders} from '@fluxer/constants/src/Headers';
import {FileSizeTooLargeError} from '@fluxer/errors/src/domains/core/FileSizeTooLargeError';
import {MediaMetadataError} from '@fluxer/errors/src/domains/core/MediaMetadataError';
import {FavoriteFileMismatchError} from '@fluxer/errors/src/domains/favorites/FavoriteFileMismatchError';
import {FavoritesUnavailableError} from '@fluxer/errors/src/domains/favorites/FavoritesUnavailableError';
import {UnknownFavoriteItemError} from '@fluxer/errors/src/domains/favorites/UnknownFavoriteItemError';
import {
	AnyFavoriteItemListResponse,
	AnyFavoriteItemResponse,
	AnyFavoritesSearchResponse,
	BulkUnfavoriteRequest,
	FavoriteItemIdParam,
	FavoriteItemListResponse,
	FavoriteItemRequest,
	FavoriteItemResponse,
	type FavoriteKind,
	FavoritesBootQuery,
	FavoritesStateResponse,
	ListFavoritesQuery,
	SAVED_MESSAGE_KIND,
	SearchFavoritesQuery,
	UpdateFavoriteItemRequest,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';

const SECURITY = ['bearerToken', 'sessionToken'] as const;
const TAGS = ['Favorites'];

const FavoritesUserRequired = createMiddleware<HonoEnv>(async (ctx, next) => {
	if (!(await favoritesActiveForUser(ctx.get('user').id))) throw new FavoritesUnavailableError();
	await next();
});

function favoritesFor(ctx: Context<HonoEnv>) {
	if (!favoritesIsWritten()) throw new FavoritesUnavailableError();
	return getFavorites(ctx.get('channelService'));
}

function writableFavoritesFor(ctx: Context<HonoEnv>) {
	if (!favoritesIsTruth()) throw new FavoritesUnavailableError();
	return getFavorites(ctx.get('channelService'));
}

function bookmarksFor(ctx: Context<HonoEnv>) {
	if (!favoritesIsWritten()) throw new FavoritesUnavailableError();
	return getSavedMessages(ctx.get('channelService'));
}

function writableBookmarksFor(ctx: Context<HonoEnv>) {
	if (!favoritesIsTruth()) throw new FavoritesUnavailableError();
	return getSavedMessages(ctx.get('channelService'));
}

function wantsMessages(kinds: ReadonlyArray<string> | undefined): boolean {
	return kinds?.includes(SAVED_MESSAGE_KIND) === true;
}

function mediaKinds(kinds: ReadonlyArray<string> | undefined): Array<FavoriteKind> | undefined {
	return kinds as Array<FavoriteKind> | undefined;
}

async function isMessageSave(ctx: Context<HonoEnv>): Promise<boolean> {
	const body = (await ctx.req.json().catch(() => null)) as {source?: {type?: unknown}} | null;
	return body?.source?.type === SAVED_MESSAGE_KIND;
}

export function FavoritesController(app: HonoApp) {
	app.get(
		'/users/@me/favorites',
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_READ),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		Validator('query', ListFavoritesQuery),
		OpenAPI({
			operationId: 'list_favorite_items',
			summary: 'List favorites',
			responseSchema: AnyFavoriteItemListResponse,
			statusCode: 200,
			security: [...SECURITY],
			tags: TAGS,
			description:
				'Pages through favorites, newest first, with an optional kind filter. With kind message it pages through bookmarked messages instead, which are never listed together with media.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			if (wantsMessages(query.kind)) {
				const result = await bookmarksFor(ctx).list(ctx.get('user'), viewerFromCtx(ctx), {
					cursor: query.cursor ?? null,
					limit: query.limit ?? null,
				});
				return ctx.json(result);
			}
			const result = await favoritesFor(ctx).service.list(ctx.get('user').id, {...query, kind: mediaKinds(query.kind)});
			return ctx.json(result);
		},
	);
	app.get(
		'/users/@me/favorites/boot',
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_READ),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		Validator('query', FavoritesBootQuery),
		OpenAPI({
			operationId: 'boot_favorite_items',
			summary: 'Get the favorites to keep in memory',
			responseSchema: FavoriteItemListResponse,
			statusCode: 200,
			security: [...SECURITY],
			tags: TAGS,
			description:
				'Returns the items a client keeps in memory, in pages. In local mode that is every item, in server mode the newest ram_limit items.',
		}),
		async (ctx) => {
			const result = await favoritesFor(ctx).service.boot(ctx.get('user').id, ctx.req.valid('query').cursor ?? null);
			return ctx.json(result);
		},
	);
	app.get(
		'/users/@me/favorites/search',
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_SEARCH),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		Validator('query', SearchFavoritesQuery),
		OpenAPI({
			operationId: 'search_favorite_items',
			summary: 'Search favorites',
			responseSchema: AnyFavoritesSearchResponse,
			statusCode: 200,
			security: [...SECURITY],
			tags: TAGS,
			description:
				'Searches names, tags, alt text, filenames and GIF titles of favorites. With kind message it searches the saved copies of bookmarked messages, with optional community, channel, author and file filters.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			if (wantsMessages(query.kind)) {
				const user = ctx.get('user');
				const bookmarks = bookmarksFor(ctx);
				const limit = Math.min(query.limit ?? 25, 50);
				const found = await searchSavedMessages(
					query.q,
					{
						userId: user.id.toString(),
						guildId: query.guild_id?.toString(),
						channelId: query.channel_id?.toString(),
						authorId: query.author_id?.toString(),
						hasAttachment: query.has === 'attachment',
					},
					{limit, cursor: query.cursor ? decodeCursor(query.cursor) : undefined},
				);
				const rows = await SavedMessageStore.getItems(user.id, found.ids);
				const live = await bookmarks.liveOnly(user.id, rows);
				const byId = new Map(live.map((row) => [row.item_id.toString(), row]));
				const ordered = found.ids.map((id) => byId.get(id.toString())).filter((row) => row !== undefined);
				return ctx.json({
					items: await bookmarks.mapItems({user, viewer: viewerFromCtx(ctx), live: true}, ordered),
					next_cursor: found.cursor ? encodeCursor(found.cursor) : null,
					partial: found.partial,
					scanned: found.scanned,
				});
			}
			const result = await favoritesFor(ctx).service.search(ctx.get('user').id, {
				q: query.q,
				kinds: mediaKinds(query.kind),
				limit: query.limit,
				cursor: query.cursor,
			});
			return ctx.json(result);
		},
	);
	app.get(
		'/users/@me/favorites/state',
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_READ),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'get_favorites_state',
			summary: 'Get favorites state',
			responseSchema: FavoritesStateResponse,
			statusCode: 200,
			security: [...SECURITY],
			tags: TAGS,
			description: 'Returns the client mode, item count and collection version.',
		}),
		async (ctx) => ctx.json(await favoritesFor(ctx).service.getState(ctx.get('user'))),
	);
	app.post(
		'/users/@me/favorites/bulk-delete',
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_BULK),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		Validator('json', BulkUnfavoriteRequest),
		OpenAPI({
			operationId: 'bulk_unfavorite_items',
			summary: 'Unfavorite several items',
			responseSchema: null,
			statusCode: 204,
			security: [...SECURITY],
			tags: TAGS,
			description: 'Unfavorites up to 100 items. Bookmarked messages in the list are removed as well.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const favorites = writableFavoritesFor(ctx);
			const bookmarks = writableBookmarksFor(ctx);
			const ids = ctx.req.valid('json').item_ids;
			const messageItems = await SavedMessageStore.getItems(
				userId,
				ids.map((id) => createSavedMessageItemID(id)),
			);
			const messageIds = new Set(messageItems.map((item) => item.item_id.toString()));
			const removed = [];
			for (const item of messageItems) {
				removed.push(await bookmarks.unsave(userId, {itemId: item.item_id}, {dispatch: false}));
			}
			await bookmarks.dispatchRemoved(removed);
			const mediaIds = ids.filter((id) => !messageIds.has(id.toString())).map((id) => createFavoriteItemID(id));
			if (mediaIds.length > 0) await favorites.service.bulkUnfavorite(userId, mediaIds);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/users/@me/favorites',
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_WRITE),
		RateLimitMiddleware(RateLimitConfigs.USER_SAVED_MESSAGES_DAILY, {
			skipRouteLimit: async (ctx) => !(await isMessageSave(ctx)),
		}),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		Validator('json', FavoriteItemRequest),
		OpenAPI({
			operationId: 'favorite_item',
			summary: 'Favorite an item',
			responseSchema: AnyFavoriteItemResponse,
			statusCode: 201,
			security: [...SECURITY],
			tags: TAGS,
			description:
				'Favorites an attachment, embed, GIF or link at once and fills in its details in the background. A message source bookmarks the message and keeps a copy of it as it is now. Favoriting something already favorited returns it with status 200.',
		}),
		async (ctx) => {
			const body = ctx.req.valid('json');
			if (body.source.type === SAVED_MESSAGE_KIND) {
				const result = await writableBookmarksFor(ctx).save(
					ctx.get('user'),
					viewerFromCtx(ctx),
					createChannelID(body.source.channel_id),
					createMessageID(body.source.message_id),
					{nonce: body.nonce, name: body.name, tags: body.tags},
				);
				return ctx.json(result.item, result.created ? 201 : 200);
			}
			const favorites = writableFavoritesFor(ctx);
			let source = body.source;
			if (source.type === 'url') {
				const mediaUrl = await mediaUrlForRequester(ctx, source.url);
				if (mediaUrl === null) throw new MediaMetadataError('URL');
				if (mediaUrl !== undefined) source = {type: 'url', url: signAttachmentUrl(mediaUrl)};
			}
			const result = await favorites.service.favorite(ctx.get('user'), {
				source,
				kind: body.kind,
				name: body.name,
				altText: body.alt_text,
				tags: body.tags,
				preview: body.preview,
				nonce: body.nonce,
				favoritedAt: restoredFavoritedAt(body.favorited_at),
				viewer: viewerFromCtx(ctx),
			});
			return ctx.json(mapFavoriteItemToResponse(result.row), result.created ? 201 : 200);
		},
	);
	app.post(
		'/users/@me/favorites/upload',
		RawUploadRoute(),
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_WRITE),
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_UPLOAD),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'upload_favorite_item',
			summary: 'Favorite an uploaded file',
			responseSchema: FavoriteItemResponse,
			statusCode: 201,
			security: [...SECURITY],
			tags: TAGS,
			description:
				'Favorites a file from your device. The request body is the file itself, with its type in Content-Type and an optional URL-encoded name in X-Filename. The file must be an image, GIF, video or audio file, and the usual attachment size limit applies. Fluxer keeps the file. Uploading a file that is already a favorite returns that favorite with status 200.',
		}),
		async (ctx) => {
			const favorites = writableFavoritesFor(ctx);
			const upload = rawUpload(ctx, () => new MediaMetadataError('file'));
			const result = await favorites.service.favoriteUpload(ctx.get('user'), upload);
			return ctx.json(mapFavoriteItemToResponse(result.row), result.created ? 201 : 200);
		},
	);
	app.get(
		'/users/@me/favorites/:item_id',
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_READ),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		Validator('param', FavoriteItemIdParam),
		OpenAPI({
			operationId: 'get_favorite_item',
			summary: 'Get a favorite',
			responseSchema: AnyFavoriteItemResponse,
			statusCode: 200,
			security: [...SECURITY],
			tags: TAGS,
			description: 'Returns one favorite or bookmarked message.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const id = ctx.req.valid('param').item_id;
			const favorites = favoritesFor(ctx);
			const [media, message] = await Promise.all([
				favorites.service.repository.getItem(user.id, createFavoriteItemID(id)),
				SavedMessageStore.getItem(user.id, createSavedMessageItemID(id)),
			]);
			if (message) {
				return ctx.json(await bookmarksFor(ctx).getItem(user, viewerFromCtx(ctx), message.item_id));
			}
			if (!media) throw new UnknownFavoriteItemError();
			return ctx.json(mapFavoriteItemToResponse(media));
		},
	);
	app.patch(
		'/users/@me/favorites/:item_id',
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_WRITE),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		Validator('param', FavoriteItemIdParam),
		Validator('json', UpdateFavoriteItemRequest),
		OpenAPI({
			operationId: 'update_favorite_item',
			summary: 'Edit a favorite',
			responseSchema: AnyFavoriteItemResponse,
			statusCode: 200,
			security: [...SECURITY],
			tags: TAGS,
			description:
				'Changes the name, alt text or tags of a favorite. For a bookmarked message it changes its label and tags, and a null name clears the label.',
		}),
		async (ctx) => {
			const body = ctx.req.valid('json');
			const user = ctx.get('user');
			const id = ctx.req.valid('param').item_id;
			const favorites = writableFavoritesFor(ctx);
			const message = await SavedMessageStore.getItem(user.id, createSavedMessageItemID(id));
			if (message) {
				const raw = (await ctx.req.json().catch(() => ({}))) as Record<string, unknown>;
				const updated = await writableBookmarksFor(ctx).update(user, viewerFromCtx(ctx), message.item_id, {
					...('name' in raw && {name: body.name ?? null}),
					...(body.tags != null && {tags: body.tags}),
				});
				return ctx.json(updated);
			}
			const row = await favorites.service.update(
				ctx.get('user'),
				createFavoriteItemID(ctx.req.valid('param').item_id),
				{name: body.name, altText: body.alt_text, tags: body.tags},
			);
			return ctx.json(mapFavoriteItemToResponse(row));
		},
	);
	app.delete(
		'/users/@me/favorites/:item_id',
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_WRITE),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		Validator('param', FavoriteItemIdParam),
		OpenAPI({
			operationId: 'unfavorite_item',
			summary: 'Unfavorite an item',
			responseSchema: null,
			statusCode: 204,
			security: [...SECURITY],
			tags: TAGS,
			description: 'Unfavorites the item, or removes the bookmark and its saved copy.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const id = ctx.req.valid('param').item_id;
			const favorites = writableFavoritesFor(ctx);
			const message = await SavedMessageStore.getItem(userId, createSavedMessageItemID(id));
			if (message) {
				await writableBookmarksFor(ctx).unsave(userId, {itemId: message.item_id});
				return ctx.body(null, 204);
			}
			await favorites.service.unfavorite(userId, createFavoriteItemID(id));
			return ctx.body(null, 204);
		},
	);
	app.put(
		'/users/@me/favorites/:item_id/file',
		RawUploadRoute(),
		RateLimitMiddleware(RateLimitConfigs.FAVORITES_RESTORE),
		LoginRequired,
		FavoritesUserRequired,
		DefaultUserOnly,
		Validator('param', FavoriteItemIdParam),
		OpenAPI({
			operationId: 'restore_favorite_file',
			summary: 'Restore the file of a favorite',
			responseSchema: FavoriteItemResponse,
			statusCode: 200,
			security: [...SECURITY],
			tags: TAGS,
			description:
				'For a favorite whose original is gone. The request body is the file itself, with its type in Content-Type and an optional URL-encoded name in X-Filename. When the favorite knows its file, the upload must be that file. The usual attachment size limit applies.',
		}),
		async (ctx) => {
			const favorites = writableFavoritesFor(ctx);
			const upload = rawUpload(ctx, () => new FavoriteFileMismatchError());
			const row = await favorites.service.restoreFile(
				ctx.get('user'),
				createFavoriteItemID(ctx.req.valid('param').item_id),
				upload,
			);
			return ctx.json(mapFavoriteItemToResponse(row));
		},
	);
}

function rawUpload(ctx: Context<HonoEnv>, missingBody: () => Error): FavoriteUpload {
	const body = ctx.req.raw.body;
	if (!body) throw missingBody();
	const maxBytes = resolveAttachmentMaxFileSize(getLimitConfigService().getConfigSnapshot(), {user: ctx.get('user')});
	const declared = Number(ctx.req.header('content-length') ?? '0');
	if (declared > maxBytes) throw new FileSizeTooLargeError(maxBytes);
	return {
		body: Readable.fromWeb(body as WebReadableStream<Uint8Array>),
		contentType: ctx.req.header('content-type')?.split(';')[0]?.trim() || null,
		filename: decodedFilename(ctx.req.header(HttpHeaders.X_FILENAME)),
		maxBytes,
	};
}

function restoredFavoritedAt(value: string | null | undefined): Date | undefined {
	if (!value) return undefined;
	const at = new Date(value);
	return at.getTime() < Date.now() ? at : undefined;
}

function decodedFilename(value: string | undefined): string | null {
	if (!value) return null;
	try {
		return decodeURIComponent(value).slice(0, 200);
	} catch {
		return null;
	}
}

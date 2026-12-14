// SPDX-License-Identifier: AGPL-3.0-or-later

import {Readable} from 'node:stream';
import {createChannelID, createGuildID, createMessageID} from '@app/api/BrandedTypes';
import {viewerFromCtx} from '@app/api/experiment/ChannelThreadsGate';
import {StorageObjectRangeNotSatisfiableError} from '@app/api/infrastructure/IStorageService';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {HarvestIdParam, MessageIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {MessageListResponse} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import {
	HarvestArchiveResponse,
	HarvestCreationResponseSchema,
	HarvestDownloadQuery,
	HarvestDownloadUrlResponse,
	HarvestStatusResponseSchema,
	HarvestStatusResponseSchemaNullable,
} from '@fluxer/schema/src/domains/user/UserHarvestSchemas';
import {
	HarvestSelfDataRequest,
	MarkMentionsReadRequest,
	SaveMessageRequest,
	UserMentionsQueryRequest,
	UserSavedMessagesQueryRequest,
} from '@fluxer/schema/src/domains/user/UserRequestSchemas';
import {SavedMessageEntryListResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';

export function UserContentController(app: HonoApp) {
	app.get(
		'/users/@me/mentions',
		RateLimitMiddleware(RateLimitConfigs.USER_MENTIONS_READ),
		LoginRequired,
		DefaultUserOnly,
		Validator('query', UserMentionsQueryRequest),
		OpenAPI({
			operationId: 'list_mentions_for_current_user',
			summary: 'List mentions for current user',
			responseSchema: MessageListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Lists recent messages that mention the current user.',
		}),
		async (ctx) => {
			const {limit, roles, everyone, guilds, before, guild_id, with_saved} = ctx.req.valid('query');
			const response = await ctx.get('userContentRequestService').listMentions({
				viewer: viewerFromCtx(ctx),
				userId: ctx.get('user').id,
				limit,
				everyone,
				roles,
				guilds,
				before: before ? createMessageID(before) : undefined,
				guildId: guild_id ? createGuildID(guild_id) : undefined,
				includeSaved: with_saved,
			});
			return ctx.json(response);
		},
	);
	app.post(
		'/users/@me/mentions/read',
		RateLimitMiddleware(RateLimitConfigs.USER_MENTIONS_DELETE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', MarkMentionsReadRequest),
		OpenAPI({
			operationId: 'mark_mentions_read',
			summary: 'Mark mentions read',
			requestSchema: MarkMentionsReadRequest,
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Removes several messages from the current user's mentions.",
		}),
		async (ctx) => {
			await ctx.get('userContentRequestService').markMentionsRead({
				userId: ctx.get('user').id,
				messageIds: ctx.req.valid('json').message_ids.map((messageId) => createMessageID(messageId)),
			});
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/users/@me/mentions/:message_id',
		RateLimitMiddleware(RateLimitConfigs.USER_MENTIONS_DELETE),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', MessageIdParam),
		OpenAPI({
			operationId: 'delete_mention',
			summary: 'Delete mention',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Removes a message from the current user's mentions.",
		}),
		async (ctx) => {
			await ctx.get('userContentRequestService').deleteMention({
				userId: ctx.get('user').id,
				messageId: createMessageID(ctx.req.valid('param').message_id),
			});
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/users/@me/saved-messages',
		RateLimitMiddleware(RateLimitConfigs.USER_SAVED_MESSAGES_READ),
		LoginRequired,
		DefaultUserOnly,
		Validator('query', UserSavedMessagesQueryRequest),
		OpenAPI({
			operationId: 'list_saved_messages',
			summary: 'List saved messages',
			responseSchema: SavedMessageEntryListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Lists the messages the current user has saved.',
		}),
		async (ctx) => {
			const {limit, before} = ctx.req.valid('query');
			const response = await ctx.get('userContentRequestService').listSavedMessages({
				viewer: viewerFromCtx(ctx),
				userId: ctx.get('user').id,
				limit,
				before: before ? createMessageID(before) : undefined,
			});
			return ctx.json(response, 200);
		},
	);
	app.post(
		'/users/@me/saved-messages',
		RateLimitMiddleware(RateLimitConfigs.USER_SAVED_MESSAGES_WRITE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', SaveMessageRequest),
		OpenAPI({
			operationId: 'save_message',
			summary: 'Save message',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Saves a message for the current user.',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('json');
			await ctx.get('userContentRequestService').saveMessage({
				viewer: viewerFromCtx(ctx),
				userId: ctx.get('user').id,
				channelId: createChannelID(channel_id),
				messageId: createMessageID(message_id),
			});
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/users/@me/saved-messages/:message_id',
		RateLimitMiddleware(RateLimitConfigs.USER_SAVED_MESSAGES_WRITE),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', MessageIdParam),
		OpenAPI({
			operationId: 'unsave_message',
			summary: 'Unsave message',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Removes a message from the current user's saved messages.",
		}),
		async (ctx) => {
			await ctx.get('userContentRequestService').unsaveMessage({
				userId: ctx.get('user').id,
				messageId: createMessageID(ctx.req.valid('param').message_id),
			});
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/users/@me/harvest',
		RateLimitMiddleware(RateLimitConfigs.USER_DATA_HARVEST),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'request_data_harvest',
			summary: 'Request data harvest',
			responseSchema: HarvestCreationResponseSchema,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Requests an export of all of the current user's data.",
		}),
		async (ctx) => {
			const result = await ctx.get('userContentRequestService').requestHarvest({userId: ctx.get('user').id});
			return ctx.json(result, 200);
		},
	);
	app.post(
		'/users/@me/harvest/filtered',
		RateLimitMiddleware(RateLimitConfigs.USER_DATA_HARVEST),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', HarvestSelfDataRequest),
		OpenAPI({
			operationId: 'request_filtered_data_harvest',
			summary: 'Request filtered data harvest',
			responseSchema: HarvestCreationResponseSchema,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Requests an export of the current user's data with message filters.",
		}),
		async (ctx) => {
			const filter = ctx.req.valid('json');
			const result = await ctx
				.get('userContentRequestService')
				.requestFilteredHarvest({userId: ctx.get('user').id, filter});
			return ctx.json(result, 200);
		},
	);
	app.get(
		'/users/@me/harvest/latest',
		RateLimitMiddleware(RateLimitConfigs.USER_HARVEST_LATEST),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'get_latest_data_harvest',
			summary: 'Get latest data harvest',
			responseSchema: HarvestStatusResponseSchemaNullable,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Returns the current user's most recent data export.",
		}),
		async (ctx) => {
			const harvest = await ctx.get('userContentRequestService').getLatestHarvest({userId: ctx.get('user').id});
			return ctx.json(harvest, 200);
		},
	);
	app.get(
		'/users/@me/harvest/:harvest_id',
		RateLimitMiddleware(RateLimitConfigs.USER_HARVEST_STATUS),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', HarvestIdParam),
		OpenAPI({
			operationId: 'get_data_harvest_status',
			summary: 'Get data harvest status',
			responseSchema: HarvestStatusResponseSchema,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Returns the status of a data export.',
		}),
		async (ctx) => {
			const {harvest_id: harvestId} = ctx.req.valid('param');
			const harvest = await ctx.get('userContentRequestService').getHarvestStatus({
				userId: ctx.get('user').id,
				harvestId,
			});
			return ctx.json(harvest, 200);
		},
	);
	app.get(
		'/harvest-downloads/:harvest_id',
		RateLimitMiddleware(RateLimitConfigs.USER_HARVEST_DOWNLOAD_FILE),
		Validator('param', HarvestIdParam),
		Validator('query', HarvestDownloadQuery, (result, ctx) =>
			result.success ? undefined : ctx.text('Not Found', 404),
		),
		OpenAPI({
			operationId: 'download_data_harvest_archive',
			summary: 'Download data harvest archive',
			responseSchema: HarvestArchiveResponse,
			responseContentType: 'application/zip',
			statusCode: [200, 206],
			security: [],
			tags: ['Users'],
			description: 'Downloads a completed data export with a signed link.',
		}),
		async (ctx) => {
			const {harvest_id: harvestId} = ctx.req.valid('param');
			const {token} = ctx.req.valid('query');
			try {
				const result = await ctx.get('userContentRequestService').streamHarvestDownload({
					harvestId,
					token,
					range: ctx.req.header('range') ?? undefined,
					storageService: ctx.get('storageService'),
				});
				if (!result) {
					return ctx.text('Not Found', 404);
				}
				const headers = new Headers();
				headers.set('Content-Type', result.contentType ?? 'application/zip');
				headers.set('Content-Disposition', `attachment; filename="${encodeURIComponent(result.filename)}"`);
				headers.set('Content-Length', String(result.contentLength));
				headers.set('Cache-Control', 'private, no-store');
				headers.set('Accept-Ranges', 'bytes');
				if (result.contentRange) {
					headers.set('Content-Range', result.contentRange);
				}
				return new Response(Readable.toWeb(result.body) as ReadableStream, {
					status: result.contentRange ? 206 : 200,
					headers,
				});
			} catch (error) {
				if (error instanceof StorageObjectRangeNotSatisfiableError) {
					return ctx.text('Range Not Satisfiable', 416);
				}
				throw error;
			}
		},
	);
	app.get(
		'/users/@me/harvest/:harvest_id/download',
		RateLimitMiddleware(RateLimitConfigs.USER_HARVEST_DOWNLOAD),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', HarvestIdParam),
		OpenAPI({
			operationId: 'get_data_harvest_download_url',
			summary: 'Get data harvest download URL',
			responseSchema: HarvestDownloadUrlResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Returns a temporary download URL for a completed data export.',
		}),
		async (ctx) => {
			const {harvest_id: harvestId} = ctx.req.valid('param');
			const result = await ctx.get('userContentRequestService').getHarvestDownloadUrl({
				userId: ctx.get('user').id,
				harvestId,
				storageService: ctx.get('storageService'),
			});
			return ctx.json(result, 200);
		},
	);
}

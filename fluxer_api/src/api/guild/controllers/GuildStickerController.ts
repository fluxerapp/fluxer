// SPDX-License-Identifier: AGPL-3.0-or-later

import {createGuildID, createStickerID} from '@app/api/BrandedTypes';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {jsonAssetBodyLimit, RequestBodyLimit} from '@app/api/middleware/RequestBodyLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {
	GuildIdParam,
	GuildIdStickerIdParam,
	StickerIdParam,
} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {PurgeQuery} from '@fluxer/schema/src/domains/common/CommonQuerySchemas';
import {
	GuildExpressionSourceGuildResponse,
	GuildStickerBulkCreateResponse,
	GuildStickerMetadataResponse,
	GuildStickerResponse,
	GuildStickerWithUserListResponse,
} from '@fluxer/schema/src/domains/guild/GuildEmojiSchemas';
import {
	GuildStickerBulkCreateRequest,
	GuildStickerCloneRequest,
	GuildStickerCreateRequest,
	GuildStickerUpdateRequest,
} from '@fluxer/schema/src/domains/guild/GuildRequestSchemas';

export function GuildStickerController(app: HonoApp) {
	app.post(
		'/guilds/:guild_id/stickers',
		RateLimitMiddleware(RateLimitConfigs.GUILD_STICKER_CREATE),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('json', GuildStickerCreateRequest),
		OpenAPI({
			operationId: 'create_guild_sticker',
			summary: 'Create guild sticker',
			responseSchema: GuildStickerResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Uploads a new sticker to the guild. Requires the CREATE_EXPRESSIONS permission.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const {name, description, tags, image} = ctx.req.valid('json');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const sticker = await ctx
				.get('guildService')
				.content.stickers.createSticker({user, guildId, name, description, tags, image}, auditLogReason);
			return ctx.json(sticker);
		},
	);
	app.post(
		'/guilds/:guild_id/stickers/bulk',
		RequestBodyLimit(jsonAssetBodyLimit({sticker: 50})),
		RateLimitMiddleware(RateLimitConfigs.GUILD_STICKER_BULK_CREATE),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('json', GuildStickerBulkCreateRequest),
		OpenAPI({
			operationId: 'bulk_create_guild_stickers',
			summary: 'Bulk create guild stickers',
			responseSchema: GuildStickerBulkCreateResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Creates several stickers in one request. Requires the CREATE_EXPRESSIONS permission.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const {stickers} = ctx.req.valid('json');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const result = await ctx
				.get('guildService')
				.content.stickers.bulkCreateStickers({user, guildId, stickers}, auditLogReason);
			return ctx.json(result);
		},
	);
	app.post(
		'/guilds/:guild_id/stickers/clone',
		RateLimitMiddleware(RateLimitConfigs.GUILD_STICKER_CLONE),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('json', GuildStickerCloneRequest),
		OpenAPI({
			operationId: 'clone_guild_sticker',
			summary: 'Clone guild sticker',
			responseSchema: GuildStickerResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Copies an existing sticker into this guild. Requires the CREATE_EXPRESSIONS permission.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const {source_sticker_id} = ctx.req.valid('json');
			const sourceStickerId = createStickerID(source_sticker_id);
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const sticker = await ctx
				.get('guildService')
				.content.stickers.cloneSticker({user, guildId, sourceStickerId}, auditLogReason);
			return ctx.json(sticker);
		},
	);
	app.get(
		'/guilds/:guild_id/stickers',
		RateLimitMiddleware(RateLimitConfigs.GUILD_STICKERS_LIST),
		LoginRequired,
		Validator('param', GuildIdParam),
		OpenAPI({
			operationId: 'list_guild_stickers',
			summary: 'List guild stickers',
			responseSchema: GuildStickerWithUserListResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Lists the custom stickers of the guild.',
		}),
		async (ctx) => {
			const {guild_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const guildId = createGuildID(guild_id);
			const requestCache = ctx.get('requestCache');
			return ctx.json(await ctx.get('guildService').content.stickers.getStickers({userId, guildId, requestCache}));
		},
	);
	app.patch(
		'/guilds/:guild_id/stickers/:sticker_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_STICKER_UPDATE),
		LoginRequired,
		Validator('param', GuildIdStickerIdParam),
		Validator('json', GuildStickerUpdateRequest),
		OpenAPI({
			operationId: 'update_guild_sticker',
			summary: 'Update guild sticker',
			responseSchema: GuildStickerResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description:
				'Updates the name, description or tags of a sticker. Requires the MANAGE_EXPRESSIONS permission for stickers made by others.',
		}),
		async (ctx) => {
			const {guild_id, sticker_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const guildId = createGuildID(guild_id);
			const stickerId = createStickerID(sticker_id);
			const {name, description, tags} = ctx.req.valid('json');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			return ctx.json(
				await ctx
					.get('guildService')
					.content.stickers.updateSticker({userId, guildId, stickerId, name, description, tags}, auditLogReason),
			);
		},
	);
	app.delete(
		'/guilds/:guild_id/stickers/:sticker_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_STICKER_DELETE),
		RateLimitMiddleware(RateLimitConfigs.GUILD_STICKER_DELETE_DAILY),
		LoginRequired,
		Validator('param', GuildIdStickerIdParam),
		Validator('query', PurgeQuery),
		OpenAPI({
			operationId: 'delete_guild_sticker',
			summary: 'Delete guild sticker',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description:
				'Deletes a sticker from the guild. Requires the MANAGE_EXPRESSIONS permission for stickers made by others.',
		}),
		async (ctx) => {
			const {guild_id, sticker_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const guildId = createGuildID(guild_id);
			const stickerId = createStickerID(sticker_id);
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const {purge = false} = ctx.req.valid('query');
			await ctx.get('guildService').content.stickers.deleteSticker({userId, guildId, stickerId, purge}, auditLogReason);
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/stickers/:sticker_id/metadata',
		RateLimitMiddleware(RateLimitConfigs.GUILD_STICKER_METADATA),
		LoginRequired,
		Validator('param', StickerIdParam),
		OpenAPI({
			operationId: 'get_sticker_metadata',
			summary: 'Get sticker metadata',
			description: 'Returns basic metadata for a custom sticker.',
			responseSchema: GuildStickerMetadataResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Stickers'],
		}),
		async (ctx) => {
			const stickerId = createStickerID(ctx.req.valid('param').sticker_id);
			return ctx.json(await ctx.get('guildService').getStickerMetadata(stickerId));
		},
	);

	app.get(
		'/stickers/:sticker_id/source',
		RateLimitMiddleware(RateLimitConfigs.GUILD_STICKER_SOURCE),
		LoginRequired,
		Validator('param', StickerIdParam),
		OpenAPI({
			operationId: 'get_sticker_source',
			summary: 'Get sticker source guild',
			description: 'Returns the public details of the guild a sticker belongs to.',
			responseSchema: GuildExpressionSourceGuildResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Stickers'],
		}),
		async (ctx) => {
			const stickerId = createStickerID(ctx.req.valid('param').sticker_id);
			return ctx.json(await ctx.get('guildService').getStickerSource(stickerId, ctx.get('user').id));
		},
	);
}

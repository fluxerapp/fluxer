// SPDX-License-Identifier: AGPL-3.0-or-later

import {createEmojiID, createGuildID} from '@app/api/BrandedTypes';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {jsonAssetBodyLimit, RequestBodyLimit} from '@app/api/middleware/RequestBodyLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {EmojiIdParam, GuildIdEmojiIdParam, GuildIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {PurgeQuery} from '@fluxer/schema/src/domains/common/CommonQuerySchemas';
import {
	GuildEmojiBulkCreateResponse,
	GuildEmojiMetadataResponse,
	GuildEmojiResponse,
	GuildEmojiWithUserListResponse,
	GuildExpressionSourceGuildResponse,
} from '@fluxer/schema/src/domains/guild/GuildEmojiSchemas';
import {
	GuildEmojiBulkCreateRequest,
	GuildEmojiCloneRequest,
	GuildEmojiCreateRequest,
	GuildEmojiUpdateRequest,
} from '@fluxer/schema/src/domains/guild/GuildRequestSchemas';

export function GuildEmojiController(app: HonoApp) {
	app.post(
		'/guilds/:guild_id/emojis',
		RateLimitMiddleware(RateLimitConfigs.GUILD_EMOJI_CREATE),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('json', GuildEmojiCreateRequest),
		OpenAPI({
			operationId: 'create_guild_emoji',
			summary: 'Create guild emoji',
			responseSchema: GuildEmojiResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Uploads a new custom emoji to the guild. Requires the CREATE_EXPRESSIONS permission.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const {name, image} = ctx.req.valid('json');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const emoji = await ctx
				.get('guildService')
				.content.emojis.createEmoji({user, guildId, name, image}, auditLogReason);
			return ctx.json(emoji);
		},
	);
	app.post(
		'/guilds/:guild_id/emojis/bulk',
		RequestBodyLimit(jsonAssetBodyLimit({emoji: 50})),
		RateLimitMiddleware(RateLimitConfigs.GUILD_EMOJI_BULK_CREATE),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('json', GuildEmojiBulkCreateRequest),
		OpenAPI({
			operationId: 'bulk_create_guild_emojis',
			summary: 'Bulk create guild emojis',
			responseSchema: GuildEmojiBulkCreateResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Creates several custom emojis in one request. Requires the CREATE_EXPRESSIONS permission.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const {emojis} = ctx.req.valid('json');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const result = await ctx
				.get('guildService')
				.content.emojis.bulkCreateEmojis({user, guildId, emojis}, auditLogReason);
			return ctx.json(result);
		},
	);
	app.post(
		'/guilds/:guild_id/emojis/clone',
		RateLimitMiddleware(RateLimitConfigs.GUILD_EMOJI_CLONE),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('json', GuildEmojiCloneRequest),
		OpenAPI({
			operationId: 'clone_guild_emoji',
			summary: 'Clone guild emoji',
			responseSchema: GuildEmojiResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Copies an existing custom emoji into this guild. Requires the CREATE_EXPRESSIONS permission.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const {source_emoji_id} = ctx.req.valid('json');
			const sourceEmojiId = createEmojiID(source_emoji_id);
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const emoji = await ctx
				.get('guildService')
				.content.emojis.cloneEmoji({user, guildId, sourceEmojiId}, auditLogReason);
			return ctx.json(emoji);
		},
	);
	app.get(
		'/guilds/:guild_id/emojis',
		RateLimitMiddleware(RateLimitConfigs.GUILD_EMOJIS_LIST),
		LoginRequired,
		Validator('param', GuildIdParam),
		OpenAPI({
			operationId: 'list_guild_emojis',
			summary: 'List guild emojis',
			responseSchema: GuildEmojiWithUserListResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Lists all custom emojis in the guild.',
		}),
		async (ctx) => {
			const {guild_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const guildId = createGuildID(guild_id);
			const requestCache = ctx.get('requestCache');
			return ctx.json(await ctx.get('guildService').content.emojis.getEmojis({userId, guildId, requestCache}));
		},
	);
	app.patch(
		'/guilds/:guild_id/emojis/:emoji_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_EMOJI_UPDATE),
		LoginRequired,
		Validator('param', GuildIdEmojiIdParam),
		Validator('json', GuildEmojiUpdateRequest),
		OpenAPI({
			operationId: 'update_guild_emoji',
			summary: 'Update guild emoji',
			responseSchema: GuildEmojiResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description:
				'Updates the name of a custom emoji. Requires the MANAGE_EXPRESSIONS permission for emojis made by others.',
		}),
		async (ctx) => {
			const {guild_id, emoji_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const guildId = createGuildID(guild_id);
			const emojiId = createEmojiID(emoji_id);
			const {name} = ctx.req.valid('json');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const emoji = await ctx
				.get('guildService')
				.content.emojis.updateEmoji({userId, guildId, emojiId, name}, auditLogReason);
			return ctx.json(emoji);
		},
	);
	app.delete(
		'/guilds/:guild_id/emojis/:emoji_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_EMOJI_DELETE),
		RateLimitMiddleware(RateLimitConfigs.GUILD_EMOJI_DELETE_DAILY),
		LoginRequired,
		Validator('param', GuildIdEmojiIdParam),
		Validator('query', PurgeQuery),
		OpenAPI({
			operationId: 'delete_guild_emoji',
			summary: 'Delete guild emoji',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description:
				'Deletes a custom emoji from the guild. Requires the MANAGE_EXPRESSIONS permission for emojis made by others.',
		}),
		async (ctx) => {
			const {guild_id, emoji_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const guildId = createGuildID(guild_id);
			const emojiId = createEmojiID(emoji_id);
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const {purge = false} = ctx.req.valid('query');
			await ctx.get('guildService').content.emojis.deleteEmoji({userId, guildId, emojiId, purge}, auditLogReason);
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/emojis/:emoji_id/metadata',
		RateLimitMiddleware(RateLimitConfigs.GUILD_EMOJI_METADATA),
		LoginRequired,
		Validator('param', EmojiIdParam),
		OpenAPI({
			operationId: 'get_emoji_metadata',
			summary: 'Get emoji metadata',
			description: 'Returns basic metadata for a custom emoji.',
			responseSchema: GuildEmojiMetadataResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Emojis'],
		}),
		async (ctx) => {
			const emojiId = createEmojiID(ctx.req.valid('param').emoji_id);
			return ctx.json(await ctx.get('guildService').getEmojiMetadata(emojiId));
		},
	);

	app.get(
		'/emojis/:emoji_id/source',
		RateLimitMiddleware(RateLimitConfigs.GUILD_EMOJI_SOURCE),
		LoginRequired,
		Validator('param', EmojiIdParam),
		OpenAPI({
			operationId: 'get_emoji_source',
			summary: 'Get emoji source guild',
			description: 'Returns the public details of the guild a custom emoji belongs to.',
			responseSchema: GuildExpressionSourceGuildResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Emojis'],
		}),
		async (ctx) => {
			const emojiId = createEmojiID(ctx.req.valid('param').emoji_id);
			return ctx.json(await ctx.get('guildService').getEmojiSource(emojiId, ctx.get('user').id));
		},
	);
}

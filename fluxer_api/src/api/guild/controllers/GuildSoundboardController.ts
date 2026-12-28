// SPDX-License-Identifier: AGPL-3.0-or-later

import {createGuildID, createSoundboardSoundID} from '@app/api/BrandedTypes';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {listDefaultSoundboardSounds} from '@app/api/voice/soundboard/SoundboardDefaultSounds';
import {SoundboardGuildGate, SoundboardRouteGate} from '@app/api/voice/soundboard/SoundboardSwitch';
import {GuildIdParam, GuildIdSoundIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {GuildExpressionSourceGuildResponse} from '@fluxer/schema/src/domains/guild/GuildEmojiSchemas';
import {
	GuildSoundboardSoundCreateRequest,
	GuildSoundboardSoundListResponse,
	GuildSoundboardSoundUpdateRequest,
	SoundboardDefaultSoundListResponse,
	SoundboardSoundResponse,
} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';

export function GuildSoundboardController(app: HonoApp) {
	app.get(
		'/soundboard-default-sounds',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.SOUNDBOARD_DEFAULT_SOUNDS_LIST),
		LoginRequired,
		OpenAPI({
			operationId: 'list_default_soundboard_sounds',
			summary: 'List default soundboard sounds',
			responseSchema: SoundboardDefaultSoundListResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Soundboard'],
			description: 'Returns the soundboard sounds every user can use.',
		}),
		async (ctx) => ctx.json(listDefaultSoundboardSounds()),
	);
	app.get(
		'/guilds/:guild_id/soundboard-sounds',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.GUILD_SOUNDBOARD_SOUNDS_LIST),
		LoginRequired,
		SoundboardGuildGate,
		Validator('param', GuildIdParam),
		OpenAPI({
			operationId: 'list_guild_soundboard_sounds',
			summary: 'List guild soundboard sounds',
			responseSchema: GuildSoundboardSoundListResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Soundboard'],
			description:
				'Returns the soundboard sounds of the guild. Includes the user field when the caller has CREATE_EXPRESSIONS or MANAGE_EXPRESSIONS.',
		}),
		async (ctx) => {
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			return ctx.json(
				await ctx.get('guildService').content.soundboard.listSounds({
					userId: ctx.get('user').id,
					guildId,
					requestCache: ctx.get('requestCache'),
				}),
			);
		},
	);
	app.get(
		'/guilds/:guild_id/soundboard-sounds/:sound_id',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.GUILD_SOUNDBOARD_SOUNDS_LIST),
		LoginRequired,
		SoundboardGuildGate,
		Validator('param', GuildIdSoundIdParam),
		OpenAPI({
			operationId: 'get_guild_soundboard_sound',
			summary: 'Get guild soundboard sound',
			responseSchema: SoundboardSoundResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Soundboard'],
			description:
				'Returns one soundboard sound of the guild. Includes the user field when the caller has CREATE_EXPRESSIONS or MANAGE_EXPRESSIONS.',
		}),
		async (ctx) => {
			const {guild_id, sound_id} = ctx.req.valid('param');
			return ctx.json(
				await ctx.get('guildService').content.soundboard.getSound({
					userId: ctx.get('user').id,
					guildId: createGuildID(guild_id),
					soundId: createSoundboardSoundID(sound_id),
					requestCache: ctx.get('requestCache'),
				}),
			);
		},
	);
	app.post(
		'/guilds/:guild_id/soundboard-sounds',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.GUILD_SOUNDBOARD_SOUND_CREATE),
		LoginRequired,
		SoundboardGuildGate,
		Validator('param', GuildIdParam),
		Validator('json', GuildSoundboardSoundCreateRequest),
		OpenAPI({
			operationId: 'create_guild_soundboard_sound',
			summary: 'Create guild soundboard sound',
			responseSchema: SoundboardSoundResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Soundboard'],
			description:
				'Creates a soundboard sound in the guild. Requires CREATE_EXPRESSIONS. The sound is an MP3 or OGG file of at most 512 KiB and 5.2 seconds.',
		}),
		async (ctx) => {
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			return ctx.json(
				await ctx.get('guildService').content.soundboard.createSound(
					{
						user: ctx.get('user'),
						guildId,
						data: ctx.req.valid('json'),
						requestCache: ctx.get('requestCache'),
					},
					ctx.get('auditLogReason') ?? null,
				),
			);
		},
	);
	app.patch(
		'/guilds/:guild_id/soundboard-sounds/:sound_id',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.GUILD_SOUNDBOARD_SOUND_UPDATE),
		LoginRequired,
		SoundboardGuildGate,
		Validator('param', GuildIdSoundIdParam),
		Validator('json', GuildSoundboardSoundUpdateRequest),
		OpenAPI({
			operationId: 'update_guild_soundboard_sound',
			summary: 'Update guild soundboard sound',
			responseSchema: SoundboardSoundResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Soundboard'],
			description:
				'Updates a soundboard sound. Your own sounds need CREATE_EXPRESSIONS or MANAGE_EXPRESSIONS, other sounds need MANAGE_EXPRESSIONS.',
		}),
		async (ctx) => {
			const {guild_id, sound_id} = ctx.req.valid('param');
			return ctx.json(
				await ctx.get('guildService').content.soundboard.updateSound(
					{
						userId: ctx.get('user').id,
						guildId: createGuildID(guild_id),
						soundId: createSoundboardSoundID(sound_id),
						data: ctx.req.valid('json'),
						requestCache: ctx.get('requestCache'),
					},
					ctx.get('auditLogReason') ?? null,
				),
			);
		},
	);
	app.delete(
		'/guilds/:guild_id/soundboard-sounds/:sound_id',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.GUILD_SOUNDBOARD_SOUND_DELETE),
		LoginRequired,
		SoundboardGuildGate,
		Validator('param', GuildIdSoundIdParam),
		OpenAPI({
			operationId: 'delete_guild_soundboard_sound',
			summary: 'Delete guild soundboard sound',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Soundboard'],
			description:
				'Deletes a soundboard sound and its file. Your own sounds need CREATE_EXPRESSIONS or MANAGE_EXPRESSIONS, other sounds need MANAGE_EXPRESSIONS.',
		}),
		async (ctx) => {
			const {guild_id, sound_id} = ctx.req.valid('param');
			await ctx.get('guildService').content.soundboard.deleteSound(
				{
					userId: ctx.get('user').id,
					guildId: createGuildID(guild_id),
					soundId: createSoundboardSoundID(sound_id),
				},
				ctx.get('auditLogReason') ?? null,
			);
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/soundboard-sounds/:sound_id/guild/:guild_id',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.GUILD_SOUNDBOARD_SOUND_SOURCE),
		LoginRequired,
		SoundboardGuildGate,
		Validator('param', GuildIdSoundIdParam),
		OpenAPI({
			operationId: 'get_soundboard_sound_guild',
			summary: 'Get soundboard sound guild',
			responseSchema: GuildExpressionSourceGuildResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Soundboard'],
			description:
				'Returns the public presentation of the guild that owns the sound. The guild must be discoverable, otherwise this returns an unknown guild error.',
		}),
		async (ctx) => {
			const {guild_id, sound_id} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('guildService')
					.getSoundboardSoundSource(createSoundboardSoundID(sound_id), createGuildID(guild_id), ctx.get('user').id),
			);
		},
	);
}

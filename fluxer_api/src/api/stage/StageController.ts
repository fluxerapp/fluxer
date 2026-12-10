// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID, createGuildID, createUserID} from '@app/api/BrandedTypes';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {ChannelIdParam, GuildIdParam, GuildIdUserIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {VoiceStateResponse} from '@fluxer/schema/src/domains/gateway/GatewaySchemas';
import {
	VoiceStateUpdateSelfRequest,
	VoiceStateUpdateUserRequest,
} from '@fluxer/schema/src/domains/stage/GuildVoiceStateSchemas';
import {
	StageInstanceCreateRequest,
	StageInstanceDeleteQuery,
	StageInstanceResponse,
	StageInstanceUpdateRequest,
} from '@fluxer/schema/src/domains/stage/StageInstanceSchemas';

const SECURITY: Array<'botToken' | 'bearerToken' | 'sessionToken'> = ['botToken', 'bearerToken', 'sessionToken'];

export function StageController(app: HonoApp) {
	app.post(
		'/stage-instances',
		RateLimitMiddleware(RateLimitConfigs.STAGE_INSTANCE_CREATE),
		LoginRequired,
		Validator('json', StageInstanceCreateRequest),
		OpenAPI({
			operationId: 'create_stage_instance',
			summary: 'Start a stage',
			requestSchema: StageInstanceCreateRequest,
			responseSchema: StageInstanceResponse,
			statusCode: 200,
			security: SECURITY,
			tags: ['Channels'],
			description: 'Starts a stage in a stage channel. Requires stage moderator permissions.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const data = ctx.req.valid('json');
			return ctx.json(
				await ctx.get('stageService').createInstance({
					userId,
					data,
					auditLogReason: ctx.get('auditLogReason') ?? null,
				}),
			);
		},
	);
	app.get(
		'/stage-instances/:channel_id',
		RateLimitMiddleware(RateLimitConfigs.STAGE_INSTANCE_READ),
		LoginRequired,
		Validator('param', ChannelIdParam),
		OpenAPI({
			operationId: 'get_stage_instance',
			summary: 'Get a stage',
			responseSchema: StageInstanceResponse,
			statusCode: 200,
			security: SECURITY,
			tags: ['Channels'],
			description: 'Returns the live stage in a stage channel.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			return ctx.json(await ctx.get('stageService').getInstance({userId, channelId}));
		},
	);
	app.patch(
		'/stage-instances/:channel_id',
		RateLimitMiddleware(RateLimitConfigs.STAGE_INSTANCE_WRITE),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('json', StageInstanceUpdateRequest),
		OpenAPI({
			operationId: 'update_stage_instance',
			summary: 'Update a stage',
			requestSchema: StageInstanceUpdateRequest,
			responseSchema: StageInstanceResponse,
			statusCode: 200,
			security: SECURITY,
			tags: ['Channels'],
			description: 'Updates the topic of a live stage. Requires stage moderator permissions.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			return ctx.json(
				await ctx.get('stageService').updateInstance({
					userId,
					channelId,
					data: ctx.req.valid('json'),
					auditLogReason: ctx.get('auditLogReason') ?? null,
				}),
			);
		},
	);
	app.delete(
		'/stage-instances/:channel_id',
		RateLimitMiddleware(RateLimitConfigs.STAGE_INSTANCE_WRITE),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('query', StageInstanceDeleteQuery),
		OpenAPI({
			operationId: 'delete_stage_instance',
			summary: 'End a stage',
			responseSchema: null,
			statusCode: 204,
			security: SECURITY,
			tags: ['Channels'],
			description: 'Ends a live stage. Requires stage moderator permissions.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			await ctx.get('stageService').deleteInstance({
				userId,
				channelId,
				disconnectAll: ctx.req.valid('query').disconnect_all,
				auditLogReason: ctx.get('auditLogReason') ?? null,
			});
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/guilds/:guild_id/voice-states/@me',
		RateLimitMiddleware(RateLimitConfigs.GUILD_VOICE_STATE_READ),
		LoginRequired,
		Validator('param', GuildIdParam),
		OpenAPI({
			operationId: 'get_current_user_voice_state',
			summary: 'Get current user voice state',
			responseSchema: VoiceStateResponse,
			statusCode: 200,
			security: SECURITY,
			tags: ['Guilds'],
			description: "Returns the current user's voice state in a guild.",
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			return ctx.json(await ctx.get('stageService').getVoiceState({userId, guildId, targetId: userId}));
		},
	);
	app.patch(
		'/guilds/:guild_id/voice-states/@me',
		RateLimitMiddleware(RateLimitConfigs.GUILD_VOICE_STATE_SELF_UPDATE),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('json', VoiceStateUpdateSelfRequest),
		OpenAPI({
			operationId: 'update_current_user_voice_state',
			summary: 'Update current user voice state',
			requestSchema: VoiceStateUpdateSelfRequest,
			responseSchema: null,
			statusCode: 204,
			security: SECURITY,
			tags: ['Guilds'],
			description: "Updates the current user's stage state, such as raising a hand or becoming a speaker.",
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			await ctx.get('stageService').updateSelfVoiceState({userId, guildId, data: ctx.req.valid('json')});
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/guilds/:guild_id/voice-states/:user_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_VOICE_STATE_READ),
		LoginRequired,
		Validator('param', GuildIdUserIdParam),
		OpenAPI({
			operationId: 'get_user_voice_state',
			summary: 'Get user voice state',
			responseSchema: VoiceStateResponse,
			statusCode: 200,
			security: SECURITY,
			tags: ['Guilds'],
			description: "Returns a member's voice state in a guild.",
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const params = ctx.req.valid('param');
			return ctx.json(
				await ctx.get('stageService').getVoiceState({
					userId,
					guildId: createGuildID(params.guild_id),
					targetId: createUserID(params.user_id),
				}),
			);
		},
	);
	app.patch(
		'/guilds/:guild_id/voice-states/:user_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_VOICE_STATE_USER_UPDATE),
		LoginRequired,
		Validator('param', GuildIdUserIdParam),
		Validator('json', VoiceStateUpdateUserRequest),
		OpenAPI({
			operationId: 'update_user_voice_state',
			summary: 'Update user voice state',
			requestSchema: VoiceStateUpdateUserRequest,
			responseSchema: null,
			statusCode: 204,
			security: SECURITY,
			tags: ['Guilds'],
			description: 'Invites a member to speak on a stage or moves a speaker to the audience.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const params = ctx.req.valid('param');
			await ctx.get('stageService').updateUserVoiceState({
				userId,
				guildId: createGuildID(params.guild_id),
				targetId: createUserID(params.user_id),
				data: ctx.req.valid('json'),
			});
			return ctx.body(null, 204);
		},
	);
}

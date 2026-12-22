// SPDX-License-Identifier: AGPL-3.0-or-later

import {requireSudoMode} from '@app/api/auth/services/SudoVerificationService';
import {createGuildID, createRoleID, createUserID} from '@app/api/BrandedTypes';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {jsonAssetBodyLimit, RequestBodyLimit} from '@app/api/middleware/RequestBodyLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {SudoModeMiddleware} from '@app/api/middleware/SudoModeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {
	GuildIdParam,
	GuildIdRoleIdParam,
	GuildIdUserIdParam,
	GuildIdUserIdRoleIdParam,
} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {
	GuildBanListResponse,
	GuildBanResponse,
	GuildMemberListResponse,
	GuildMemberResponse,
} from '@fluxer/schema/src/domains/guild/GuildMemberSchemas';
import {
	GuildBanCreateRequest,
	GuildMemberListQuery,
	GuildMemberUpdateRequest,
	GuildTransferOwnershipWithVerificationRequest,
	MyGuildMemberUpdateRequest,
} from '@fluxer/schema/src/domains/guild/GuildRequestSchemas';
import {GuildResponse} from '@fluxer/schema/src/domains/guild/GuildResponseSchemas';

export function GuildMemberController(app: HonoApp) {
	app.get(
		'/guilds/:guild_id/members',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBERS),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('query', GuildMemberListQuery),
		OpenAPI({
			operationId: 'list_guild_members',
			summary: 'List guild members',
			responseSchema: GuildMemberListResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Lists the members of a guild with pagination.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const {limit, after} = ctx.req.valid('query');
			return ctx.json(
				await ctx.get('guildService').members.getMembers({
					userId,
					guildId,
					limit,
					after: after != null ? createUserID(after) : undefined,
				}),
			);
		},
	);
	app.get(
		'/guilds/:guild_id/members/@me',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBERS),
		LoginRequired,
		Validator('param', GuildIdParam),
		OpenAPI({
			operationId: 'get_current_guild_member',
			summary: 'Get current user guild member',
			responseSchema: GuildMemberResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: "Returns the current user's member record in a guild.",
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const requestCache = ctx.get('requestCache');
			return ctx.json(
				await ctx.get('guildService').members.getMember({userId, targetId: userId, guildId, requestCache}),
			);
		},
	);
	app.get(
		'/guilds/:guild_id/members/:user_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBERS),
		LoginRequired,
		Validator('param', GuildIdUserIdParam),
		OpenAPI({
			operationId: 'get_guild_member',
			summary: 'Get guild member by user ID',
			responseSchema: GuildMemberResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Returns a guild member by user ID.',
		}),
		async (ctx) => {
			const {guild_id, user_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const targetId = createUserID(user_id);
			const guildId = createGuildID(guild_id);
			const requestCache = ctx.get('requestCache');
			return ctx.json(await ctx.get('guildService').members.getMember({userId, targetId, guildId, requestCache}));
		},
	);
	app.patch(
		'/guilds/:guild_id/members/@me',
		RequestBodyLimit(jsonAssetBodyLimit({avatar: 1, banner: 1})),
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBER_UPDATE),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('json', MyGuildMemberUpdateRequest),
		OpenAPI({
			operationId: 'update_current_guild_member',
			summary: 'Update current user guild member',
			responseSchema: GuildMemberResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: "Updates the current user's member settings in a guild, such as the nickname.",
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const requestCache = ctx.get('requestCache');
			const data = ctx.req.valid('json');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const result = await ctx
				.get('guildService')
				.members.updateMember({userId, targetId: userId, guildId, data, requestCache}, auditLogReason);
			return ctx.json(result);
		},
	);
	app.patch(
		'/guilds/:guild_id/members/:user_id',
		RequestBodyLimit(jsonAssetBodyLimit({avatar: 1, banner: 1})),
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBER_UPDATE),
		LoginRequired,
		Validator('param', GuildIdUserIdParam),
		Validator('json', GuildMemberUpdateRequest),
		OpenAPI({
			operationId: 'update_guild_member',
			summary: 'Update guild member',
			responseSchema: GuildMemberResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Updates a guild member, such as the nickname, roles or voice state.',
		}),
		async (ctx) => {
			const {guild_id, user_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const targetId = createUserID(user_id);
			const guildId = createGuildID(guild_id);
			const data = ctx.req.valid('json');
			const requestCache = ctx.get('requestCache');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const result = await ctx
				.get('guildService')
				.members.updateMember({userId, targetId, guildId, data, requestCache}, auditLogReason);
			return ctx.json(result);
		},
	);
	app.delete(
		'/guilds/:guild_id/members/:user_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBER_REMOVE),
		LoginRequired,
		Validator('param', GuildIdUserIdParam),
		OpenAPI({
			operationId: 'remove_guild_member',
			summary: 'Remove guild member',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Removes a member from a guild. Requires the KICK_MEMBERS permission.',
		}),
		async (ctx) => {
			const {guild_id, user_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const targetId = createUserID(user_id);
			const guildId = createGuildID(guild_id);
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx.get('guildService').members.removeMember({userId, targetId, guildId}, auditLogReason);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/guilds/:guild_id/transfer-ownership',
		RateLimitMiddleware(RateLimitConfigs.GUILD_UPDATE),
		LoginRequired,
		Validator('param', GuildIdParam),
		SudoModeMiddleware,
		Validator('json', GuildTransferOwnershipWithVerificationRequest),
		OpenAPI({
			operationId: 'transfer_guild_ownership',
			summary: 'Transfer guild ownership',
			responseSchema: GuildResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Transfers guild ownership to another member. Requires guild ownership and sudo mode.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const userId = user.id;
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const body = ctx.req.valid('json');
			await requireSudoMode(ctx, user, body);
			const {new_owner_id} = body;
			const newOwnerId = createUserID(new_owner_id);
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			return ctx.json(
				await ctx.get('guildService').data.ownership.transferOwnership({userId, guildId, newOwnerId}, auditLogReason),
			);
		},
	);
	app.get(
		'/guilds/:guild_id/bans',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBERS),
		LoginRequired,
		Validator('param', GuildIdParam),
		OpenAPI({
			operationId: 'list_guild_bans',
			summary: 'List guild bans',
			responseSchema: GuildBanListResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Lists the bans in a guild. Requires the BAN_MEMBERS permission.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const requestCache = ctx.get('requestCache');
			return ctx.json(await ctx.get('guildService').moderation.listBans({userId, guildId, requestCache}));
		},
	);
	app.get(
		'/guilds/:guild_id/bans/:user_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBERS),
		LoginRequired,
		Validator('param', GuildIdUserIdParam),
		OpenAPI({
			operationId: 'get_guild_ban',
			summary: 'Get guild ban',
			responseSchema: GuildBanResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Returns the ban for a user in a guild. Requires the BAN_MEMBERS permission.',
		}),
		async (ctx) => {
			const {guild_id, user_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const guildId = createGuildID(guild_id);
			const targetId = createUserID(user_id);
			const requestCache = ctx.get('requestCache');
			return ctx.json(await ctx.get('guildService').moderation.getBan({userId, guildId, targetId, requestCache}));
		},
	);
	app.put(
		'/guilds/:guild_id/bans/:user_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBER_REMOVE),
		LoginRequired,
		Validator('param', GuildIdUserIdParam),
		Validator('json', GuildBanCreateRequest),
		OpenAPI({
			operationId: 'ban_guild_member',
			summary: 'Ban guild member',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Bans a user from a guild. Requires the BAN_MEMBERS permission.',
		}),
		async (ctx) => {
			const {guild_id, user_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const targetId = createUserID(user_id);
			const guildId = createGuildID(guild_id);
			const {delete_message_days, delete_message_seconds, reason, ban_duration_seconds} = ctx.req.valid('json');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			const effectiveReason = reason ?? auditLogReason ?? undefined;
			await ctx.get('guildService').moderation.banMember(
				{
					userId,
					guildId,
					targetId,
					deleteMessageDays: delete_message_days,
					deleteMessageSeconds: delete_message_seconds,
					reason: effectiveReason,
					banDurationSeconds: ban_duration_seconds,
				},
				auditLogReason,
			);
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/guilds/:guild_id/bans/:user_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBER_REMOVE),
		LoginRequired,
		Validator('param', GuildIdUserIdParam),
		OpenAPI({
			operationId: 'unban_guild_member',
			summary: 'Unban guild member',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: "Removes a user's ban from a guild. Requires the BAN_MEMBERS permission.",
		}),
		async (ctx) => {
			const {guild_id, user_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const targetId = createUserID(user_id);
			const guildId = createGuildID(guild_id);
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx.get('guildService').moderation.unbanMember({userId, guildId, targetId}, auditLogReason);
			return ctx.body(null, 204);
		},
	);
	app.put(
		'/guilds/:guild_id/members/@me/roles/:role_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBER_SELF_ROLE_UPDATE),
		LoginRequired,
		Validator('param', GuildIdRoleIdParam),
		OpenAPI({
			operationId: 'add_current_guild_member_role',
			summary: 'Add role to current guild member',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description:
				'Adds a self-assignable role to the current member. Fails with MISSING_PERMISSIONS for other roles unless you have MANAGE_ROLES.',
		}),
		async (ctx) => {
			const {guild_id, role_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const guildId = createGuildID(guild_id);
			const roleId = createRoleID(role_id);
			const requestCache = ctx.get('requestCache');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx
				.get('guildService')
				.selfAssignableRoles.addRoleToSelf({userId, guildId, roleId, requestCache}, auditLogReason);
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/guilds/:guild_id/members/@me/roles/:role_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBER_SELF_ROLE_UPDATE),
		LoginRequired,
		Validator('param', GuildIdRoleIdParam),
		OpenAPI({
			operationId: 'remove_current_guild_member_role',
			summary: 'Remove role from current guild member',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description:
				"Removes a self-assignable role from the current member. Removing a role that is in any self-assignable role section always works, also when the member can't use that section anymore. Fails with MISSING_PERMISSIONS for other roles unless you have MANAGE_ROLES.",
		}),
		async (ctx) => {
			const {guild_id, role_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const guildId = createGuildID(guild_id);
			const roleId = createRoleID(role_id);
			const requestCache = ctx.get('requestCache');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx
				.get('guildService')
				.selfAssignableRoles.removeRoleFromSelf({userId, guildId, roleId, requestCache}, auditLogReason);
			return ctx.body(null, 204);
		},
	);
	app.put(
		'/guilds/:guild_id/members/:user_id/roles/:role_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBER_ROLE_ADD),
		LoginRequired,
		Validator('param', GuildIdUserIdRoleIdParam),
		OpenAPI({
			operationId: 'add_guild_member_role',
			summary: 'Add role to guild member',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Adds a role to a guild member. Requires the MANAGE_ROLES permission.',
		}),
		async (ctx) => {
			const {guild_id, user_id, role_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const targetId = createUserID(user_id);
			const guildId = createGuildID(guild_id);
			const roleId = createRoleID(role_id);
			const requestCache = ctx.get('requestCache');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx
				.get('guildService')
				.members.addMemberRole({userId, targetId, guildId, roleId, requestCache}, auditLogReason);
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/guilds/:guild_id/members/:user_id/roles/:role_id',
		RateLimitMiddleware(RateLimitConfigs.GUILD_MEMBER_ROLE_REMOVE),
		LoginRequired,
		Validator('param', GuildIdUserIdRoleIdParam),
		OpenAPI({
			operationId: 'remove_guild_member_role',
			summary: 'Remove role from guild member',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description: 'Removes a role from a guild member. Requires the MANAGE_ROLES permission.',
		}),
		async (ctx) => {
			const {guild_id, user_id, role_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const targetId = createUserID(user_id);
			const guildId = createGuildID(guild_id);
			const roleId = createRoleID(role_id);
			const requestCache = ctx.get('requestCache');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx
				.get('guildService')
				.members.removeMemberRole({userId, targetId, guildId, roleId, requestCache}, auditLogReason);
			return ctx.body(null, 204);
		},
	);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {createGuildID} from '@app/api/BrandedTypes';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {GuildIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {GuildSelfAssignableRoleSectionsUpdateRequest} from '@fluxer/schema/src/domains/guild/GuildRequestSchemas';
import {GuildSelfAssignableRoleSectionListResponse} from '@fluxer/schema/src/domains/guild/GuildResponseSchemas';

export function GuildSelfAssignableRoleController(app: HonoApp) {
	app.put(
		'/guilds/:guild_id/self-assignable-roles',
		RateLimitMiddleware(RateLimitConfigs.GUILD_SELF_ASSIGNABLE_ROLES_UPDATE),
		LoginRequired,
		Validator('param', GuildIdParam),
		Validator('json', GuildSelfAssignableRoleSectionsUpdateRequest),
		OpenAPI({
			operationId: 'update_guild_self_assignable_roles',
			summary: 'Update self-assignable role sections',
			responseSchema: GuildSelfAssignableRoleSectionListResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Guilds'],
			description:
				"Replaces the self-assignable role sections of the guild. Requires the MANAGE_GUILD and MANAGE_ROLES permissions, and either the SELF_ASSIGNABLE_ROLES feature on the guild or the self_assignable_roles experiment for the caller. Any role except @everyone can be in a section. Problems with single roles fail with INVALID_FORM_BODY and one error per role, for example SELF_ASSIGNABLE_ROLE_ABOVE_EDITOR for a role at or above the caller's highest role that the request adds or shows to more members.",
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const guildId = createGuildID(ctx.req.valid('param').guild_id);
			const data = ctx.req.valid('json');
			const requestCache = ctx.get('requestCache');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			return ctx.json(
				await ctx
					.get('guildService')
					.selfAssignableRoles.updateSections({userId, guildId, data, requestCache}, auditLogReason),
			);
		},
	);
}

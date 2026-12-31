// SPDX-License-Identifier: AGPL-3.0-or-later

import {AdminAuditReadActions} from '@app/api/admin/AdminAuditActions';
import {recordAdminRead} from '@app/api/admin/AdminAuditRecorder';
import {mapUserToAdminResponse} from '@app/api/admin/models/UserTypes';
import {createSignInLink} from '@app/api/auth/SignInLinks';
import {createUserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {enforcementActor} from '@app/api/enforcement/EnforcementActor';
import {
	RequireEmailAccountIdentity,
	RequireUsernameAccountIdentity,
} from '@app/api/middleware/AccountIdentityMiddleware';
import {hasAdminACL, requireAdminACL, requireGrantedAdminACLs} from '@app/api/middleware/AdminMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {inputValidationErrorFromZodIssues, Validator} from '@app/api/Validator';
import {EmailDeliveryStates} from '@fluxer/constants/src/AccountConfigConstants';
import {AccountIdentityModes} from '@fluxer/constants/src/AccountIdentityConstants';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {EmailDeliveryOffError} from '@fluxer/errors/src/domains/auth/EmailDeliveryOffError';
import {UsernameSignInOnlyError} from '@fluxer/errors/src/domains/auth/UsernameSignInOnlyError';
import {AccessDeniedError} from '@fluxer/errors/src/domains/core/AccessDeniedError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {ListUserGuildsResponse} from '@fluxer/schema/src/domains/admin/AdminGuildSchemas';
import {SearchUsersResponse} from '@fluxer/schema/src/domains/admin/AdminSchemas';
import {
	AdminAclListResponse,
	AdminPasswordResetLinkResponse,
	AdminSignInLinkResponse,
	AdminUserAclsRequest,
	AdminUserBotStatusRequest,
	AdminUserChangeLogQuery,
	AdminUserClearFieldsRequest,
	AdminUserCreateRequest,
	AdminUserCreateResponse,
	AdminUserCustomStatusClearRequest,
	AdminUserCustomStatusClearResponse,
	AdminUserCustomStatusResponse,
	AdminUserDataPackageListResponse,
	AdminUserDeletionCancelRequest,
	AdminUserDeletionScheduleRequest,
	AdminUserDmChannelListQuery,
	AdminUserDmChannelListResponse,
	AdminUserDobUpdateRequest,
	AdminUserEmailUpdateRequest,
	AdminUserFlagsUpdateRequest,
	AdminUserGuildListQuery,
	AdminUserListQuery,
	AdminUserMessageDeletionRequest,
	AdminUserPremiumFlagsUpdateRequest,
	AdminUserRelationshipCategoryQuery,
	AdminUserRelationshipParam,
	AdminUserRestrictionsRequest,
	AdminUserSystemStatusRequest,
	AdminUsersMeResponse,
	AdminUserTraitsRequest,
	AdminUserUsernameUpdateRequest,
	AdminUserWebAuthnCredentialParam,
	ListAppSessionsQuery,
	ListAppSessionsResponse,
	ListUserChangeLogResponseSchema,
	ListUserRelationshipsResponse,
	ListUserSessionsResponse,
	LookupUserRequest,
	LookupUserResponse,
	RemoveUserRelationshipsResponse,
	TerminateSessionsResponse,
	UserMutationResponse,
	UserRestrictionResponse,
} from '@fluxer/schema/src/domains/admin/AdminUserSchemas';
import {
	AdminUserBanRequest,
	AdminUserFeatureLimitRequest,
	AdminUserWarningRequest,
	AdminUserWarningResponse,
} from '@fluxer/schema/src/domains/admin/EnforcementSchemas';
import {WebAuthnCredentialListResponse} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import {UserIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {HarvestCreationResponseSchema} from '@fluxer/schema/src/domains/user/UserHarvestSchemas';
import {createMiddleware} from 'hono/factory';

const RequireUsernameIdentityOrNoEmailDelivery = createMiddleware<HonoEnv>(async (ctx, next) => {
	const repository = ctx.get('instanceConfigRepository');
	if (
		(await repository.getAccountIdentityMode()) !== AccountIdentityModes.USERNAME &&
		(await repository.getEmailDeliveryState()) === EmailDeliveryStates.ON
	) {
		throw new UsernameSignInOnlyError();
	}
	await next();
});

const RequireEmailDeliveryOn = createMiddleware<HonoEnv>(async (ctx, next) => {
	if ((await ctx.get('instanceConfigRepository').getEmailDeliveryState()) !== EmailDeliveryStates.ON) {
		throw new EmailDeliveryOffError();
	}
	await next();
});

export function UserAdminController(app: HonoApp) {
	app.get(
		'/admin/acls',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.AUTHENTICATE),
		OpenAPI({
			operationId: 'list_admin_acls',
			summary: 'List admin permissions',
			responseSchema: AdminAclListResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Lists every admin permission the admin API recognises. Requires the AUTHENTICATE permission.',
		}),
		async (ctx) => {
			const acls = Object.values(AdminACLs);
			await recordAdminRead(ctx, {
				targetType: 'admin_acl',
				targetId: 0n,
				action: AdminAuditReadActions.LIST_ADMIN_ACLS,
				metadata: {acl_count: acls.length},
			});
			return ctx.json({acls});
		},
	);
	app.get(
		'/admin/users/@me',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.AUTHENTICATE),
		OpenAPI({
			operationId: 'get_current_admin_user',
			summary: 'Get current admin',
			responseSchema: AdminUsersMeResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Returns the authenticated admin with their permissions, roles and metadata. Requires the AUTHENTICATE permission.',
		}),
		async (ctx) => {
			const canReviewRegistrations = hasAdminACL(ctx.get('adminUserAcls'), AdminACLs.REGISTRATION_REVIEW);
			const [user, pendingRegistrations] = await Promise.all([
				mapUserToAdminResponse(
					ctx.get('user'),
					ctx.get('cacheService'),
					ctx.get('authTokenType') === 'admin_api_key' ? ctx.get('adminUserAcls') : undefined,
					ctx.get('requestLocale'),
				),
				canReviewRegistrations ? getInstanceConfigRepository().getPendingRegistrations() : null,
			]);
			return ctx.json({
				user,
				api_keys_enabled: Config.adminAccess.apiKeysEnabled,
				pending_registration_count: pendingRegistrations?.length ?? null,
			});
		},
	);
	app.get(
		'/admin/users',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_LOOKUP),
		Validator('query', AdminUserListQuery),
		OpenAPI({
			operationId: 'list_admin_users',
			summary: 'List users',
			responseSchema: SearchUsersResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Lists and searches users by one selector. Requires the USER_LOOKUP permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserAcls = ctx.get('adminUserAcls');
			const query = ctx.req.valid('query');
			let userIds: Array<string> | undefined;
			if (query.user_id !== undefined) {
				userIds = Array.isArray(query.user_id) ? query.user_id : [query.user_id];
			}
			if (userIds || query.resolve !== undefined) {
				if (!userIds && query.resolve?.includes('@')) {
					requireGrantedAdminACLs(adminUserAcls, [AdminACLs.USER_VIEW_EMAIL]);
				}
				const parsed = LookupUserRequest.safeParse(userIds ? {user_ids: userIds} : {query: query.resolve});
				if (!parsed.success) {
					throw inputValidationErrorFromZodIssues(parsed.error.issues);
				}
				const {users} = await adminService.userService.lookupService.lookupUser(
					parsed.data,
					adminUserAcls,
					ctx.get('requestLocale'),
				);
				await recordAdminRead(ctx, {
					targetType: 'user',
					targetId: 0n,
					action: AdminAuditReadActions.SEARCH_USERS,
					metadata: {
						selector: userIds ? 'user_id' : 'resolve',
						user_id: userIds?.length === 1 ? userIds[0] : undefined,
						user_id_count: userIds?.length,
						result_count: users.length,
						total: users.length,
					},
				});
				return ctx.json({users, total: users.length});
			}
			let selector: 'email' | 'last_active_ip' | 'acl' | 'search' = 'search';
			if (query.email?.trim()) {
				selector = 'email';
			} else if (query.last_active_ip?.trim()) {
				selector = 'last_active_ip';
			} else if (query.acl !== undefined) {
				selector = 'acl';
			}
			if (selector === 'email') {
				requireGrantedAdminACLs(adminUserAcls, [AdminACLs.USER_VIEW_EMAIL]);
			} else if (selector === 'last_active_ip') {
				requireGrantedAdminACLs(adminUserAcls, [AdminACLs.USER_VIEW_IP]);
			}
			const response = await adminService.searchService.searchUsers(
				{
					query: query.q,
					email: query.email,
					last_active_ip: query.last_active_ip,
					acl: selector === 'acl' ? query.acl : undefined,
					limit: query.limit,
					offset: query.offset,
					sortOrder: query.sort_order,
				},
				adminUserAcls,
				ctx.get('requestLocale'),
			);
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: 0n,
				action: AdminAuditReadActions.SEARCH_USERS,
				metadata: {
					selector,
					has_query: selector === 'search' && query.q?.trim() ? true : undefined,
					acl: selector === 'acl' ? query.acl : undefined,
					limit: selector === 'email' ? undefined : query.limit,
					offset: selector === 'email' ? undefined : query.offset,
					result_count: response.users.length,
					total: response.total,
				},
			});
			return ctx.json(response);
		},
	);
	app.post(
		'/admin/users',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.WILDCARD),
		Validator('json', AdminUserCreateRequest),
		OpenAPI({
			operationId: 'create_admin_user',
			summary: 'Create user',
			responseSchema: AdminUserCreateResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Creates an account and returns a one-time password reset link for it. Requires the * permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			return ctx.json(
				await adminService.userService.creationService.createUser(
					ctx.req.valid('json'),
					ctx.get('adminUserId'),
					ctx.get('auditLogReason'),
					ctx.get('adminUserAcls'),
				),
			);
		},
	);
	app.get(
		'/admin/users/:user_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_LOOKUP),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'get_admin_user',
			summary: 'Get user',
			responseSchema: LookupUserResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Returns the detailed profile of a user. Requires the USER_LOOKUP permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			const response = await adminService.userService.lookupService.lookupUser(
				{user_ids: [userId]},
				adminUserAcls,
				ctx.get('requestLocale'),
			);
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: userId,
				action: AdminAuditReadActions.GET_USER,
				metadata: {found: response.users.length > 0},
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/admin/users/:user_id/guilds',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_LIST_GUILDS),
		Validator('param', UserIdParam),
		Validator('query', AdminUserGuildListQuery),
		OpenAPI({
			operationId: 'list_admin_user_guilds',
			summary: 'List user communities',
			responseSchema: ListUserGuildsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Lists the guilds a user is a member of. Requires the USER_LIST_GUILDS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const {user_id: userId} = ctx.req.valid('param');
			const query = ctx.req.valid('query');
			const response = await adminService.guildServiceAggregate.lookupService.listUserGuilds({
				user_id: userId,
				...query,
			});
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: userId,
				action: AdminAuditReadActions.LIST_USER_GUILDS,
				metadata: {
					before_guild_id: query.before,
					after_guild_id: query.after,
					limit: query.limit,
					with_counts: query.with_counts,
					guild_count: response.guilds.length,
				},
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/admin/users/:user_id/dm-channels',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_LIST_DM_CHANNELS),
		Validator('param', UserIdParam),
		Validator('query', AdminUserDmChannelListQuery),
		OpenAPI({
			operationId: 'list_admin_user_dm_channels',
			summary: 'List user direct message channels',
			responseSchema: AdminUserDmChannelListResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists the direct message or group direct message channels of a user. Requires the USER_LIST_DM_CHANNELS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const {user_id: userId} = ctx.req.valid('param');
			const {type, ...pagination} = ctx.req.valid('query');
			if (type === 'group_dm') {
				const response = await adminService.userService.listUserGroupDmChannels({user_id: userId});
				await recordAdminRead(ctx, {
					targetType: 'user',
					targetId: userId,
					action: AdminAuditReadActions.LIST_USER_DM_CHANNELS,
					metadata: {type, channel_count: response.channels.length},
				});
				return ctx.json(response);
			}
			const response = await adminService.userService.listUserDmChannels({user_id: userId, ...pagination});
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: userId,
				action: AdminAuditReadActions.LIST_USER_DM_CHANNELS,
				metadata: {
					type,
					before_channel_id: pagination.before,
					after_channel_id: pagination.after,
					limit: pagination.limit,
					channel_count: response.channels.length,
				},
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/admin/users/:user_id/change-log',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_VIEW_CONTACT_LOG),
		Validator('param', UserIdParam),
		Validator('query', AdminUserChangeLogQuery),
		OpenAPI({
			operationId: 'list_admin_user_change_log',
			summary: 'List user contact change log',
			responseSchema: ListUserChangeLogResponseSchema,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Lists the identity and contact changes of a user. Requires the USER_VIEW_CONTACT_LOG permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			const query = ctx.req.valid('query');
			const response = await adminService.userService.listUserChangeLog({user_id: userId, ...query}, adminUserAcls);
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: userId,
				action: AdminAuditReadActions.LIST_USER_CHANGE_LOG,
				metadata: {
					limit: query.limit,
					has_page_token: query.page_token === undefined ? undefined : true,
					entry_count: response.entries.length,
				},
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/admin/users/:user_id/relationships',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_LIST_RELATIONSHIPS),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'list_admin_user_relationships',
			summary: 'List user relationships',
			responseSchema: ListUserRelationshipsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists the friends, friend requests and blocked users of a user. Requires the USER_LIST_RELATIONSHIPS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const {user_id: userId} = ctx.req.valid('param');
			const response = await adminService.relationshipService.listRelationships({user_id: userId});
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: userId,
				action: AdminAuditReadActions.LIST_USER_RELATIONSHIPS,
				metadata: {
					friend_count: response.friends.length,
					incoming_request_count: response.incoming_requests.length,
					outgoing_request_count: response.outgoing_requests.length,
					blocked_count: response.blocked.length,
				},
			});
			return ctx.json(response);
		},
	);
	app.delete(
		'/admin/users/:user_id/relationships',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_REMOVE_RELATIONSHIP),
		Validator('param', UserIdParam),
		Validator('query', AdminUserRelationshipCategoryQuery),
		OpenAPI({
			operationId: 'clear_admin_user_relationships',
			summary: 'Clear user relationships',
			responseSchema: RemoveUserRelationshipsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Removes every relationship of one type for a user. Requires the USER_REMOVE_RELATIONSHIP permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {user_id: userId} = ctx.req.valid('param');
			const {category} = ctx.req.valid('query');
			return ctx.json(
				await adminService.relationshipService.removeRelationshipsByCategory(
					{user_id: userId, category},
					adminUserId,
					auditLogReason,
				),
			);
		},
	);
	app.delete(
		'/admin/users/:user_id/relationships/:target_user_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_REMOVE_RELATIONSHIP),
		Validator('param', AdminUserRelationshipParam),
		Validator('query', AdminUserRelationshipCategoryQuery),
		OpenAPI({
			operationId: 'remove_admin_user_relationship',
			summary: 'Remove user relationship',
			responseSchema: null,
			statusCode: 204,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Removes a single relationship of a user. Requires the USER_REMOVE_RELATIONSHIP permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {user_id: userId, target_user_id: targetUserId} = ctx.req.valid('param');
			const {category} = ctx.req.valid('query');
			await adminService.relationshipService.removeRelationship(
				{user_id: userId, target_user_id: targetUserId, category},
				adminUserId,
				auditLogReason,
			);
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/admin/users/:user_id/sessions',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_LIST_SESSIONS),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'list_admin_user_sessions',
			summary: 'List user sessions',
			responseSchema: ListUserSessionsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Lists the active sessions of a user. Requires the USER_LIST_SESSIONS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.securityService.listUserSessions(
					userId,
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
	app.get(
		'/admin/app-sessions',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_LIST_SESSIONS),
		Validator('query', ListAppSessionsQuery),
		OpenAPI({
			operationId: 'list_admin_app_sessions',
			summary: 'List native app sessions by platform and release channel',
			responseSchema: ListAppSessionsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists active native app sessions for a platform and release channel. Requires the USER_LIST_SESSIONS permission.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			const result = await ctx.get('adminService').userService.securityService.listAppSessions(query);
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: 0n,
				action: AdminAuditReadActions.LIST_APP_SESSIONS,
				metadata: {
					platform: query.platform,
					release_channel: query.release_channel,
					has_cursor: query.after !== undefined,
					result_count: result.sessions.length,
				},
			});
			return ctx.json(result);
		},
	);
	app.delete(
		'/admin/users/:user_id/sessions',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_FLAGS),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'terminate_admin_user_sessions',
			summary: 'Terminate user sessions',
			responseSchema: TerminateSessionsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Signs a user out of every session. Requires the USER_UPDATE_FLAGS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.securityService.terminateSessions(
					{user_id: userId},
					adminUserId,
					auditLogReason,
				),
			);
		},
	);
	app.get(
		'/admin/users/:user_id/webauthn-credentials',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_MFA),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'list_admin_user_webauthn_credentials',
			summary: 'List user WebAuthn credentials',
			responseSchema: WebAuthnCredentialListResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Lists the WebAuthn credentials registered for a user. Requires the USER_UPDATE_MFA permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.securityService.listWebAuthnCredentials(
					{user_id: userId},
					adminUserId,
					auditLogReason,
				),
			);
		},
	);
	app.delete(
		'/admin/users/:user_id/webauthn-credentials/:credential_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_MFA),
		Validator('param', AdminUserWebAuthnCredentialParam),
		OpenAPI({
			operationId: 'delete_admin_user_webauthn_credential',
			summary: 'Delete user WebAuthn credential',
			responseSchema: null,
			statusCode: 204,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Deletes a WebAuthn credential from a user account. Requires the USER_UPDATE_MFA permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {user_id: userId, credential_id: credentialId} = ctx.req.valid('param');
			await adminService.userService.securityService.deleteWebAuthnCredential(
				{user_id: userId, credential_id: credentialId},
				adminUserId,
				auditLogReason,
				ctx.get('adminUserAcls'),
			);
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/admin/users/:user_id/mfa',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_MFA),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'disable_admin_user_mfa',
			summary: 'Disable user MFA',
			responseSchema: null,
			statusCode: 204,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Turns off two-factor authentication for a user. Requires the USER_UPDATE_MFA permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {user_id: userId} = ctx.req.valid('param');
			await adminService.userService.securityService.disableMfa(
				{user_id: userId},
				adminUserId,
				auditLogReason,
				ctx.get('adminUserAcls'),
			);
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/admin/users/:user_id/profile-fields',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_PROFILE),
		Validator('param', UserIdParam),
		Validator('json', AdminUserClearFieldsRequest),
		OpenAPI({
			operationId: 'clear_admin_user_profile_fields',
			summary: 'Clear user profile fields',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Clears profile fields of a user, such as the bio or avatar. Requires the USER_UPDATE_PROFILE permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.userService.profileService.clearUserFields(
						createUserID(userId),
						ctx.req.valid('json'),
						enforcementActor(ctx),
					),
			);
		},
	);
	app.get(
		'/admin/users/:user_id/custom-status',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_LOOKUP),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'get_admin_user_custom_status',
			summary: 'Get user custom status',
			responseSchema: AdminUserCustomStatusResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Returns the current custom status of a user. Requires the USER_LOOKUP permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			const response = await ctx.get('adminService').userService.profileService.getCustomStatus(createUserID(userId));
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: userId,
				action: AdminAuditReadActions.GET_USER_CUSTOM_STATUS,
				metadata: {has_custom_status: response.custom_status !== null, expired: response.expired},
			});
			return ctx.json(response);
		},
	);
	app.delete(
		'/admin/users/:user_id/custom-status',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_PROFILE),
		Validator('param', UserIdParam),
		Validator('json', AdminUserCustomStatusClearRequest),
		OpenAPI({
			operationId: 'clear_admin_user_custom_status',
			summary: 'Clear user custom status',
			responseSchema: AdminUserCustomStatusClearResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Clears the custom status of a user. Requires the USER_UPDATE_PROFILE permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.userService.profileService.clearCustomStatus(
						createUserID(userId),
						ctx.req.valid('json'),
						enforcementActor(ctx),
						ctx.get('userService').accountService.settingsService,
					),
			);
		},
	);
	app.put(
		'/admin/users/:user_id/bot-status',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_BOT_STATUS),
		Validator('param', UserIdParam),
		Validator('json', AdminUserBotStatusRequest),
		OpenAPI({
			operationId: 'set_admin_user_bot_status',
			summary: 'Set user bot status',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Marks or unmarks a user account as a bot. Requires the USER_UPDATE_BOT_STATUS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.profileService.setUserBotStatus(
					{user_id: userId, ...ctx.req.valid('json')},
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
	app.put(
		'/admin/users/:user_id/system-status',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_BOT_STATUS),
		Validator('param', UserIdParam),
		Validator('json', AdminUserSystemStatusRequest),
		OpenAPI({
			operationId: 'set_admin_user_system_status',
			summary: 'Set user system status',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Marks or unmarks a user account as a system account. Requires the USER_UPDATE_BOT_STATUS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.profileService.setUserSystemStatus(
					{user_id: userId, ...ctx.req.valid('json')},
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
	app.patch(
		'/admin/users/:user_id/username',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_USERNAME),
		Validator('param', UserIdParam),
		Validator('json', AdminUserUsernameUpdateRequest),
		OpenAPI({
			operationId: 'update_admin_user_username',
			summary: 'Change user username',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Changes the username of a user. Requires the USER_UPDATE_USERNAME permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.profileService.changeUsername(
					{user_id: userId, ...ctx.req.valid('json')},
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
	app.patch(
		'/admin/users/:user_id/email',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_EMAIL),
		RequireEmailAccountIdentity,
		Validator('param', UserIdParam),
		Validator('json', AdminUserEmailUpdateRequest),
		OpenAPI({
			operationId: 'update_admin_user_email',
			summary: 'Change user email',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Changes the email address of a user. Requires the USER_UPDATE_EMAIL permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.profileService.changeEmail(
					{user_id: userId, ...ctx.req.valid('json')},
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
	app.put(
		'/admin/users/:user_id/email-verification',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_EMAIL),
		RequireEmailAccountIdentity,
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'verify_admin_user_email',
			summary: 'Verify user email',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Marks the email address of a user as verified. Requires the USER_UPDATE_EMAIL permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.profileService.verifyUserEmail(
					{user_id: userId},
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
	app.delete(
		'/admin/users/:user_id/email-bounce',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_EMAIL_BOUNCE),
		RequireEmailAccountIdentity,
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'clear_admin_user_email_bounce',
			summary: 'Clear user email bounce',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Clears the bounce recorded for the email address of a user without marking the address as verified. Requires the USER_UPDATE_EMAIL_BOUNCE permission and an audit log reason.',
		}),
		async (ctx) => {
			const auditLogReason = ctx.get('auditLogReason');
			if (!auditLogReason) {
				throw InputValidationError.fromCode(
					'X-Audit-Log-Reason',
					ValidationErrorCodes.ENFORCEMENT_INTERNAL_NOTE_REQUIRED,
				);
			}
			return ctx.json(
				await ctx.get('adminService').userService.profileService.clearUserEmailBounce({
					userId: createUserID(ctx.req.valid('param').user_id),
					adminUserId: ctx.get('adminUserId'),
					auditLogReason,
					acls: ctx.get('adminUserAcls'),
				}),
			);
		},
	);
	app.post(
		'/admin/users/:user_id/verification-email',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_EMAIL),
		RequireEmailAccountIdentity,
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'resend_admin_user_verification_email',
			summary: 'Resend user verification email',
			responseSchema: null,
			statusCode: 204,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Sends the account verification email to a user again. Requires the USER_UPDATE_EMAIL permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {user_id: userId} = ctx.req.valid('param');
			await adminService.userService.securityService.resendVerificationEmail(
				{user_id: userId},
				adminUserId,
				auditLogReason,
			);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/admin/users/:user_id/password-reset',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_EMAIL),
		RequireEmailAccountIdentity,
		RequireEmailDeliveryOn,
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'send_admin_user_password_reset',
			summary: 'Send user password reset',
			responseSchema: null,
			statusCode: 204,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Sends a password reset email to a user. Requires the USER_UPDATE_EMAIL permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {user_id: userId} = ctx.req.valid('param');
			await adminService.userService.securityService.sendPasswordReset(
				{user_id: userId},
				adminUserId,
				auditLogReason,
				ctx.get('adminUserAcls'),
			);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/admin/users/:user_id/data-packages',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_EMAIL),
		RequireEmailAccountIdentity,
		RequireEmailDeliveryOn,
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'send_admin_user_data_package',
			summary: 'Send user data package',
			responseSchema: HarvestCreationResponseSchema,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Builds the same data package a user can request in the app and emails the download link to the email address on the account. Refused while an earlier package for the user is still being built. Requires the USER_UPDATE_EMAIL permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.userService.securityService.sendDataPackage(
						createUserID(userId),
						ctx.get('adminUserId'),
						ctx.get('auditLogReason'),
					),
				200,
			);
		},
	);
	app.get(
		'/admin/users/:user_id/data-packages',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_LOOKUP),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'list_admin_user_data_packages',
			summary: 'List user data packages',
			responseSchema: AdminUserDataPackageListResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists the five most recent data packages of a user, whether the user or staff asked for them. Requires the USER_LOOKUP permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			const response = await ctx.get('adminService').userService.securityService.listDataPackages(createUserID(userId));
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: userId,
				action: AdminAuditReadActions.LIST_USER_DATA_PACKAGES,
				metadata: {result_count: response.data_packages.length},
			});
			return ctx.json(response, 200);
		},
	);
	app.post(
		'/admin/users/:user_id/password-reset-link',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_CREATE_PASSWORD_RESET_LINK),
		RequireUsernameIdentityOrNoEmailDelivery,
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'create_admin_user_password_reset_link',
			summary: 'Create user password reset link',
			responseSchema: AdminPasswordResetLinkResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Creates a one-time password reset link for a user. Requires the USER_CREATE_PASSWORD_RESET_LINK permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.securityService.createPasswordResetLink(
					{user_id: userId},
					adminUserId,
					auditLogReason,
					ctx.get('adminUserAcls'),
				),
			);
		},
	);
	app.post(
		'/admin/users/:user_id/sign-in-link',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.WILDCARD),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'create_admin_user_sign_in_link',
			summary: 'Create admin sign-in link',
			responseSchema: AdminSignInLinkResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Creates a one-time sign-in link for an account that holds the * permission. Only served on the operator socket.',
		}),
		async (ctx) => {
			if (ctx.get('authTokenType') !== 'operator') {
				throw new AccessDeniedError();
			}
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await createSignInLink(ctx.get('apiContext'), ctx.get('adminService').auditService, {
					userId: createUserID(userId),
					adminUserId: ctx.get('adminUserId'),
					auditLogReason: ctx.get('auditLogReason'),
				}),
			);
		},
	);
	app.delete(
		'/admin/users/:user_id/recovery-kit',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_DELETE_RECOVERY_KIT),
		RequireUsernameAccountIdentity,
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'revoke_admin_user_recovery_kit',
			summary: 'Revoke user recovery kit',
			responseSchema: null,
			statusCode: 204,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Deletes the recovery kit of a user. Requires the USER_DELETE_RECOVERY_KIT permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const {user_id: userId} = ctx.req.valid('param');
			await adminService.userService.securityService.revokeRecoveryKit(
				{user_id: userId},
				ctx.get('adminUserId'),
				ctx.get('auditLogReason'),
				ctx.get('adminUserAcls'),
			);
			return ctx.body(null, 204);
		},
	);
	app.put(
		'/admin/users/:user_id/ban',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_TEMP_BAN),
		Validator('param', UserIdParam),
		Validator('json', AdminUserBanRequest),
		OpenAPI({
			operationId: 'ban_admin_user',
			summary: 'Suspend user',
			responseSchema: UserRestrictionResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Suspends a user and records the enforcement decision. Requires the USER_TEMP_BAN permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.banService.tempBanUser(createUserID(userId), ctx.req.valid('json'), enforcementActor(ctx)),
			);
		},
	);
	app.delete(
		'/admin/users/:user_id/ban',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_TEMP_BAN),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'unban_admin_user',
			summary: 'Lift a suspension without a decision',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Lifts a suspension that no enforcement decision owns. Requires the USER_TEMP_BAN permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(await ctx.get('adminService').banService.unbanUser(createUserID(userId), enforcementActor(ctx)));
		},
	);
	app.post(
		'/admin/users/:user_id/warnings',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_FLAGS),
		Validator('param', UserIdParam),
		Validator('json', AdminUserWarningRequest),
		OpenAPI({
			operationId: 'warn_admin_user',
			summary: 'Warn user',
			responseSchema: AdminUserWarningResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Records a warning decision and notifies the user. Requires the USER_UPDATE_FLAGS permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.banService.warnUser(createUserID(userId), ctx.req.valid('json'), enforcementActor(ctx)),
			);
		},
	);
	app.put(
		'/admin/users/:user_id/feature-limits',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_FLAGS),
		Validator('param', UserIdParam),
		Validator('json', AdminUserFeatureLimitRequest),
		OpenAPI({
			operationId: 'limit_admin_user_features',
			summary: 'Limit user features',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Limits one feature for a user through an enforcement decision. Requires the USER_UPDATE_FLAGS permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.banService.limitFeatures(createUserID(userId), ctx.req.valid('json'), enforcementActor(ctx)),
			);
		},
	);
	app.put(
		'/admin/users/:user_id/deletion',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_DELETE),
		Validator('param', UserIdParam),
		Validator('json', AdminUserDeletionScheduleRequest),
		OpenAPI({
			operationId: 'schedule_admin_user_deletion',
			summary: 'Schedule user deletion',
			responseSchema: UserRestrictionResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Closes an account and schedules its deletion. Requires the USER_DELETE permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.userService.deletionService.scheduleAccountDeletion(
						createUserID(userId),
						ctx.req.valid('json'),
						enforcementActor(ctx),
					),
			);
		},
	);
	app.delete(
		'/admin/users/:user_id/deletion',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_DELETE),
		Validator('param', UserIdParam),
		Validator('json', AdminUserDeletionCancelRequest),
		OpenAPI({
			operationId: 'cancel_admin_user_deletion',
			summary: 'Cancel user deletion',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Cancels a scheduled account deletion that no enforcement decision owns. Requires the USER_DELETE permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.userService.deletionService.cancelAccountDeletion(
						createUserID(userId),
						ctx.req.valid('json'),
						enforcementActor(ctx),
					),
			);
		},
	);
	app.post(
		'/admin/users/:user_id/message-deletion',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.MESSAGE_SHRED),
		Validator('param', UserIdParam),
		Validator('json', AdminUserMessageDeletionRequest),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.restrictionService.scheduleMessageDeletion(createUserID(userId), ctx.req.valid('json'), {
						adminUserId: ctx.get('adminUserId'),
						auditLogReason: ctx.get('auditLogReason'),
						acls: ctx.get('adminUserAcls'),
					}),
			);
		},
	);
	app.patch(
		'/admin/users/:user_id/restrictions',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_FLAGS),
		Validator('param', UserIdParam),
		Validator('json', AdminUserRestrictionsRequest),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.restrictionService.updateRestrictions(createUserID(userId), ctx.req.valid('json'), {
						adminUserId: ctx.get('adminUserId'),
						auditLogReason: ctx.get('auditLogReason'),
						acls: ctx.get('adminUserAcls'),
					}),
			);
		},
	);
	app.delete(
		'/admin/users/:user_id/message-deletion',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_CANCEL_BULK_MESSAGE_DELETION),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'cancel_admin_user_message_deletion',
			summary: 'Cancel bulk message deletion',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Cancels a scheduled bulk message deletion for a user. Requires the USER_CANCEL_BULK_MESSAGE_DELETION permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.cancelBulkMessageDeletion(
					{user_id: userId},
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
	app.put(
		'/admin/users/:user_id/acls',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.ACL_SET_USER),
		Validator('param', UserIdParam),
		Validator('json', AdminUserAclsRequest),
		OpenAPI({
			operationId: 'set_admin_user_acls',
			summary: 'Set user admin permissions',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Replaces the admin permissions granted to a user. Requires the ACL_SET_USER permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.securityService.setUserAcls(
					{user_id: userId, ...ctx.req.valid('json')},
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
	app.put(
		'/admin/users/:user_id/traits',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_TRAITS),
		Validator('param', UserIdParam),
		Validator('json', AdminUserTraitsRequest),
		OpenAPI({
			operationId: 'set_admin_user_traits',
			summary: 'Set user traits',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Sets the traits of a user. Requires the USER_UPDATE_TRAITS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			const {traits} = ctx.req.valid('json');
			return ctx.json(
				await adminService.userService.securityService.setUserTraits(
					{user_id: userId, traits: [...new Set(traits.map((trait) => trait.toLowerCase()))]},
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
	app.patch(
		'/admin/users/:user_id/flags',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_FLAGS),
		Validator('param', UserIdParam),
		Validator('json', AdminUserFlagsUpdateRequest),
		OpenAPI({
			operationId: 'update_admin_user_flags',
			summary: 'Update user flags',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Adds or removes flags on a user. Requires the USER_UPDATE_FLAGS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const body = ctx.req.valid('json');
			const userId = createUserID(ctx.req.valid('param').user_id);
			const addFlags = body.add_flags.map((flag) => BigInt(flag));
			const removeFlags = body.remove_flags.map((flag) => BigInt(flag));
			return ctx.json(
				await adminService.userService.securityService.updateUserFlags({
					userId,
					data: {addFlags, removeFlags},
					adminUserId,
					auditLogReason,
					acls: adminUserAcls,
				}),
			);
		},
	);
	app.patch(
		'/admin/users/:user_id/premium-flags',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_FLAGS),
		Validator('param', UserIdParam),
		Validator('json', AdminUserPremiumFlagsUpdateRequest),
		OpenAPI({
			operationId: 'update_admin_user_premium_flags',
			summary: 'Update user premium flags',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Adds or removes premium flags on a user. Requires the USER_UPDATE_FLAGS permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const body = ctx.req.valid('json');
			const userId = createUserID(ctx.req.valid('param').user_id);
			return ctx.json(
				await adminService.userService.securityService.updatePremiumFlags({
					userId,
					data: {addFlags: body.add_flags, removeFlags: body.remove_flags},
					adminUserId,
					auditLogReason,
					acls: adminUserAcls,
				}),
			);
		},
	);
	app.delete(
		'/admin/users/:user_id/premium',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_FLAGS),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'remove_admin_user_premium',
			summary: 'Remove user premium',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Ends the premium of a user right away. Requires the USER_UPDATE_FLAGS permission.',
		}),
		async (ctx) => {
			const auditLogReason = ctx.get('auditLogReason');
			if (!auditLogReason) {
				throw InputValidationError.fromCode(
					'X-Audit-Log-Reason',
					ValidationErrorCodes.ENFORCEMENT_INTERNAL_NOTE_REQUIRED,
				);
			}
			return ctx.json(
				await ctx.get('adminService').userService.securityService.removePremium({
					userId: createUserID(ctx.req.valid('param').user_id),
					adminUserId: ctx.get('adminUserId'),
					auditLogReason,
					acls: ctx.get('adminUserAcls'),
				}),
			);
		},
	);
	app.patch(
		'/admin/users/:user_id/date-of-birth',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_UPDATE_DOB),
		Validator('param', UserIdParam),
		Validator('json', AdminUserDobUpdateRequest),
		OpenAPI({
			operationId: 'update_admin_user_date_of_birth',
			summary: 'Change user date of birth',
			responseSchema: UserMutationResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Changes the date of birth of a user. Requires the USER_UPDATE_DOB permission.',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await adminService.userService.profileService.changeDob(
					{user_id: userId, ...ctx.req.valid('json')},
					adminUserId,
					auditLogReason,
					adminUserAcls,
				),
			);
		},
	);
}

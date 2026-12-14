// SPDX-License-Identifier: AGPL-3.0-or-later

import {deleteRecoveryKit} from '@app/api/auth/AuthRecoveryKit';
import * as AuthSession from '@app/api/auth/AuthSession';
import {revokeAppGrants} from '@app/api/auth/AuthSessionRevocation';
import {userHasMfa} from '@app/api/auth/services/SudoMethods';
import {requireSudoMode} from '@app/api/auth/services/SudoVerificationService';
import {createGuildID, createUserID} from '@app/api/BrandedTypes';
import {viewerFromCtx} from '@app/api/experiment/ChannelThreadsGate';
import {emitAdminAction} from '@app/api/infrastructure/events/DomainEvents';
import {
	RequireEmailAccountIdentity,
	RequireEmailCodesAvailable,
	RequireUsernameAccountIdentity,
} from '@app/api/middleware/AccountIdentityMiddleware';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {LocalAuthMiddleware} from '@app/api/middleware/LocalAuthMiddleware';
import {requireOAuth2ScopeForBearer} from '@app/api/middleware/OAuth2ScopeMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {jsonAssetBodyLimit, RequestBodyLimit} from '@app/api/middleware/RequestBodyLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {
	assertCredentialsNotSsoManaged,
	assertUsernameNotSsoManaged,
	SsoManagedCredentialsMiddleware,
} from '@app/api/middleware/SsoManagedCredentialsMiddleware';
import {SudoModeMiddleware} from '@app/api/middleware/SudoModeMiddleware';
import {deletePremiumSources} from '@app/api/premium/PremiumSources';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {classifyWebPushOrigin} from '@app/api/user/services/WebPushOriginReplacement';
import {gateChannelOverrideFlags, mapUserGuildSettingsForViewer} from '@app/api/user/UserGuildSettingsThreadView';
import {isSsoUserWithoutPassword} from '@app/api/user/UserHelpers';
import {dispatchUserUpdate, mapUserSettingsToResponse, mapUserToPrivateResponse} from '@app/api/user/UserMappers';
import {CHANNEL_THREADS_CLIENT_FEATURE} from '@app/api/utils/featureUtils';
import {requireRequestClientIp} from '@app/api/utils/RequestClientIp';
import {Validator} from '@app/api/Validator';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingAccessError} from '@fluxer/errors/src/domains/core/MissingAccessError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import {SudoVerificationSchema} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import {
	GuildIdParam,
	SuccessResponse,
	TargetIdParam,
	UserIdParam,
} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {
	ProfileBadgePreviewRequest,
	ProfileBadgePreviewResponse,
} from '@fluxer/schema/src/domains/user/ProfileBadgeSchemas';
import {
	BulkDeleteSelfMessagesRequest,
	DeviceIdParam,
	EmailChangeApplyRequest,
	EmailChangeBouncedRequestNewRequest,
	EmailChangeBouncedVerifyNewRequest,
	EmailChangeRequestNewRequest,
	EmailChangeTicketRequest,
	EmailChangeVerifyNewRequest,
	EmailChangeVerifyOriginalRequest,
	EmptyBodyRequest,
	PasswordChangeCompleteRequest,
	PasswordChangeTicketRequest,
	PasswordChangeVerifyRequest,
	PreloadMessagesRequest,
	PushRotateRequest,
	PushSubscribeRequest,
	RegisterMobileDeviceRequest,
	SubscriptionIdParam,
	UnregisterMobileDeviceRequest,
	UserAccountDeleteRequest,
	UserGuildSettingsUpdateRequest,
	UserNoteUpdateRequest,
	UserPasswordUpdateRequest,
	UserProfileQueryRequest,
	UserSettingsUpdateRequest,
	UserTagCheckQueryRequest,
	UserUpdateWithVerificationRequest,
	VoiceActivitySharingUpdateRequest,
} from '@fluxer/schema/src/domains/user/UserRequestSchemas';
import {
	EmailChangeRequestNewResponse,
	EmailChangeStartResponse,
	EmailChangeVerifyOriginalResponse,
	EmailTokenResponse,
	MobileDevicesListResponse,
	PasswordChangeCompleteResponse,
	PasswordChangeStartResponse,
	PasswordChangeVerifyResponse,
	PreloadMessagesResponse,
	PushSubscribeResponse,
	PushSubscriptionsListResponse,
	RegisterMobileDeviceResponse,
	UserAccountDeleteResponse,
	UserGuildSettingsResponse,
	UserNoteResponse,
	UserNotesRecordResponse,
	UserPartialResponse,
	UserPasswordUpdateResponse,
	UserPrivateResponse,
	UserProfileFullResponse,
	UserSettingsResponse,
	UserTagCheckResponse,
	UserUpdateResponse,
} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {uint8ArrayToBase64} from 'uint8array-extras';

const GUILD_SETTINGS_BODY_LIMIT = 4 * 1024 * 1024;

export function UserAccountController(app: HonoApp) {
	app.get(
		'/users/@me',
		RateLimitMiddleware(RateLimitConfigs.USER_SETTINGS_GET),
		requireOAuth2ScopeForBearer('identify'),
		LoginRequired,
		OpenAPI({
			operationId: 'get_current_user',
			summary: 'Get current user profile',
			responseSchema: UserPrivateResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Returns the profile and account details of the current user.',
		}),
		async (ctx) => {
			const userAccountRequestService = ctx.get('userAccountRequestService');
			return ctx.json(
				await userAccountRequestService.getCurrentUserResponse({
					authTokenType: ctx.get('authTokenType'),
					oauthBearerScopes: ctx.get('oauthBearerScopes'),
					user: ctx.get('user'),
				}),
			);
		},
	);
	app.patch(
		'/users/@me',
		RequestBodyLimit(jsonAssetBodyLimit({avatar: 1, banner: 1})),
		RateLimitMiddleware(RateLimitConfigs.USER_UPDATE_SELF),
		LoginRequired,
		DefaultUserOnly,
		SudoModeMiddleware,
		Validator('json', UserUpdateWithVerificationRequest),
		OpenAPI({
			operationId: 'update_current_user',
			summary: 'Update current user profile',
			responseSchema: UserUpdateResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Updates the current user's profile and account details.",
		}),
		async (ctx) => {
			const userAccountRequestService = ctx.get('userAccountRequestService');
			const user = ctx.get('user');
			const rawBody: UserUpdateWithVerificationRequest = ctx.req.valid('json');
			if (rawBody.new_password !== undefined || rawBody.email_token !== undefined) {
				await assertCredentialsNotSsoManaged(ctx.get('ssoService'), user);
			}
			await assertUsernameNotSsoManaged(ctx.get('ssoService'), user, rawBody);
			return ctx.json(
				await userAccountRequestService.updateCurrentUser({
					ctx,
					user,
					body: rawBody,
					authSession: ctx.get('authSession'),
				}),
			);
		},
	);
	app.post(
		'/users/@me/email-change/start',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_START),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		RequireEmailCodesAvailable,
		Validator('json', EmptyBodyRequest),
		OpenAPI({
			operationId: 'start_email_change',
			summary: 'Start email change',
			responseSchema: EmailChangeStartResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Starts an email change and returns a ticket for the next steps.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const result = await ctx.get('emailChangeService').start(user);
			return ctx.json(result);
		},
	);
	app.post(
		'/users/@me/email-change/resend-original',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_RESEND_ORIGINAL),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		RequireEmailCodesAvailable,
		Validator('json', EmailChangeTicketRequest),
		OpenAPI({
			operationId: 'resend_original_email_confirmation',
			summary: 'Resend original email confirmation',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Resends the confirmation code to the current email address.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await ctx.get('emailChangeService').resendOriginal(user, body.ticket);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/users/@me/email-change/verify-original',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_VERIFY_ORIGINAL),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', EmailChangeVerifyOriginalRequest),
		OpenAPI({
			operationId: 'verify_original_email_address',
			summary: 'Verify original email address',
			responseSchema: EmailChangeVerifyOriginalResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Verifies the current email address with the code sent to it.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			const result = await ctx.get('emailChangeService').verifyOriginal(user, body.ticket, body.code);
			return ctx.json(result);
		},
	);
	app.post(
		'/users/@me/email-change/request-new',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_REQUEST_NEW),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', EmailChangeRequestNewRequest),
		OpenAPI({
			operationId: 'request_new_email_address',
			summary: 'Request new email address',
			responseSchema: EmailChangeRequestNewResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Sends a confirmation code to the new email address.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			const result = await ctx
				.get('emailChangeService')
				.requestNewEmail(
					user,
					body.ticket,
					body.new_email,
					body.original_proof,
					requireRequestClientIp(ctx),
					body.new_password,
				);
			return ctx.json(result);
		},
	);
	app.post(
		'/users/@me/email-change/resend-new',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_RESEND_NEW),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', EmailChangeTicketRequest),
		OpenAPI({
			operationId: 'resend_new_email_confirmation',
			summary: 'Resend new email confirmation',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Resends the confirmation code to the new email address.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await ctx.get('emailChangeService').resendNew(user, body.ticket, requireRequestClientIp(ctx));
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/users/@me/email-change/verify-new',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_VERIFY_NEW),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', EmailChangeVerifyNewRequest),
		OpenAPI({
			operationId: 'verify_new_email_address',
			summary: 'Verify new email address',
			responseSchema: EmailTokenResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Verifies the new email address and returns an email token.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			const emailToken = await ctx
				.get('emailChangeService')
				.verifyNew(user, body.ticket, body.code, body.original_proof);
			return ctx.json({email_token: emailToken});
		},
	);
	app.post(
		'/users/@me/email-change/apply',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_APPLY),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		SudoModeMiddleware,
		Validator('json', EmailChangeApplyRequest),
		OpenAPI({
			operationId: 'apply_email_change',
			summary: 'Apply a verified email change',
			responseSchema: UserPrivateResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Applies a verified email change to the current user. Requires sudo mode.',
		}),
		async (ctx) => {
			const userAccountRequestService = ctx.get('userAccountRequestService');
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			return ctx.json(
				await userAccountRequestService.applyEmailChange({
					ctx,
					user,
					body,
					authSession: ctx.get('authSession'),
				}),
			);
		},
	);
	app.post(
		'/users/@me/email-change/bounced/request-new',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_BOUNCED_REQUEST_NEW),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', EmailChangeBouncedRequestNewRequest),
		OpenAPI({
			operationId: 'request_bounced_email_replacement',
			summary: 'Request replacement email for bounced address',
			responseSchema: EmailChangeRequestNewResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Sends a verification code to a replacement for a bounced email address.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			const result = await ctx
				.get('emailChangeService')
				.requestBouncedNewEmail(user, body.new_email, requireRequestClientIp(ctx));
			return ctx.json(result);
		},
	);
	app.post(
		'/users/@me/email-change/bounced/resend-new',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_BOUNCED_RESEND_NEW),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', EmailChangeTicketRequest),
		OpenAPI({
			operationId: 'resend_bounced_email_replacement_code',
			summary: 'Resend replacement email code',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Resends the verification code to the replacement email address.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await ctx.get('emailChangeService').resendBouncedNew(user, body.ticket, requireRequestClientIp(ctx));
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/users/@me/email-change/bounced/verify-new',
		RateLimitMiddleware(RateLimitConfigs.USER_EMAIL_CHANGE_BOUNCED_VERIFY_NEW),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', EmailChangeBouncedVerifyNewRequest),
		OpenAPI({
			operationId: 'verify_bounced_email_replacement',
			summary: 'Verify replacement email for bounced address',
			responseSchema: UserPrivateResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Verifies the replacement email address and updates the account email.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			const updatedUser = await ctx.get('emailChangeService').verifyBouncedNew(user, body.ticket, body.code);
			await ctx.get('contactChangeLogService').recordDiff({
				oldUser: user,
				newUser: updatedUser,
				reason: 'user_requested',
				actorUserId: user.id,
			});
			await dispatchUserUpdate(ctx.get('gatewayService'), updatedUser);
			return ctx.json(mapUserToPrivateResponse(updatedUser));
		},
	);
	app.post(
		'/users/@me/password-change/start',
		RateLimitMiddleware(RateLimitConfigs.USER_PASSWORD_CHANGE_START),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', EmptyBodyRequest),
		OpenAPI({
			operationId: 'start_password_change',
			summary: 'Start password change',
			responseSchema: PasswordChangeStartResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Starts a password change and emails a verification code.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const result = await ctx.get('passwordChangeService').start(user);
			return ctx.json(result);
		},
	);
	app.post(
		'/users/@me/password-change/resend',
		RateLimitMiddleware(RateLimitConfigs.USER_PASSWORD_CHANGE_RESEND),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', PasswordChangeTicketRequest),
		OpenAPI({
			operationId: 'resend_password_change_code',
			summary: 'Resend password change verification code',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Resends the verification code for a password change.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await ctx.get('passwordChangeService').resend(user, body.ticket);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/users/@me/password-change/verify',
		RateLimitMiddleware(RateLimitConfigs.USER_PASSWORD_CHANGE_VERIFY),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		Validator('json', PasswordChangeVerifyRequest),
		OpenAPI({
			operationId: 'verify_password_change_code',
			summary: 'Verify password change code',
			responseSchema: PasswordChangeVerifyResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Verifies the password change code and returns a proof token.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			const result = await ctx.get('passwordChangeService').verify(user, body.ticket, body.code);
			return ctx.json(result);
		},
	);
	app.post(
		'/users/@me/password-change/complete',
		RateLimitMiddleware(RateLimitConfigs.USER_PASSWORD_CHANGE_COMPLETE),
		LoginRequired,
		DefaultUserOnly,
		RequireEmailAccountIdentity,
		SsoManagedCredentialsMiddleware,
		SudoModeMiddleware,
		Validator('json', PasswordChangeCompleteRequest),
		OpenAPI({
			operationId: 'complete_password_change',
			summary: 'Complete password change',
			responseSchema: PasswordChangeCompleteResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Sets the new password after email verification and returns a new session token.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			if (userHasMfa(user)) await requireSudoMode(ctx, user, body);
			await ctx.get('passwordChangeService').complete(user, body.ticket, body.verification_proof, body.new_password);
			const apiContext = ctx.get('apiContext');
			const authSession = ctx.get('authSession');
			await ctx.get('userRepository').deleteAllPasswordResetTokens(user.id);
			await revokeAppGrants(user.id);
			const replacement = await AuthSession.replaceCurrentAuthSession(apiContext, {
				user,
				currentAuthSession: authSession,
				request: ctx.req.raw,
			});
			return ctx.json({
				token: replacement.token,
				auth_session_id_hash: replacement.newAuthSessionIdHash,
			});
		},
	);
	app.post(
		'/users/@me/password',
		RateLimitMiddleware(RateLimitConfigs.USER_PASSWORD_UPDATE),
		LocalAuthMiddleware,
		LoginRequired,
		DefaultUserOnly,
		RequireUsernameAccountIdentity,
		SudoModeMiddleware,
		Validator('json', UserPasswordUpdateRequest),
		OpenAPI({
			operationId: 'update_current_user_password',
			summary: 'Change password',
			responseSchema: UserPasswordUpdateResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Changes the password on instances that use username sign-in. Requires sudo mode.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			if (isSsoUserWithoutPassword(user)) {
				throw InputValidationError.fromCode('new_password', ValidationErrorCodes.PASSWORD_NOT_SET);
			}
			await requireSudoMode(ctx, user, body, {issueSudoToken: false});
			const updatedUser = await ctx.get('passwordChangeService').setPassword(user, body.new_password);
			await ctx.get('userRepository').deleteAllPasswordResetTokens(user.id);
			await deleteRecoveryKit(user.id);
			await revokeAppGrants(user.id);
			const replacement = await AuthSession.replaceCurrentAuthSession(ctx.get('apiContext'), {
				user: updatedUser,
				currentAuthSession: ctx.get('authSession'),
				request: ctx.req.raw,
			});
			return ctx.json({
				token: replacement.token,
				auth_session_id_hash: replacement.newAuthSessionIdHash,
			});
		},
	);
	app.get(
		'/users/check-tag',
		RateLimitMiddleware(RateLimitConfigs.USER_CHECK_TAG),
		LoginRequired,
		Validator('query', UserTagCheckQueryRequest),
		OpenAPI({
			operationId: 'check_username_tag_availability',
			summary: 'Check username tag availability',
			responseSchema: UserTagCheckResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Checks whether a username and tag combination is available.',
		}),
		async (ctx) => {
			const {username, discriminator} = ctx.req.valid('query');
			const currentUser = ctx.get('user');
			const userAccountRequestService = ctx.get('userAccountRequestService');
			if (!userAccountRequestService.checkTagAvailability({currentUser, username, discriminator})) {
				return ctx.json({taken: false});
			}
			const taken = await ctx
				.get('userService')
				.accountService.lookupService.checkUsernameDiscriminatorAvailability({username, discriminator, currentUser});
			return ctx.json({taken});
		},
	);
	app.get(
		'/users/:user_id',
		RateLimitMiddleware(RateLimitConfigs.USER_GET),
		LoginRequired,
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'get_user_by_id',
			summary: 'Get user by ID',
			responseSchema: UserPartialResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Returns the public details of a user.',
		}),
		async (ctx) => {
			const userId = createUserID(ctx.req.valid('param').user_id);
			const user = await ctx.get('userService').accountService.lookupService.findUnique(userId);
			if (!user) {
				throw new UnknownUserError();
			}
			const userResponse = await ctx.get('userCacheService').getUserPartialResponse(userId, ctx.get('requestCache'));
			return ctx.json(userResponse);
		},
	);
	app.get(
		'/users/:target_id/profile',
		RateLimitMiddleware(RateLimitConfigs.USER_GET_PROFILE),
		LoginRequired,
		Validator('param', TargetIdParam),
		Validator('query', UserProfileQueryRequest),
		OpenAPI({
			operationId: 'get_user_profile',
			summary: 'Get user profile',
			responseSchema: UserProfileFullResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Returns the profile of a user, optionally with mutual friends and guilds.',
		}),
		async (ctx) => {
			const {target_id} = ctx.req.valid('param');
			const {guild_id, with_mutual_friends, with_mutual_guilds} = ctx.req.valid('query');
			const currentUser = ctx.get('user');
			const targetUserId = createUserID(target_id);
			const userAccountRequestService = ctx.get('userAccountRequestService');
			return ctx.json(
				await userAccountRequestService.getUserProfile({
					currentUserId: currentUser.id,
					targetUserId,
					guildId: guild_id ?? undefined,
					withMutualFriends: with_mutual_friends,
					withMutualGuilds: with_mutual_guilds,
					requestCache: ctx.get('requestCache'),
					requestLocale: ctx.get('requestLocale'),
					viewerTimeZone: currentUser.timezone,
				}),
			);
		},
	);
	app.post(
		'/users/@me/profile-badges/preview',
		RateLimitMiddleware(RateLimitConfigs.USER_GET_PROFILE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', ProfileBadgePreviewRequest),
		OpenAPI({
			operationId: 'preview_profile_badges',
			summary: 'Preview profile badges',
			responseSchema: ProfileBadgePreviewResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Previews the current user's profile badges with the given settings without saving them.",
		}),
		async (ctx) => {
			return ctx.json(
				await ctx.get('userAccountRequestService').previewProfileBadges({
					user: ctx.get('user'),
					settings: ctx.req.valid('json'),
					requestLocale: ctx.get('requestLocale'),
				}),
			);
		},
	);
	app.get(
		'/users/@me/settings',
		RateLimitMiddleware(RateLimitConfigs.USER_SETTINGS_GET),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'get_current_user_settings',
			summary: 'Get current user settings',
			responseSchema: UserSettingsResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Returns the settings of the current user.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const settings = await ctx.get('userService').accountService.settingsService.findSettings(userId);
			return ctx.json(mapUserSettingsToResponse({settings}));
		},
	);
	app.patch(
		'/users/@me/settings',
		RateLimitMiddleware(RateLimitConfigs.USER_SETTINGS_UPDATE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', UserSettingsUpdateRequest),
		OpenAPI({
			operationId: 'update_current_user_settings',
			summary: 'Update current user settings',
			responseSchema: UserSettingsResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Updates the settings of the current user.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const updatedSettings = await ctx.get('userService').accountService.settingsService.updateSettings({
				userId: user.id,
				data: ctx.req.valid('json'),
				ageUser: user,
				flags: user.flags,
			});
			return ctx.json(mapUserSettingsToResponse({settings: updatedSettings}));
		},
	);
	app.put(
		'/users/@me/settings/voice-activity-sharing',
		RateLimitMiddleware(RateLimitConfigs.USER_SETTINGS_UPDATE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', VoiceActivitySharingUpdateRequest),
		OpenAPI({
			operationId: 'update_voice_activity_sharing_default',
			summary: 'Update voice activity sharing default and apply to all friends',
			responseSchema: UserPrivateResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Sets the default voice activity sharing and applies it to all friends.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const updatedUser = await ctx
				.get('userService')
				.accountService.settingsService.updateVoiceActivitySharingDefault({
					userId,
					shareVoiceActivity: ctx.req.valid('json').share_voice_activity,
					requestCache: ctx.get('requestCache'),
				});
			return ctx.json(mapUserToPrivateResponse(updatedUser));
		},
	);
	app.get(
		'/users/@me/notes',
		RateLimitMiddleware(RateLimitConfigs.USER_NOTES_READ),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'list_current_user_notes',
			summary: 'List current user notes',
			responseSchema: UserNotesRecordResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Lists the private notes the current user has written about other users.',
		}),
		async (ctx) => {
			const notes = await ctx.get('userService').accountService.notesService.getUserNotes(ctx.get('user').id);
			return ctx.json(notes);
		},
	);
	app.get(
		'/users/@me/notes/:target_id',
		RateLimitMiddleware(RateLimitConfigs.USER_NOTES_READ),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', TargetIdParam),
		OpenAPI({
			operationId: 'get_note_on_user',
			summary: 'Get note on user',
			responseSchema: UserNoteResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Returns the current user's private note on a user.",
		}),
		async (ctx) => {
			const note = await ctx.get('userService').accountService.notesService.getUserNote({
				userId: ctx.get('user').id,
				targetId: createUserID(ctx.req.valid('param').target_id),
			});
			if (!note) {
				throw new UnknownUserError();
			}
			return ctx.json(note);
		},
	);
	app.put(
		'/users/@me/notes/:target_id',
		RateLimitMiddleware(RateLimitConfigs.USER_NOTES_WRITE),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', TargetIdParam),
		Validator('json', UserNoteUpdateRequest),
		OpenAPI({
			operationId: 'set_note_on_user',
			summary: 'Set note on user',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Sets or clears the current user's private note on a user.",
		}),
		async (ctx) => {
			const {target_id} = ctx.req.valid('param');
			const {note} = ctx.req.valid('json');
			await ctx.get('userService').accountService.notesService.setUserNote({
				userId: ctx.get('user').id,
				targetId: createUserID(target_id),
				note: note ?? null,
			});
			return ctx.body(null, 204);
		},
	);
	app.patch(
		'/users/@me/guilds/@me/settings',
		RequestBodyLimit(GUILD_SETTINGS_BODY_LIMIT),
		RateLimitMiddleware(RateLimitConfigs.USER_GUILD_SETTINGS_UPDATE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', UserGuildSettingsUpdateRequest, {pre: gateChannelOverrideFlags}),
		OpenAPI({
			operationId: 'update_dm_notification_settings',
			summary: 'Update DM notification settings',
			responseSchema: UserGuildSettingsResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Updates notification settings for direct messages and group DMs.',
		}),
		async (ctx) => {
			const settings = await ctx.get('userService').accountService.settingsService.updateGuildSettings({
				userId: ctx.get('user').id,
				guildId: null,
				data: ctx.req.valid('json'),
			});
			return ctx.json(await mapUserGuildSettingsForViewer(settings, viewerFromCtx(ctx)));
		},
	);
	app.patch(
		'/users/@me/guilds/:guild_id/settings',
		RequestBodyLimit(GUILD_SETTINGS_BODY_LIMIT),
		RateLimitMiddleware(RateLimitConfigs.USER_GUILD_SETTINGS_UPDATE),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', GuildIdParam),
		Validator('json', UserGuildSettingsUpdateRequest, {pre: gateChannelOverrideFlags}),
		OpenAPI({
			operationId: 'update_guild_settings_for_user',
			summary: 'Update guild settings for user',
			responseSchema: UserGuildSettingsResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Updates the current user's settings for a guild, such as notifications.",
		}),
		async (ctx) => {
			const {guild_id} = ctx.req.valid('param');
			const viewer = viewerFromCtx(ctx);
			const settings = await ctx.get('userService').accountService.settingsService.updateGuildSettings({
				userId: ctx.get('user').id,
				guildId: createGuildID(guild_id),
				data: ctx.req.valid('json'),
				viewer,
			});
			return ctx.json(await mapUserGuildSettingsForViewer(settings, viewer));
		},
	);
	app.post(
		'/users/@me/disable',
		RateLimitMiddleware(RateLimitConfigs.USER_ACCOUNT_DISABLE),
		LoginRequired,
		DefaultUserOnly,
		SudoModeMiddleware,
		Validator('json', SudoVerificationSchema),
		OpenAPI({
			operationId: 'disable_current_user_account',
			summary: 'Disable current user account',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Disables the current user's account until the next sign-in. Requires sudo mode.",
		}),
		async (ctx) => {
			const userService = ctx.get('userService');
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await requireSudoMode(ctx, user, body, {
				issueSudoToken: false,
			});
			await userService.accountService.lifecycleService.selfDisable(user.id);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/users/@me/delete',
		RateLimitMiddleware(RateLimitConfigs.USER_ACCOUNT_DELETE),
		LoginRequired,
		DefaultUserOnly,
		SudoModeMiddleware,
		Validator('json', UserAccountDeleteRequest),
		OpenAPI({
			operationId: 'delete_current_user_account',
			summary: 'Delete current user account',
			responseSchema: UserAccountDeleteResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Schedules the current user's account for deletion. Requires sudo mode.",
		}),
		async (ctx) => {
			const userService = ctx.get('userService');
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await requireSudoMode(ctx, user, body);
			const pendingDeletionAt = await userService.accountService.lifecycleService.selfDelete(user.id, {
				immediate: body.immediate === true,
				deleteMessages: body.delete_messages === true,
			});
			return ctx.json({pending_deletion_at: pendingDeletionAt.toISOString()}, 200);
		},
	);
	app.post(
		'/users/@me/push/subscribe',
		RateLimitMiddleware(RateLimitConfigs.USER_PUSH_SUBSCRIBE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', PushSubscribeRequest),
		OpenAPI({
			operationId: 'subscribe_to_push_notifications',
			summary: 'Subscribe to push notifications',
			responseSchema: PushSubscribeResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Registers a Web Push subscription for the current user.',
		}),
		async (ctx) => {
			const {endpoint, keys, user_agent, installed_app} = ctx.req.valid('json');
			const authSession = ctx.get('authSession');
			const subscription = await ctx.get('userService').contentService.registerPushSubscription({
				userId: ctx.get('user').id,
				authSessionIdHash: authSession ? uint8ArrayToBase64(authSession.sessionIdHash, {urlSafe: true}) : null,
				endpoint,
				keys,
				userAgent: user_agent,
				originKind: classifyWebPushOrigin(ctx.req.header('origin')),
				installedApp: installed_app,
				threadChannels: ctx.get('clientFeatures').has(CHANNEL_THREADS_CLIENT_FEATURE),
			});
			return ctx.json({subscription_id: subscription.subscriptionId});
		},
	);
	app.post(
		'/users/@me/push/rotate',
		RateLimitMiddleware(RateLimitConfigs.USER_PUSH_SUBSCRIBE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', PushRotateRequest),
		OpenAPI({
			operationId: 'rotate_push_subscription',
			summary: 'Rotate a push notification subscription',
			responseSchema: PushSubscribeResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Replaces a Web Push subscription whose endpoint the browser has rotated.',
		}),
		async (ctx) => {
			const {old_endpoint, endpoint, keys, user_agent, installed_app} = ctx.req.valid('json');
			const authSession = ctx.get('authSession');
			const subscription = await ctx.get('userService').contentService.rotatePushSubscription({
				userId: ctx.get('user').id,
				authSessionIdHash: authSession ? uint8ArrayToBase64(authSession.sessionIdHash, {urlSafe: true}) : null,
				oldEndpoint: old_endpoint,
				endpoint,
				keys,
				userAgent: user_agent,
				originKind: classifyWebPushOrigin(ctx.req.header('origin')),
				installedApp: installed_app,
				threadChannels: ctx.get('clientFeatures').has(CHANNEL_THREADS_CLIENT_FEATURE),
			});
			return ctx.json({subscription_id: subscription.subscriptionId});
		},
	);
	app.get(
		'/users/@me/push/subscriptions',
		RateLimitMiddleware(RateLimitConfigs.USER_PUSH_LIST),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'list_push_subscriptions',
			summary: 'List push subscriptions',
			responseSchema: PushSubscriptionsListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Lists the Web Push subscriptions of the current user.',
		}),
		async (ctx) => {
			const subscriptions = await ctx.get('userService').contentService.listPushSubscriptions(ctx.get('user').id);
			return ctx.json({
				subscriptions: subscriptions.map((sub) => ({
					subscription_id: sub.subscriptionId,
					user_agent: sub.userAgent,
				})),
			});
		},
	);
	app.delete(
		'/users/@me/push/subscriptions/:subscription_id',
		RateLimitMiddleware(RateLimitConfigs.USER_PUSH_UNSUBSCRIBE),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', SubscriptionIdParam),
		OpenAPI({
			operationId: 'unsubscribe_from_push_notifications',
			summary: 'Unsubscribe from push notifications',
			responseSchema: SuccessResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Removes a Web Push subscription from the current user.',
		}),
		async (ctx) => {
			const {subscription_id} = ctx.req.valid('param');
			await ctx.get('userService').contentService.deletePushSubscription(ctx.get('user').id, subscription_id);
			return ctx.json({success: true});
		},
	);
	app.post(
		'/users/@me/mobile-devices',
		RateLimitMiddleware(RateLimitConfigs.USER_PUSH_SUBSCRIBE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', RegisterMobileDeviceRequest),
		OpenAPI({
			operationId: 'register_mobile_push_device',
			summary: 'Register mobile push device',
			responseSchema: RegisterMobileDeviceResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Registers a mobile device for push notifications.',
		}),
		async (ctx) => {
			const authSession = ctx.get('authSession');
			const device = ctx.req.valid('json');
			const subscription = await ctx.get('userService').contentService.registerMobileDevice({
				userId: ctx.get('user').id,
				authSessionIdHash: authSession ? uint8ArrayToBase64(authSession.sessionIdHash, {urlSafe: true}) : null,
				device,
				threadChannels: ctx.get('clientFeatures').has(CHANNEL_THREADS_CLIENT_FEATURE),
			});
			return ctx.json({device_id: subscription.subscriptionId});
		},
	);
	app.get(
		'/users/@me/mobile-devices',
		RateLimitMiddleware(RateLimitConfigs.USER_PUSH_LIST),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'list_mobile_push_devices',
			summary: 'List mobile push devices',
			responseSchema: MobileDevicesListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Lists the mobile push devices registered for the current user.',
		}),
		async (ctx) => {
			const devices = await ctx.get('userService').contentService.listMobileDevices(ctx.get('user').id);
			return ctx.json({
				devices: devices.map((device) => ({
					device_id: device.subscriptionId,
					platform: device.platform,
					app_id: device.appId,
					provider_environment: device.providerEnvironment,
					user_agent: device.userAgent,
				})),
			});
		},
	);
	app.delete(
		'/users/@me/mobile-devices/:device_id',
		RateLimitMiddleware(RateLimitConfigs.USER_PUSH_UNSUBSCRIBE),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', DeviceIdParam),
		OpenAPI({
			operationId: 'delete_mobile_push_device',
			summary: 'Delete mobile push device',
			responseSchema: SuccessResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Deletes a registered mobile push device by its ID.',
		}),
		async (ctx) => {
			const {device_id} = ctx.req.valid('param');
			await ctx.get('userService').contentService.deleteMobileDevice(ctx.get('user').id, device_id);
			return ctx.json({success: true});
		},
	);
	app.post(
		'/users/@me/mobile-devices/unregister',
		RateLimitMiddleware(RateLimitConfigs.USER_PUSH_UNSUBSCRIBE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', UnregisterMobileDeviceRequest),
		OpenAPI({
			operationId: 'unregister_mobile_push_device',
			summary: 'Unregister mobile push device',
			responseSchema: SuccessResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Deletes a registered mobile push device by its platform token.',
		}),
		async (ctx) => {
			await ctx.get('userService').contentService.unregisterMobileDevice({
				userId: ctx.get('user').id,
				device: ctx.req.valid('json'),
			});
			return ctx.json({success: true});
		},
	);
	app.post(
		'/users/@me/preload-messages',
		RateLimitMiddleware(RateLimitConfigs.USER_PRELOAD_MESSAGES),
		LoginRequired,
		Validator('json', PreloadMessagesRequest),
		OpenAPI({
			operationId: 'preload_messages_for_channels',
			summary: 'Preload messages for channels',
			responseSchema: PreloadMessagesResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Returns recent messages for several channels at once.',
		}),
		async (ctx) => {
			const userAccountRequestService = ctx.get('userAccountRequestService');
			return ctx.json(
				await userAccountRequestService.preloadMessages({
					viewer: viewerFromCtx(ctx),
					userId: ctx.get('user').id,
					channels: ctx.req.valid('json').channels,
					requestCache: ctx.get('requestCache'),
				}),
			);
		},
	);
	app.post(
		'/users/@me/channels/messages/preload',
		RateLimitMiddleware(RateLimitConfigs.USER_PRELOAD_MESSAGES),
		LoginRequired,
		Validator('json', PreloadMessagesRequest),
		OpenAPI({
			operationId: 'preload_messages_for_channels_alt',
			summary: 'Preload messages for channels (alternative)',
			responseSchema: PreloadMessagesResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Returns recent messages for several channels at once through the alternative path.',
		}),
		async (ctx) => {
			const userAccountRequestService = ctx.get('userAccountRequestService');
			return ctx.json(
				await userAccountRequestService.preloadMessages({
					viewer: viewerFromCtx(ctx),
					userId: ctx.get('user').id,
					channels: ctx.req.valid('json').channels,
					requestCache: ctx.get('requestCache'),
				}),
			);
		},
	);
	app.post(
		'/users/@me/messages/delete',
		RateLimitMiddleware(RateLimitConfigs.USER_BULK_MESSAGE_DELETE),
		LoginRequired,
		DefaultUserOnly,
		SudoModeMiddleware,
		Validator('json', SudoVerificationSchema),
		OpenAPI({
			operationId: 'request_bulk_message_deletion',
			summary: 'Request bulk message deletion',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Requests deletion of all messages sent by the current user. Requires sudo mode.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await requireSudoMode(ctx, user, body);
			await ctx.get('userService').contentService.requestBulkMessageDeletion({userId: user.id});
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/users/@me/messages/delete',
		RateLimitMiddleware(RateLimitConfigs.USER_BULK_MESSAGE_DELETE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'cancel_bulk_message_deletion',
			summary: 'Cancel bulk message deletion',
			responseSchema: SuccessResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Cancels a pending bulk message deletion.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			await ctx.get('userService').contentService.cancelBulkMessageDeletion(user.id);
			return ctx.json({success: true});
		},
	);
	app.post(
		'/users/@me/messages/bulk-delete-mine',
		RateLimitMiddleware(RateLimitConfigs.USER_BULK_DELETE_MY_MESSAGES_FILTERED),
		LoginRequired,
		DefaultUserOnly,
		SudoModeMiddleware,
		Validator('json', BulkDeleteSelfMessagesRequest),
		OpenAPI({
			operationId: 'bulk_delete_my_messages',
			summary: 'Delete my messages with optional filters',
			responseSchema: null,
			statusCode: 202,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: "Deletes the current user's messages, optionally filtered by date and context. Requires sudo mode.",
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await requireSudoMode(ctx, user, body);
			await ctx.get('userService').contentService.bulkDeleteSelfMessagesImmediate({
				userId: user.id,
				filter: {
					scope: body.scope,
					include_dms: body.include_dms,
					include_dms_closed: body.include_dms_closed,
					include_group_dms: body.include_group_dms,
					include_guilds: body.include_guilds,
					guild_filter_mode: body.guild_filter_mode,
					excluded_guild_ids: body.excluded_guild_ids,
					included_guild_ids: body.included_guild_ids,
					start_date: body.start_date ?? null,
					end_date: body.end_date ?? null,
				},
			});
			return ctx.body(null, 202);
		},
	);
	app.post(
		'/users/@me/terms-acceptance',
		RateLimitMiddleware(RateLimitConfigs.USER_UPDATE_SELF),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', EmptyBodyRequest),
		OpenAPI({
			operationId: 'accept_updated_terms',
			summary: 'Accept updated terms of service',
			responseSchema: UserPrivateResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Records that the current user accepted the current terms of service.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const now = new Date();
			const updatedUser = await ctx.get('userRepository').patchUpsert(user.id, {
				terms_agreed_at: now,
				privacy_agreed_at: now,
			});
			await dispatchUserUpdate(ctx.get('gatewayService'), updatedUser);
			return ctx.json(mapUserToPrivateResponse(updatedUser));
		},
	);
	app.post(
		'/users/@me/premium/reset',
		RateLimitMiddleware(RateLimitConfigs.USER_UPDATE_SELF),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'reset_current_user_premium_state',
			summary: 'Reset current user premium state',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
			description: 'Clears premium status from the current user. Staff only.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			if (!(user.flags & UserFlags.STAFF)) {
				throw new MissingAccessError();
			}
			await deletePremiumSources(user.id);
			await ctx.get('userService').accountService.resetCurrentUserPremiumState(user);
			emitAdminAction(user.id, user.id, 'reset_premium_state');
			return ctx.body(null, 204);
		},
	);
}

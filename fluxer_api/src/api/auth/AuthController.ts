// SPDX-License-Identifier: AGPL-3.0-or-later

import {revokeAdminAccess, revokeAdminAccessAfterLogout} from '@app/api/admin/AdminAccessRevocation';
import {addressLookupCaptchaSteps, budgetEnvFor} from '@app/api/auth/AccountBudgets';
import {normalizeEmailKey} from '@app/api/auth/AccountCodes';
import * as AuthEmail from '@app/api/auth/AuthEmail';
import * as AuthLogin from '@app/api/auth/AuthLogin';
import * as AuthMfa from '@app/api/auth/AuthMfa';
import * as AuthPassword from '@app/api/auth/AuthPassword';
import {
	assertAccountCreationPastSetup,
	instantAccountsAvailable,
	isInstantAccountRequest,
} from '@app/api/auth/AuthRegistration';
import * as AuthSession from '@app/api/auth/AuthSession';
import {redeemSignInLink} from '@app/api/auth/SignInLinks';
import {requireSudoMode} from '@app/api/auth/services/SudoVerificationService';
import {usesUsernameSignIn} from '@app/api/instance/AccountIdentityModeCache';
import {
	onUsernameInstance,
	RequireEmailAccountIdentity,
	RequireUsernameAccountIdentity,
	RequireUsernameLookup,
} from '@app/api/middleware/AccountIdentityMiddleware';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {CaptchaMiddleware, EscalatingCaptchaMiddleware} from '@app/api/middleware/CaptchaMiddleware';
import {LocalAuthMiddleware, MfaTicketAuthMiddleware} from '@app/api/middleware/LocalAuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {SudoModeMiddleware} from '@app/api/middleware/SudoModeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {scheduleAbandonedOnLastLogout} from '@app/api/user/AccountCleanup';
import {tierContextFrom} from '@app/api/user/AccountTier';
import {isJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {requireRequestClientIp} from '@app/api/utils/RequestClientIp';
import {requireRequestJsonBody} from '@app/api/utils/RequestJsonBody';
import {Validator} from '@app/api/Validator';
import {
	AuthLoginResponse,
	AuthorizeIpRequest,
	AuthRegisterResponse,
	AuthSessionsResponse,
	AuthTokenWithUserIdResponse,
	EmailRevertRequest,
	ForgotPasswordRequest,
	HandoffCancelRequest,
	HandoffCodeParam,
	HandoffCompleteRequest,
	HandoffCompleteResponse,
	HandoffInfoResponse,
	HandoffInitiateRequest,
	HandoffInitiateResponse,
	HandoffStatusRequest,
	HandoffStatusResponse,
	IpAuthorizationPollQuery,
	IpAuthorizationPollResponse,
	LoginRequest,
	LogoutAuthSessionsWithVerificationRequest,
	MfaTicketRequest,
	MfaTotpRequest,
	RecoverAccountRequest,
	RecoverAccountResponse,
	RegisterRequest,
	ResetPasswordRequest,
	ResetPasswordTokenParam,
	SignInLinkRequest,
	SsoCompleteRequest,
	SsoCompleteResponse,
	SsoStartRequest,
	SsoStartResponse,
	SsoStatusResponse,
	UsernameAvailabilityQuery,
	UsernameAvailabilityResponse,
	UsernameInstanceLoginRequest,
	UsernameInstanceRegisterRequest,
	UsernameSuggestionsRequest,
	UsernameSuggestionsResponse,
	ValidateResetPasswordTokenResponse,
	VerifyEmailRequest,
	WebAuthnAuthenticateRequest,
	WebAuthnAuthenticationOptionsResponse,
	WebAuthnMfaRequest,
} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import {WebAuthnRpIdQuery} from '@fluxer/schema/src/domains/auth/WebAuthnSchemas';
import type {Context} from 'hono';

function optionalString(value: unknown): string | null {
	return typeof value === 'string' && value.length > 0 ? value : null;
}

async function registrationCaptchaSteps(ctx: Context<HonoEnv>): Promise<number> {
	const body = await requireRequestJsonBody(ctx.req);
	const fields = isJsonRecord(body) ? body : {};
	const data = {email: optionalString(fields.email), password: optionalString(fields.password)};
	const clientIp = requireRequestClientIp(ctx);
	if (isInstantAccountRequest(data, {usernameMode: usesUsernameSignIn()})) {
		const registrationUrlCode = optionalString(fields.registration_url_code);
		if (!(await instantAccountsAvailable(ctx.get('instanceConfigRepository'), registrationUrlCode))) return 0;
		if (optionalString(fields.setup_token) === null) {
			await assertAccountCreationPastSetup(ctx.get('apiContext'), ctx.get('instanceConfigRepository'), clientIp);
		}
		return await ctx.get('authRequestService').instantAccountChallengeSteps(ctx.req.raw, clientIp, registrationUrlCode);
	}
	if (!data.email || usesUsernameSignIn()) return 0;
	const lookupSteps = await addressLookupCaptchaSteps(budgetEnvFor(ctx.get('apiContext').services, ctx.req.raw), {
		clientIp,
		emailKey: normalizeEmailKey(data.email),
		requester: 'unknown',
	});
	return lookupSteps ?? 0;
}

export function AuthController(app: HonoApp) {
	app.get(
		'/auth/sso/status',
		RateLimitMiddleware(RateLimitConfigs.AUTH_SSO_START),
		OpenAPI({
			operationId: 'get_sso_status',
			summary: 'Get SSO status',
			responseSchema: SsoStatusResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Returns the current status of an SSO sign-in session.',
		}),
		async (ctx) => {
			const status = await ctx.get('ssoService').getPublicStatus();
			return ctx.json(status);
		},
	);
	app.post(
		'/auth/sso/start',
		RateLimitMiddleware(RateLimitConfigs.AUTH_SSO_START),
		Validator('json', SsoStartRequest),
		OpenAPI({
			operationId: 'start_sso',
			summary: 'Start SSO',
			responseSchema: SsoStartResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Starts a single sign-on session and returns the provider URL.',
		}),
		async (ctx) => {
			const result = await ctx.get('authRequestService').startSso(ctx.req.valid('json'));
			return ctx.json(result);
		},
	);
	app.post(
		'/auth/sso/complete',
		RateLimitMiddleware(RateLimitConfigs.AUTH_SSO_COMPLETE),
		Validator('json', SsoCompleteRequest),
		OpenAPI({
			operationId: 'complete_sso',
			summary: 'Complete SSO',
			responseSchema: SsoCompleteResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Completes single sign-on with the authorization code from the provider.',
		}),
		async (ctx) => {
			const result = await ctx
				.get('authRequestService')
				.completeSso(ctx.req.valid('json'), ctx.req.raw, ctx.get('requestCache'), requireRequestClientIp(ctx));
			return ctx.json(result);
		},
	);
	app.post(
		'/auth/register',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_REGISTER),
		Validator('json', RegisterRequest, {schemaFor: onUsernameInstance(UsernameInstanceRegisterRequest)}),
		EscalatingCaptchaMiddleware(registrationCaptchaSteps),
		OpenAPI({
			operationId: 'register_account',
			summary: 'Register account',
			responseSchema: AuthRegisterResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Creates a new user account. Requires a solved captcha challenge.',
		}),
		async (ctx) => {
			const result = await ctx.get('authRequestService').register({
				data: ctx.req.valid('json'),
				request: ctx.req.raw,
				requestCache: ctx.get('requestCache'),
				tierContext: tierContextFrom(ctx),
			});
			return ctx.json(result);
		},
	);
	app.post(
		'/auth/login',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_LOGIN),
		CaptchaMiddleware,
		Validator('json', LoginRequest, {schemaFor: onUsernameInstance(UsernameInstanceLoginRequest)}),
		OpenAPI({
			operationId: 'login_user',
			summary: 'Login account',
			responseSchema: AuthLoginResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description:
				'Signs in with a login and password and returns a token or an MFA ticket. Requires a solved captcha challenge.',
		}),
		async (ctx) => {
			const result = await ctx.get('authRequestService').login({
				data: ctx.req.valid('json'),
				request: ctx.req.raw,
				captchaVerified: ctx.get('captchaVerified') === true,
			});
			return ctx.json(result);
		},
	);
	app.post(
		'/auth/login/mfa/totp',
		RateLimitMiddleware(RateLimitConfigs.AUTH_LOGIN_MFA),
		Validator('json', MfaTotpRequest),
		MfaTicketAuthMiddleware,
		OpenAPI({
			operationId: 'login_with_totp',
			summary: 'Login with TOTP',
			responseSchema: AuthTokenWithUserIdResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Completes an MFA sign-in with a TOTP code.',
		}),
		async (ctx) => {
			const {code, ticket} = ctx.req.valid('json');
			const result = await ctx.get('authRequestService').loginMfaTotp({code, ticket, request: ctx.req.raw});
			return ctx.json(result);
		},
	);
	app.post(
		'/auth/logout',
		RateLimitMiddleware(RateLimitConfigs.AUTH_LOGOUT),
		LoginRequired,
		OpenAPI({
			operationId: 'logout_user',
			summary: 'Logout account',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Auth'],
			description: 'Ends the current session and invalidates its token.',
		}),
		async (ctx) => {
			const authToken = ctx.get('authToken');
			if (authToken) {
				await AuthSession.revokeToken(ctx.get('apiContext'), authToken);
				await scheduleAbandonedOnLastLogout(ctx.get('apiContext'), ctx.get('user'));
			}
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/auth/verify',
		LocalAuthMiddleware,
		RequireEmailAccountIdentity,
		RateLimitMiddleware(RateLimitConfigs.AUTH_VERIFY_EMAIL),
		Validator('json', VerifyEmailRequest),
		OpenAPI({
			operationId: 'verify_email',
			summary: 'Verify email',
			responseSchema: null,
			statusCode: 204,
			security: [],
			tags: ['Auth'],
			description: 'Verifies the account email address with the code sent by email.',
		}),
		async (ctx) => {
			await ctx.get('authRequestService').verifyEmail(ctx.req.valid('json'));
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/auth/verify/resend',
		LocalAuthMiddleware,
		RequireEmailAccountIdentity,
		RateLimitMiddleware(RateLimitConfigs.AUTH_RESEND_VERIFICATION),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'resend_verification_email',
			summary: 'Resend verification email',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Auth'],
			description: 'Sends a new email verification code.',
		}),
		async (ctx) => {
			await AuthEmail.resendVerificationEmail(ctx.get('apiContext'), ctx.get('user'));
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/auth/forgot',
		LocalAuthMiddleware,
		RequireEmailAccountIdentity,
		RateLimitMiddleware(RateLimitConfigs.AUTH_FORGOT_PASSWORD),
		CaptchaMiddleware,
		Validator('json', ForgotPasswordRequest),
		OpenAPI({
			operationId: 'forgot_password',
			summary: 'Forgot password',
			responseSchema: null,
			statusCode: 204,
			security: [],
			tags: ['Auth'],
			description: 'Sends a password reset link to the account email address. Requires a solved captcha challenge.',
		}),
		async (ctx) => {
			await AuthPassword.forgotPassword(ctx.get('apiContext'), {
				data: ctx.req.valid('json'),
				request: ctx.req.raw,
			});
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/auth/reset/:token',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_VALIDATE_RESET_TOKEN),
		Validator('param', ResetPasswordTokenParam),
		OpenAPI({
			operationId: 'validate_reset_password_token',
			summary: 'Validate reset password token',
			responseSchema: ValidateResetPasswordTokenResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Checks whether a password reset token is valid without using it.',
		}),
		async (ctx) => {
			const result = await ctx.get('authRequestService').validateResetPasswordToken(ctx.req.valid('param').token);
			return ctx.json(result);
		},
	);
	app.post(
		'/auth/reset',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_RESET_PASSWORD),
		Validator('json', ResetPasswordRequest),
		OpenAPI({
			operationId: 'reset_password',
			summary: 'Reset password',
			responseSchema: AuthLoginResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Sets a new password with the token from the reset email.',
		}),
		async (ctx) => {
			const result = await ctx.get('authRequestService').resetPassword({
				data: ctx.req.valid('json'),
				request: ctx.req.raw,
			});
			return ctx.json(result);
		},
	);
	app.post(
		'/auth/recover',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_RECOVER_ACCOUNT),
		RequireUsernameAccountIdentity,
		CaptchaMiddleware,
		Validator('json', RecoverAccountRequest),
		OpenAPI({
			operationId: 'recover_account',
			summary: 'Recover account with recovery kit',
			responseSchema: RecoverAccountResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description:
				'Sets a new password with the recovery key from a recovery kit. Requires a solved captcha challenge.',
		}),
		async (ctx) => {
			const result = await ctx.get('authRequestService').recoverAccount({
				data: ctx.req.valid('json'),
				request: ctx.req.raw,
			});
			return ctx.json(result);
		},
	);
	app.post(
		'/auth/email-revert',
		LocalAuthMiddleware,
		RequireEmailAccountIdentity,
		RateLimitMiddleware(RateLimitConfigs.AUTH_EMAIL_REVERT),
		Validator('json', EmailRevertRequest),
		OpenAPI({
			operationId: 'revert_email_change',
			summary: 'Revert email change',
			responseSchema: AuthTokenWithUserIdResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Reverts a pending email change with the token sent to the old address.',
		}),
		async (ctx) => {
			const result = await ctx.get('authRequestService').revertEmailChange({
				data: ctx.req.valid('json'),
				request: ctx.req.raw,
			});
			return ctx.json(result);
		},
	);
	app.get(
		'/auth/sessions',
		RateLimitMiddleware(RateLimitConfigs.AUTH_SESSIONS_GET),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'list_auth_sessions',
			summary: 'List auth sessions',
			responseSchema: AuthSessionsResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Auth'],
			description: 'Lists the active sessions of the current user.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const currentSessionIdHash = ctx.get('authSession')?.sessionIdHash;
			return ctx.json(await AuthSession.getAuthSessions(ctx.get('apiContext'), userId, currentSessionIdHash));
		},
	);
	app.post(
		'/auth/sessions/logout',
		RateLimitMiddleware(RateLimitConfigs.AUTH_SESSIONS_LOGOUT),
		LoginRequired,
		DefaultUserOnly,
		SudoModeMiddleware,
		Validator('json', LogoutAuthSessionsWithVerificationRequest),
		OpenAPI({
			operationId: 'logout_all_sessions',
			summary: 'Logout all sessions',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Auth'],
			description: 'Ends all sessions of the current user. Requires sudo mode.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await requireSudoMode(ctx, user, body);
			await ctx.get('authRequestService').logoutAuthSessions({user, data: body});
			await revokeAdminAccessAfterLogout(ctx, user);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/auth/admin-access/revoke',
		RateLimitMiddleware(RateLimitConfigs.AUTH_ADMIN_ACCESS_REVOKE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'revoke_admin_access',
			summary: 'Revoke admin access',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Auth'],
			description: 'Signs the current user out of the admin panel and revokes their admin API keys.',
		}),
		async (ctx) => {
			await revokeAdminAccess(ctx, ctx.get('user'));
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/auth/authorize-ip',
		LocalAuthMiddleware,
		RequireEmailAccountIdentity,
		RateLimitMiddleware(RateLimitConfigs.AUTH_AUTHORIZE_IP),
		Validator('json', AuthorizeIpRequest),
		OpenAPI({
			operationId: 'authorize_ip_address',
			summary: 'Authorize IP address',
			responseSchema: null,
			statusCode: 204,
			security: [],
			tags: ['Auth'],
			description: 'Authorizes a new IP address with the code sent by email.',
		}),
		async (ctx) => {
			await ctx.get('authRequestService').completeIpAuthorization({data: ctx.req.valid('json')});
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/auth/sign-in-link',
		RateLimitMiddleware(RateLimitConfigs.AUTH_AUTHORIZE_IP),
		Validator('json', SignInLinkRequest),
		OpenAPI({
			operationId: 'redeem_sign_in_link',
			summary: 'Redeem sign-in link',
			responseSchema: AuthTokenWithUserIdResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Signs in with a one-time sign-in link created by the instance operator.',
		}),
		async (ctx) => {
			const result = await redeemSignInLink(ctx.get('apiContext'), ctx.get('adminService').auditService, {
				token: ctx.req.valid('json').token,
				request: ctx.req.raw,
			});
			return ctx.json(await ctx.get('authRequestService').toAuthTokenResponse(result));
		},
	);
	app.post(
		'/auth/ip-authorization/resend',
		LocalAuthMiddleware,
		RequireEmailAccountIdentity,
		RateLimitMiddleware(RateLimitConfigs.AUTH_IP_AUTHORIZATION_RESEND),
		Validator('json', MfaTicketRequest),
		OpenAPI({
			operationId: 'resend_ip_authorization',
			summary: 'Resend IP authorization',
			responseSchema: null,
			statusCode: 204,
			security: [],
			tags: ['Auth'],
			description: 'Sends a new IP authorization code by email.',
		}),
		async (ctx) => {
			await AuthLogin.resendIpAuthorization(ctx.get('apiContext'), ctx.req.valid('json').ticket);
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/auth/ip-authorization/poll',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_IP_AUTHORIZATION_POLL),
		Validator('query', IpAuthorizationPollQuery),
		OpenAPI({
			operationId: 'poll_ip_authorization',
			summary: 'Poll IP authorization',
			responseSchema: IpAuthorizationPollResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Returns whether an IP authorization request has been completed.',
		}),
		async (ctx) => {
			const {ticket} = ctx.req.valid('query');
			return ctx.json(await ctx.get('authRequestService').pollIpAuthorization({ticket}));
		},
	);
	app.post(
		'/auth/webauthn/authentication-options',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_WEBAUTHN_OPTIONS),
		Validator('query', WebAuthnRpIdQuery),
		OpenAPI({
			operationId: 'get_webauthn_authentication_options',
			summary: 'Get WebAuthn authentication options',
			responseSchema: WebAuthnAuthenticationOptionsResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Returns the WebAuthn challenge for passwordless sign-in.',
		}),
		async (ctx) => {
			return ctx.json(
				await AuthMfa.generateWebAuthnAuthenticationOptionsDiscoverable(
					ctx.get('apiContext'),
					ctx.req.header('origin'),
					ctx.req.valid('query').rp_id,
				),
			);
		},
	);
	app.post(
		'/auth/webauthn/authenticate',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_WEBAUTHN_AUTHENTICATE),
		Validator('json', WebAuthnAuthenticateRequest),
		OpenAPI({
			operationId: 'authenticate_with_webauthn',
			summary: 'Authenticate with WebAuthn',
			responseSchema: AuthTokenWithUserIdResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Signs in with a WebAuthn credential and returns an authentication token.',
		}),
		async (ctx) => {
			return ctx.json(
				await ctx.get('authRequestService').authenticateWebAuthnDiscoverable({
					data: ctx.req.valid('json'),
					request: ctx.req.raw,
				}),
			);
		},
	);
	app.post(
		'/auth/login/mfa/webauthn/authentication-options',
		RateLimitMiddleware(RateLimitConfigs.AUTH_LOGIN_MFA),
		Validator('json', MfaTicketRequest),
		Validator('query', WebAuthnRpIdQuery),
		MfaTicketAuthMiddleware,
		OpenAPI({
			operationId: 'get_webauthn_mfa_options',
			summary: 'Get WebAuthn MFA options',
			responseSchema: WebAuthnAuthenticationOptionsResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Returns the WebAuthn challenge for an MFA sign-in.',
		}),
		async (ctx) => {
			return ctx.json(
				await AuthMfa.generateWebAuthnAuthenticationOptionsForMfa(
					ctx.get('apiContext'),
					ctx.req.valid('json').ticket,
					ctx.req.header('origin'),
					ctx.req.valid('query').rp_id,
				),
			);
		},
	);
	app.post(
		'/auth/login/mfa/webauthn',
		RateLimitMiddleware(RateLimitConfigs.AUTH_LOGIN_MFA),
		Validator('json', WebAuthnMfaRequest),
		MfaTicketAuthMiddleware,
		OpenAPI({
			operationId: 'login_with_webauthn_mfa',
			summary: 'Login with WebAuthn MFA',
			responseSchema: AuthTokenWithUserIdResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Completes an MFA sign-in with a WebAuthn response.',
		}),
		async (ctx) => {
			const result = await ctx.get('authRequestService').loginMfaWebAuthn({
				data: ctx.req.valid('json'),
				request: ctx.req.raw,
			});
			return ctx.json(result);
		},
	);
	app.post(
		'/auth/username-suggestions',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_REGISTER),
		Validator('json', UsernameSuggestionsRequest),
		OpenAPI({
			operationId: 'get_username_suggestions',
			summary: 'Get username suggestions',
			responseSchema: UsernameSuggestionsResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Suggests usernames based on a display name.',
		}),
		async (ctx) => {
			const response = ctx.get('authRequestService').getUsernameSuggestions({
				globalName: ctx.req.valid('json').global_name,
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/auth/username-availability',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_USERNAME_AVAILABILITY),
		RequireUsernameLookup,
		Validator('query', UsernameAvailabilityQuery),
		OpenAPI({
			operationId: 'get_username_availability',
			summary: 'Check username availability',
			responseSchema: UsernameAvailabilityResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Checks whether a username is available for a new account.',
		}),
		async (ctx) => {
			const {username} = ctx.req.valid('query');
			return ctx.json(await ctx.get('authRequestService').getUsernameAvailability(username));
		},
	);
	app.post(
		'/auth/handoff/initiate',
		RateLimitMiddleware(RateLimitConfigs.AUTH_HANDOFF_INITIATE),
		Validator('json', HandoffInitiateRequest),
		OpenAPI({
			operationId: 'initiate_handoff',
			summary: 'Initiate handoff',
			responseSchema: HandoffInitiateResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Starts a handoff session for signing in on another device and returns its code.',
		}),
		async (ctx) => {
			return ctx.json(
				await ctx.get('authRequestService').initiateHandoff({
					request: ctx.req.raw,
					returnUri: ctx.req.valid('json')?.return_uri ?? null,
				}),
			);
		},
	);
	app.get(
		'/auth/handoff/:code/info',
		RateLimitMiddleware(RateLimitConfigs.AUTH_HANDOFF_INFO),
		Validator('param', HandoffCodeParam),
		OpenAPI({
			operationId: 'get_handoff_info',
			summary: 'Get handoff info',
			responseSchema: HandoffInfoResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Returns device and location details of a pending handoff request.',
		}),
		async (ctx) => {
			const clientIp = requireRequestClientIp(ctx);
			const response = await ctx.get('authRequestService').getHandoffInfo({
				code: ctx.req.valid('param').code,
				clientIp,
			});
			return ctx.json(response);
		},
	);
	app.post(
		'/auth/handoff/complete',
		RateLimitMiddleware(RateLimitConfigs.AUTH_HANDOFF_COMPLETE),
		Validator('json', HandoffCompleteRequest),
		OpenAPI({
			operationId: 'complete_handoff',
			summary: 'Complete handoff',
			responseSchema: HandoffCompleteResponse,
			statusCode: [200, 204],
			security: [],
			tags: ['Auth'],
			description: 'Approves a pending handoff using its code.',
		}),
		async (ctx) => {
			const clientIp = requireRequestClientIp(ctx);
			const response = await ctx.get('authRequestService').completeHandoff({
				data: ctx.req.valid('json'),
				clientIp,
				authToken: ctx.get('authToken') ?? undefined,
				approverOrigin: ctx.req.header('origin'),
			});
			return response ? ctx.json(response) : ctx.body(null, 204);
		},
	);
	app.post(
		'/auth/handoff/:code/deny',
		RateLimitMiddleware(RateLimitConfigs.AUTH_HANDOFF_DENY),
		Validator('param', HandoffCodeParam),
		OpenAPI({
			operationId: 'deny_handoff',
			summary: 'Deny handoff',
			responseSchema: null,
			statusCode: 204,
			security: [],
			tags: ['Auth'],
			description: 'Declines a pending handoff request.',
		}),
		async (ctx) => {
			const clientIp = requireRequestClientIp(ctx);
			await ctx.get('desktopHandoffService').denyHandoff(ctx.req.valid('param').code, clientIp);
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/auth/handoff/:code/status',
		RateLimitMiddleware(RateLimitConfigs.AUTH_HANDOFF_STATUS),
		Validator('param', HandoffCodeParam),
		OpenAPI({
			operationId: 'get_handoff_status',
			summary: 'Get handoff status',
			responseSchema: HandoffStatusResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Returns whether a handoff is completed or still pending.',
		}),
		async (ctx) => {
			const clientIp = requireRequestClientIp(ctx);
			const response = await ctx.get('authRequestService').getHandoffStatus({
				code: ctx.req.valid('param').code,
				clientIp,
			});
			return ctx.json(response);
		},
	);
	app.post(
		'/auth/handoff/:code/status',
		RateLimitMiddleware(RateLimitConfigs.AUTH_HANDOFF_STATUS),
		Validator('param', HandoffCodeParam),
		Validator('json', HandoffStatusRequest),
		OpenAPI({
			operationId: 'get_handoff_status_with_secret',
			summary: 'Get handoff status with secret',
			responseSchema: HandoffStatusResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Returns the status of a handoff and the authentication token once it completes.',
		}),
		async (ctx) => {
			const clientIp = requireRequestClientIp(ctx);
			const response = await ctx.get('authRequestService').getHandoffStatus({
				code: ctx.req.valid('param').code,
				clientIp,
				pollSecret: ctx.req.valid('json').poll_secret,
				grant: ctx.req.valid('json').grant,
			});
			return ctx.json(response);
		},
	);
	app.delete(
		'/auth/handoff/:code',
		RateLimitMiddleware(RateLimitConfigs.AUTH_HANDOFF_CANCEL),
		Validator('param', HandoffCodeParam),
		Validator('json', HandoffCancelRequest),
		OpenAPI({
			operationId: 'cancel_handoff',
			summary: 'Cancel handoff',
			responseSchema: null,
			statusCode: 204,
			security: [],
			tags: ['Auth'],
			description: 'Cancels a handoff session and invalidates its code.',
		}),
		async (ctx) => {
			await ctx
				.get('desktopHandoffService')
				.cancelHandoff(ctx.req.valid('param').code, ctx.req.valid('json').poll_secret);
			return ctx.body(null, 204);
		},
	);
}

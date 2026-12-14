// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {viewerFromCtx} from '@app/api/experiment/ChannelThreadsGate';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {requireOAuth2BearerToken, requireOAuth2Scope} from '@app/api/middleware/OAuth2ScopeMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {SudoModeMiddleware} from '@app/api/middleware/SudoModeMiddleware';
import {parseOAuth2Scope} from '@app/api/oauth/OAuth2ScopeUtils';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {SudoVerificationSchema} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import {
	ApplicationAuthorizationIdParam,
	ApplicationIdParam,
} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {
	ApplicationPublicResponse,
	ApplicationResponse,
	ApplicationsMeResponse,
	AuthorizeConsentRequest,
	AuthorizeRequest,
	BotTokenResetResponse,
	IntrospectRequestForm,
	OAuth2AuthorizationsBulkRevokeRequest,
	OAuth2AuthorizationsListResponse,
	OAuth2ConsentResponse,
	OAuth2IntrospectResponse,
	OAuth2MeResponse,
	OAuth2TokenResponse,
	OAuth2UserInfoResponse,
	RevokeRequestForm,
	TokenRequest,
} from '@fluxer/schema/src/domains/oauth/OAuthSchemas';
import type {Context} from 'hono';

function sessionUserFromCtx(ctx: Context<HonoEnv>) {
	if (ctx.get('authTokenType') !== 'session') return null;
	const user = ctx.get('user');
	return user && !user.isBot ? user : null;
}

export function OAuth2Controller(app: HonoApp) {
	app.get(
		'/oauth2/authorize',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_AUTHORIZE),
		Validator('query', AuthorizeRequest),
		async (ctx) => {
			const q = ctx.req.valid('query');
			if (q.prompt === 'none') {
				const user = sessionUserFromCtx(ctx);
				const errorRedirectBase = await ctx
					.get('oauth2Service')
					.resolveErrorRedirectBase(q.client_id.toString(), q.redirect_uri ?? undefined);
				const errorUrl = new URL(errorRedirectBase);
				if (q.state) errorUrl.searchParams.set('state', q.state);
				if (!user) {
					errorUrl.searchParams.set('error', 'login_required');
					return ctx.redirect(errorUrl.toString(), 302);
				}
				const requestedScopes = parseOAuth2Scope(q.scope);
				const authorizedScopes = new Set<string>();
				if (!requestedScopes.includes('bot')) {
					const refreshTokens = await ctx.get('oauth2TokenRepository').listRefreshTokensForUser(user.id);
					for (const token of refreshTokens) {
						if (token.applicationId.toString() === q.client_id.toString()) {
							for (const scope of token.scope) {
								authorizedScopes.add(scope);
							}
						}
					}
				}
				if (!requestedScopes.every((s) => authorizedScopes.has(s))) {
					errorUrl.searchParams.set('error', 'consent_required');
					return ctx.redirect(errorUrl.toString(), 302);
				}
				try {
					const {redirectTo} = await ctx.get('oauth2Service').authorizeAndConsent({
						clientId: q.client_id.toString(),
						redirectUri: q.redirect_uri,
						scope: q.scope,
						state: q.state ?? undefined,
						codeChallenge: q.code_challenge,
						codeChallengeMethod: q.code_challenge_method,
						userId: user.id,
					});
					return ctx.redirect(redirectTo, 302);
				} catch {
					errorUrl.searchParams.set('error', 'consent_required');
					return ctx.redirect(errorUrl.toString(), 302);
				}
			}
			const consentUrl = new URL(`${Config.endpoints.webApp}/oauth2/authorize`);
			consentUrl.searchParams.set('client_id', q.client_id.toString());
			consentUrl.searchParams.set('scope', q.scope);
			if (q.response_type) consentUrl.searchParams.set('response_type', q.response_type);
			if (q.redirect_uri) consentUrl.searchParams.set('redirect_uri', q.redirect_uri);
			if (q.state) consentUrl.searchParams.set('state', q.state);
			if (q.prompt) consentUrl.searchParams.set('prompt', q.prompt);
			if (q.guild_id) consentUrl.searchParams.set('guild_id', q.guild_id.toString());
			if (q.channel_id) consentUrl.searchParams.set('channel_id', q.channel_id.toString());
			if (q.permissions) consentUrl.searchParams.set('permissions', q.permissions);
			if (q.disable_guild_select) consentUrl.searchParams.set('disable_guild_select', q.disable_guild_select);
			if (q.code_challenge) consentUrl.searchParams.set('code_challenge', q.code_challenge);
			if (q.code_challenge_method) consentUrl.searchParams.set('code_challenge_method', q.code_challenge_method);
			return ctx.redirect(consentUrl.toString(), 302);
		},
	);
	app.post(
		'/oauth2/authorize/consent',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_AUTHORIZE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', AuthorizeConsentRequest),
		OpenAPI({
			operationId: 'provide_oauth2_consent',
			summary: 'Grant OAuth2 consent',
			responseSchema: OAuth2ConsentResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['OAuth2'],
			description: 'Grants an OAuth2 application access to the requested scopes.',
		}),
		async (ctx) => {
			const body: AuthorizeConsentRequest = ctx.req.valid('json');
			const user = ctx.get('user');
			return ctx.json(
				await ctx.get('oauth2RequestService').authorizeConsent({
					body,
					userId: user.id,
					clientFeatures: ctx.get('clientFeatures'),
					viewer: viewerFromCtx(ctx),
					requestCache: ctx.get('requestCache'),
				}),
			);
		},
	);
	app.post(
		'/oauth2/token',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_TOKEN),
		Validator('form', TokenRequest),
		OpenAPI({
			operationId: 'exchange_oauth2_token',
			summary: 'Exchange OAuth2 token',
			responseSchema: OAuth2TokenResponse,
			statusCode: 200,
			security: [],
			tags: ['OAuth2'],
			description: 'Exchanges an authorization code, refresh token or client credentials for an access token.',
		}),
		async (ctx) => {
			const form = ctx.req.valid('form');
			const result = await ctx.get('oauth2RequestService').tokenExchange({
				form,
				authorizationHeader: ctx.req.header('authorization') ?? undefined,
			});
			return ctx.json(result);
		},
	);
	app.get(
		'/oauth2/userinfo',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_INTROSPECT),
		requireOAuth2Scope('identify'),
		OpenAPI({
			operationId: 'get_oauth2_userinfo',
			summary: 'Get OAuth2 user information',
			responseSchema: OAuth2UserInfoResponse,
			statusCode: 200,
			security: ['bearerToken'],
			tags: ['OAuth2'],
			description: 'Returns the user behind an access token. Requires the identify scope.',
		}),
		async (ctx) => {
			return ctx.json(await ctx.get('oauth2RequestService').userInfo(ctx.req.header('authorization') ?? undefined));
		},
	);
	app.post(
		'/oauth2/token/revoke',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_REVOKE),
		Validator('form', RevokeRequestForm),
		OpenAPI({
			operationId: 'revoke_oauth2_token',
			summary: 'Revoke OAuth2 token',
			responseSchema: null,
			statusCode: 200,
			security: [],
			tags: ['OAuth2'],
			description: 'Revokes an access or refresh token. Requires client authentication.',
		}),
		async (ctx) => {
			await ctx.get('oauth2RequestService').revoke({
				form: ctx.req.valid('form'),
				authorizationHeader: ctx.req.header('authorization') ?? undefined,
			});
			return ctx.body(null, 200);
		},
	);
	app.post(
		'/oauth2/introspect',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_INTROSPECT),
		Validator('form', IntrospectRequestForm),
		OpenAPI({
			operationId: 'introspect_oauth2_token',
			summary: 'Introspect OAuth2 token',
			responseSchema: OAuth2IntrospectResponse,
			statusCode: 200,
			security: [],
			tags: ['OAuth2'],
			description: 'Returns whether a token is active along with its metadata. Requires client authentication.',
		}),
		async (ctx) => {
			const result = await ctx.get('oauth2RequestService').introspect({
				form: ctx.req.valid('form'),
				authorizationHeader: ctx.req.header('authorization') ?? undefined,
			});
			return ctx.json(result);
		},
	);
	app.get(
		'/oauth2/@me',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_INTROSPECT),
		requireOAuth2BearerToken(),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'get_current_user_oauth2',
			summary: 'Get current OAuth2 user',
			responseSchema: OAuth2MeResponse,
			statusCode: 200,
			security: ['bearerToken'],
			tags: ['OAuth2'],
			description: 'Returns the authorization details of the current OAuth2 bearer token.',
		}),
		async (ctx) => {
			const response = await ctx.get('oauth2RequestService').getMe(ctx.req.header('authorization') ?? undefined);
			return ctx.json(response);
		},
	);
	app.get(
		'/oauth2/applications/:id/public',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_DEV_CLIENTS_LIST),
		Validator('param', ApplicationIdParam),
		OpenAPI({
			operationId: 'get_public_application',
			summary: 'Get public application',
			responseSchema: ApplicationPublicResponse,
			statusCode: 200,
			security: [],
			tags: ['OAuth2'],
			description: 'Returns the public details of an OAuth2 application.',
		}),
		async (ctx) => {
			const appId = ctx.req.valid('param').id;
			const user = sessionUserFromCtx(ctx);
			const response = await ctx.get('oauth2RequestService').getApplicationPublic(appId, user?.id);
			return ctx.json(response);
		},
	);
	app.get(
		'/applications/@me',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_DEV_CLIENTS_LIST),
		OpenAPI({
			operationId: 'get_current_user_applications',
			summary: 'Get current bot application',
			responseSchema: ApplicationsMeResponse,
			statusCode: 200,
			security: ['botToken'],
			tags: ['OAuth2'],
			description: 'Returns the application of the authenticated bot.',
		}),
		async (ctx) => {
			const response = await ctx
				.get('oauth2RequestService')
				.getApplicationsMe(ctx.req.header('authorization') ?? undefined);
			return ctx.json(response);
		},
	);
	app.post(
		'/oauth2/applications/:id/bot/reset-token',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_DEV_CLIENT_ROTATE_SECRET),
		LoginRequired,
		DefaultUserOnly,
		SudoModeMiddleware,
		Validator('param', ApplicationIdParam),
		Validator('json', SudoVerificationSchema),
		OpenAPI({
			operationId: 'reset_bot_token',
			summary: 'Reset bot token',
			responseSchema: BotTokenResetResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['OAuth2'],
			description: 'Generates a new bot token and invalidates the old one. Requires sudo mode.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			const applicationId = ctx.req.valid('param').id;
			const response = await ctx.get('oauth2RequestService').resetBotToken({
				ctx,
				userId: user.id,
				body,
				applicationId,
			});
			return ctx.json(response);
		},
	);
	app.post(
		'/oauth2/applications/:id/client-secret/reset',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_DEV_CLIENT_ROTATE_SECRET),
		LoginRequired,
		DefaultUserOnly,
		SudoModeMiddleware,
		Validator('param', ApplicationIdParam),
		Validator('json', SudoVerificationSchema),
		OpenAPI({
			operationId: 'reset_client_secret',
			summary: 'Reset client secret',
			responseSchema: ApplicationResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['OAuth2'],
			description: 'Generates a new client secret for an OAuth2 application. Requires sudo mode.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			const applicationId = ctx.req.valid('param').id;
			const response = await ctx.get('oauth2RequestService').resetClientSecret({
				ctx,
				userId: user.id,
				body,
				applicationId,
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/oauth2/@me/authorizations',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_DEV_CLIENTS_LIST),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'list_user_oauth2_authorizations',
			summary: 'List user OAuth2 authorizations',
			responseSchema: OAuth2AuthorizationsListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['OAuth2'],
			description: 'Lists the applications the current user has authorized.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const authorizations = await ctx.get('oauth2RequestService').listAuthorizations(user.id);
			return ctx.json(authorizations);
		},
	);
	app.delete(
		'/oauth2/@me/authorizations/:application_id',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_INTROSPECT),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', ApplicationAuthorizationIdParam),
		OpenAPI({
			operationId: 'delete_user_oauth2_authorization',
			summary: 'Revoke OAuth2 authorization',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['OAuth2'],
			description: "Revokes an application's access to the current user's account.",
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const applicationId = ctx.req.valid('param').application_id;
			await ctx.get('oauth2RequestService').deleteAuthorization(user.id, applicationId);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/oauth2/@me/authorizations/revoke',
		RateLimitMiddleware(RateLimitConfigs.OAUTH_INTROSPECT),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', OAuth2AuthorizationsBulkRevokeRequest),
		OpenAPI({
			operationId: 'bulk_delete_user_oauth2_authorizations',
			summary: 'Bulk revoke OAuth2 authorizations',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['OAuth2'],
			description: "Revokes the access of several applications to the current user's account.",
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const body = ctx.req.valid('json');
			await ctx.get('oauth2RequestService').deleteAuthorizations(user.id, body.application_ids);
			return ctx.body(null, 204);
		},
	);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {isAdminPortRequest} from '@app/api/admin/AdminPort';
import {isAdminPath, isOperatorRequest} from '@app/api/admin/operator/OperatorRequests';
import {openAttachmentMediaToken} from '@app/api/attachment/AttachmentMediaToken';
import {isAttachmentMediaRequest} from '@app/api/attachment/AttachmentPublicUrl';
import * as AuthSession from '@app/api/auth/AuthSession';
import {Config} from '@app/api/Config';
import {SYSTEM_USER_ID} from '@app/api/constants/Core';
import {recordRefusedCredential} from '@app/api/infrastructure/events/RequestOutcomeCounts';
import {Logger} from '@app/api/Logger';
import {getApplicationRepository} from '@app/api/middleware/ServiceSingletons';
import type {User} from '@app/api/models/User';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {isSignInRefused} from '@app/api/user/UserHelpers';
import {getRequestClientIp} from '@app/api/utils/RequestClientIp';
import {stripApiPrefix} from '@app/api/utils/RequestPathUtils';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';

type TokenType = 'session' | 'bearer' | 'bot' | 'admin_api_key';

interface ParsedAuthHeader {
	token: string;
	type: TokenType;
}

const SKIP_PATHS = new Set([
	'/_health',
	'/admin/sso/sign-in',
	'/webhooks/livekit',
	'/webhooks/fluxer-voice',
	'/voice/join/preview',
	'/voice/join',
	'/voice/node',
	'/webhooks/sweego',
	'/webhooks/sendgrid',
	'/webhooks/app-store',
	'/webhooks/google-play',
]);
const SESSION_TOKEN_PATTERN = /^flx_[A-Za-z0-9]{36}$/;

export function parseAuthHeader(authHeader?: string | null): ParsedAuthHeader | null {
	if (!authHeader) return null;
	if (authHeader !== authHeader.trim()) return null;
	const normalized = authHeader;
	if (!normalized) return null;
	if (normalized.startsWith('Bearer ')) {
		const token = normalized.slice('Bearer '.length);
		if (token.length === 0 || token !== token.trim()) return null;
		return {
			token,
			type: SESSION_TOKEN_PATTERN.test(token) ? 'session' : 'bearer',
		};
	}
	if (normalized.startsWith('Bot ')) {
		const token = normalized.slice('Bot '.length);
		if (token.length === 0 || token !== token.trim()) return null;
		return {
			token,
			type: 'bot',
		};
	}
	if (normalized.startsWith('Admin ')) {
		const token = normalized.slice('Admin '.length);
		if (token.length === 0 || token !== token.trim()) return null;
		return {
			token,
			type: 'admin_api_key',
		};
	}
	if (normalized.includes(' ')) return null;
	return {
		token: normalized,
		type: 'session',
	};
}

function setUserInContext(ctx: Context<HonoEnv>, user: User, trackActivity: boolean): void {
	ctx.set('user', user);
	if (trackActivity) {
		const now = new Date();
		const ip = getRequestClientIp(ctx);
		const kvActivityTracker = ctx.get('kvActivityTracker');
		const userActivityBuffer = ctx.get('userActivityBuffer');
		userActivityBuffer.recordActivity(user.id, now, ip);
		void kvActivityTracker.updateActivity(user.id, now).catch((error: unknown) => {
			Logger.warn({error, userId: user.id}, 'Failed to update real-time user activity');
		});
	}
}

async function authenticateAttachmentMediaToken(ctx: Context<HonoEnv>): Promise<void> {
	const token = ctx.req.query('mt');
	if (!token) return;
	const payload = openAttachmentMediaToken(token);
	if (!payload) return;
	const apiContext = ctx.get('apiContext');
	const authSession = await apiContext.services.users.getAuthSessionByToken(Buffer.from(payload.s, 'base64url'));
	if (!authSession || authSession.userId.toString() !== payload.u) return;
	if (await AuthSession.hasSsoSessionExpired(authSession)) return;
	const user = await apiContext.services.users.findUnique(authSession.userId);
	if (!user || isSignInRefused(user)) return;
	ctx.set('authSession', authSession);
	ctx.set('authTokenType', 'attachment_media');
	ctx.set('attachmentMediaToken', payload);
	ctx.set('clientFeatures', new Set(payload.f));
	setUserInContext(ctx, user, false);
}

export const UserMiddleware = createMiddleware<HonoEnv>(async (ctx, next) => {
	const path = stripApiPrefix(ctx.req.path);
	if (SKIP_PATHS.has(path)) {
		return next();
	}
	const rawAuthHeader = ctx.req.header('Authorization');
	const parsed = parseAuthHeader(rawAuthHeader);
	ctx.set('oauthBearerApplicationId', undefined);
	ctx.set('oauthBearerAllowed', false);
	ctx.set('oauthBearerScopes', undefined);
	ctx.set('authToken', undefined);
	ctx.set('adminApiKeyId', null);
	if (isOperatorRequest(ctx)) {
		if (isAdminPath(path)) {
			const operator = await ctx.get('apiContext').services.users.findUnique(SYSTEM_USER_ID);
			if (operator) {
				ctx.set('authTokenType', 'operator');
				setUserInContext(ctx, operator, false);
			}
		}
		await next();
		return;
	}
	if (!parsed) {
		if (rawAuthHeader) {
			recordRefusedCredential(ctx, rawAuthHeader);
		} else if (isAttachmentMediaRequest(ctx.req.method, ctx.req.path)) {
			await authenticateAttachmentMediaToken(ctx);
		}
		return next();
	}
	const {token, type} = parsed;
	if (type === 'admin_api_key' && token.startsWith('fas_')) {
		const principal =
			isAdminPortRequest(ctx) && path.startsWith('/admin/')
				? Config.adminAccess.serviceAccounts?.authenticate(token, ctx.req.method, path)
				: null;
		if (principal) {
			ctx.set('adminServicePrincipal', principal);
			ctx.set('authTokenType', 'admin_service');
		} else {
			recordRefusedCredential(ctx, token);
		}
		return next();
	}
	ctx.set('authToken', token);
	if (type === 'session') {
		const apiContext = ctx.get('apiContext');
		const authSession = await AuthSession.getAuthSessionByToken(apiContext, token);
		if (authSession) {
			const user = await apiContext.services.users.findUnique(authSession.userId);
			if (user && !isSignInRefused(user)) {
				void AuthSession.updateAuthSessionLastUsed(apiContext, authSession.sessionIdHash, ctx.req.raw);
				ctx.set('authSession', authSession);
				ctx.set('authTokenType', 'session');
				setUserInContext(ctx, user, true);
			} else {
				recordRefusedCredential(ctx, token);
				if (user) {
					void AuthSession.revokeToken(apiContext, token).catch((error: unknown) => {
						Logger.warn({error, userId: user.id}, 'Failed to revoke a refused session');
					});
				}
			}
		} else {
			recordRefusedCredential(ctx, token);
		}
		await next();
		return;
	}
	if (type === 'bearer') {
		const oauth2TokenRepository = ctx.get('oauth2TokenRepository');
		const accessToken = await oauth2TokenRepository.getAccessToken(token);
		const [tokenUser, application] = accessToken
			? await Promise.all([
					ctx.get('apiContext').services.users.findUnique(accessToken.userId),
					getApplicationRepository().getApplication(accessToken.applicationId),
				])
			: [null, null];
		if (accessToken && application && !(tokenUser && isSignInRefused(tokenUser))) {
			ctx.set('oauthBearerApplicationId', accessToken.applicationId);
			ctx.set('oauthBearerScopes', accessToken.scope);
			ctx.set('authTokenType', 'bearer');
			if (tokenUser) {
				setUserInContext(ctx, tokenUser, false);
			}
			await next();
			return;
		}
		recordRefusedCredential(ctx, token);
		await next();
		return;
	}
	if (type === 'bot') {
		const botAuthService = ctx.get('botAuthService');
		const botUserId = await botAuthService.validateBotToken(token);
		if (botUserId) {
			const botUser = await ctx.get('apiContext').services.users.findUnique(botUserId);
			if (botUser) {
				ctx.set('authTokenType', 'bot');
				setUserInContext(ctx, botUser, true);
			}
		} else {
			recordRefusedCredential(ctx, token);
		}
		await next();
		return;
	}
	if (type === 'admin_api_key') {
		const path = stripApiPrefix(ctx.req.path);
		if (!(path === '/admin' || path.startsWith('/admin/'))) {
			await next();
			return;
		}
		if (!Config.adminAccess.apiKeysEnabled) {
			recordRefusedCredential(ctx, token);
			return next();
		}
		const adminApiKeyService = ctx.get('adminApiKeyService');
		const apiKey = await adminApiKeyService.validateApiKey(token);
		if (apiKey) {
			const user = await ctx.get('apiContext').services.users.findUnique(apiKey.createdById);
			if (user && !isSignInRefused(user)) {
				ctx.set('authTokenType', 'admin_api_key');
				ctx.set('adminApiKeyAcls', apiKey.acls);
				ctx.set('adminApiKeyId', apiKey.keyId);
				setUserInContext(ctx, user, false);
			} else if (user) {
				recordRefusedCredential(ctx, token);
			}
		} else {
			recordRefusedCredential(ctx, token);
		}
		await next();
		return;
	}
	await next();
});

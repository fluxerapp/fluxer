// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import {mapAuthSessionsToResponse} from '@app/api/auth/AuthModel';
import {revokeAllAuthSessions, revokeAuthSessions} from '@app/api/auth/AuthSessionRevocation';
import * as AuthUtility from '@app/api/auth/AuthUtility';
import type {UserID} from '@app/api/BrandedTypes';
import {
	REGISTRATION_PENDING_APPROVAL_TRAIT,
	REGISTRATION_REJECTED_TRAIT,
} from '@app/api/instance/InstanceConfigRepository';
import {Logger} from '@app/api/Logger';
import {getInstanceConfigRepository, getKVAccountDeletionQueue} from '@app/api/middleware/ServiceSingletons';
import type {AuthSession} from '@app/api/models/AuthSession';
import type {User} from '@app/api/models/User';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {BELOW_MINIMUM_AGE_TRAIT} from '@app/api/user/UserTraits';
import {lookupGeoip} from '@app/api/utils/IpUtils';
import {requireConfiguredClientIp} from '@app/api/utils/RequestClientIp';
import {
	isFluxerNativeUserAgent,
	parseReportedClientApp,
	parseReportedClientOs,
} from '@app/api/utils/SessionClientIdentity';
import {AccountBelowMinimumAgeError} from '@fluxer/errors/src/domains/auth/AccountBelowMinimumAgeError';
import {BotUserAuthSessionCreationDeniedError} from '@fluxer/errors/src/domains/auth/BotUserAuthSessionCreationDeniedError';
import {RegistrationPendingApprovalError} from '@fluxer/errors/src/domains/auth/RegistrationPendingApprovalError';
import {RegistrationRejectedError} from '@fluxer/errors/src/domains/auth/RegistrationRejectedError';
import {SessionTokenMismatchError} from '@fluxer/errors/src/domains/auth/SessionTokenMismatchError';
import {InvalidTokenError} from '@fluxer/errors/src/domains/core/InvalidTokenError';
import type {AuthSessionResponse} from '@fluxer/schema/src/domains/auth/AuthSchemas';

export interface SessionOrigin {
	ip: string;
	userAgent: string | null;
	clientOs: string | null;
}

interface CreateAuthSessionParams {
	user: User;
	origin: SessionOrigin;
	authMethod?: 'sso';
	signedInAt?: Date;
}

interface LogoutAuthSessionsParams {
	user: User;
	sessionIdHashes: Array<string>;
}

interface DispatchAuthSessionChangeParams {
	userId: UserID;
	oldAuthSessionIdHash: string;
	newAuthSessionIdHash: string;
}

interface ReplaceCurrentAuthSessionParams {
	user: User;
	currentAuthSession: AuthSession;
	request: Request;
}

interface ReplaceCurrentAuthSessionResult {
	token: string;
	newAuthSessionIdHash: string;
}

interface CreateAdditionalAuthSessionFromTokenParams {
	token: string;
	expectedUserId?: string;
	origin: SessionOrigin;
}

export function resolveSessionOrigin(ctx: ApiContext, request: Request): SessionOrigin {
	const {config} = ctx.services;
	const ip = requireConfiguredClientIp(request, config.proxy);
	const userAgent = request.headers.get('user-agent')?.trim() || null;
	const clientOs = isFluxerNativeUserAgent(userAgent)
		? parseReportedClientOs(request.headers.get('x-fluxer-client-properties'))
		: null;
	return {ip, userAgent, clientOs};
}

export async function createAuthSession(
	ctx: ApiContext,
	{user, origin, authMethod, signedInAt}: CreateAuthSessionParams,
): Promise<[token: string, AuthSession]> {
	const {users} = ctx.services;
	if (user.isBot) throw new BotUserAuthSessionCreationDeniedError();
	user = await AuthUtility.assertSignInAllowed(ctx, user);
	if (user.traits.has(REGISTRATION_PENDING_APPROVAL_TRAIT)) throw new RegistrationPendingApprovalError();
	if (user.traits.has(REGISTRATION_REJECTED_TRAIT)) throw new RegistrationRejectedError();
	if (user.traits.has(BELOW_MINIMUM_AGE_TRAIT)) throw new AccountBelowMinimumAgeError();
	user = await AuthUtility.reactivateOnSignIn(ctx, user, getKVAccountDeletionQueue());
	const now = new Date();
	const token = await AuthUtility.generateAuthToken();
	let clientCountry: string | null = null;
	try {
		const geoip = await lookupGeoip(origin.ip);
		clientCountry = geoip.countryCode ? geoip.countryCode.toUpperCase() : null;
	} catch (error) {
		Logger.warn({userId: user.id.toString(), error}, 'GeoIP lookup failed at session creation');
	}
	const authSession = await users.createAuthSession({
		user_id: user.id,
		session_id_hash: Buffer.from(AuthUtility.getTokenIdHash(ctx, token)),
		created_at: signedInAt ?? now,
		approx_last_used_at: now,
		client_ip: origin.ip,
		client_user_agent: origin.userAgent,
		client_os: origin.clientOs,
		client_country: clientCountry,
		app_platform: null,
		app_version: null,
		app_release_channel: null,
		app_build_number: null,
		app_beta_number: null,
		auth_method: authMethod ?? null,
		version: 1,
	});
	return [token, authSession];
}

function sameSsoSignIn(session: AuthSession): Pick<CreateAuthSessionParams, 'authMethod' | 'signedInAt'> {
	return session.authMethod === 'sso' ? {authMethod: 'sso', signedInAt: session.createdAt} : {};
}

export async function isAuthSessionLive(
	users: Pick<UserRepository, 'listAuthSessions'>,
	{userId, sessionIdHash}: Pick<AuthSession, 'userId' | 'sessionIdHash'>,
): Promise<boolean> {
	const liveSessions = await users.listAuthSessions(userId);
	return liveSessions.some((session) => session.sessionIdHash.equals(sessionIdHash));
}

async function createDerivedAuthSession(
	ctx: ApiContext,
	sourceSession: AuthSession,
	{user, origin}: Pick<CreateAuthSessionParams, 'user' | 'origin'>,
): Promise<[token: string, AuthSession]> {
	const [token, authSession] = await createAuthSession(ctx, {user, origin, ...sameSsoSignIn(sourceSession)});
	if (!(await isAuthSessionLive(ctx.services.users, sourceSession))) {
		await deleteAndTerminateAuthSessions(ctx, authSession.userId, [authSession]);
		throw new InvalidTokenError();
	}
	return [token, authSession];
}

export async function createAdditionalAuthSessionFromToken(
	ctx: ApiContext,
	{token, expectedUserId, origin}: CreateAdditionalAuthSessionFromTokenParams,
): Promise<{
	token: string;
	userId: string;
}> {
	const existingSession = await getAuthSessionByToken(ctx, token);
	if (!existingSession) {
		throw new InvalidTokenError();
	}
	const {users} = ctx.services;
	const user = await users.findUniqueAssert(existingSession.userId);
	if (expectedUserId && user.id.toString() !== expectedUserId) {
		throw new SessionTokenMismatchError();
	}
	const [newToken] = await createDerivedAuthSession(ctx, existingSession, {user, origin});
	return {token: newToken, userId: user.id.toString()};
}

export async function hasSsoSessionExpired(session: AuthSession): Promise<boolean> {
	if (session.authMethod !== 'sso') return false;
	return session.isExpiredSsoSession(await getInstanceConfigRepository().getSsoSessionLifetime());
}

export async function getAuthSessionByToken(ctx: ApiContext, token: string): Promise<AuthSession | null> {
	const session = await ctx.services.users.getAuthSessionByToken(Buffer.from(AuthUtility.getTokenIdHash(ctx, token)));
	if (!session || !(await hasSsoSessionExpired(session))) return session;
	void deleteAndTerminateAuthSessions(ctx, session.userId, [session]).catch((error: unknown) => {
		Logger.warn({error, userId: session.userId}, 'Failed to revoke an expired SSO session');
	});
	return null;
}

export async function getAuthSessions(
	ctx: ApiContext,
	userId: UserID,
	currentSessionIdHash?: Uint8Array,
): Promise<Array<AuthSessionResponse>> {
	const {users} = ctx.services;
	const [sessions, lifetime] = await Promise.all([
		users.listAuthSessions(userId),
		getInstanceConfigRepository().getSsoSessionLifetime(),
	]);
	const authSessions = sessions.filter((session) => !session.isExpiredSsoSession(lifetime));
	return await mapAuthSessionsToResponse({authSessions, currentSessionIdHash});
}

export async function updateAuthSessionLastUsed(
	ctx: ApiContext,
	tokenHash: Uint8Array,
	request: Request,
): Promise<void> {
	const userAgent = request.headers.get('user-agent');
	const app = isFluxerNativeUserAgent(userAgent)
		? parseReportedClientApp(request.headers.get('x-fluxer-client-properties'))
		: null;
	await ctx.services.userActivityBuffer.recordAuthSessionActivity(Buffer.from(tokenHash), new Date(), app);
}

export async function revokeToken(ctx: ApiContext, token: string): Promise<void> {
	const {users} = ctx.services;
	const tokenHash = Buffer.from(AuthUtility.getTokenIdHash(ctx, token));
	const authSession = await users.getAuthSessionByToken(tokenHash);
	if (!authSession) return;
	await revokeAuthSessions(ctx.services, authSession.userId, [
		{sessionIdHash: tokenHash, encodedIdHash: encodeSessionIdHash(authSession.sessionIdHash)},
	]);
}

export async function logoutAuthSessions(
	ctx: ApiContext,
	{user, sessionIdHashes}: LogoutAuthSessionsParams,
): Promise<void> {
	await revokeAuthSessions(
		ctx.services,
		user.id,
		sessionIdHashes.map((encodedIdHash) => ({sessionIdHash: Buffer.from(encodedIdHash, 'base64url'), encodedIdHash})),
	);
}

export async function replaceCurrentAuthSession(
	ctx: ApiContext,
	{user, currentAuthSession, request}: ReplaceCurrentAuthSessionParams,
): Promise<ReplaceCurrentAuthSessionResult> {
	const oldAuthSessionIdHash = encodeSessionIdHash(currentAuthSession.sessionIdHash);
	await revokeAllAuthSessions(ctx.services, user.id, currentAuthSession.sessionIdHash);
	const [newToken, newAuthSession] = await createDerivedAuthSession(ctx, currentAuthSession, {
		user,
		origin: resolveSessionOrigin(ctx, request),
	});
	const newAuthSessionIdHash = encodeSessionIdHash(newAuthSession.sessionIdHash);
	await revokeAllAuthSessions(ctx.services, user.id, newAuthSession.sessionIdHash);
	await dispatchAuthSessionChange(ctx, {
		userId: user.id,
		oldAuthSessionIdHash,
		newAuthSessionIdHash,
	});
	return {
		token: newToken,
		newAuthSessionIdHash,
	};
}

async function deleteAndTerminateAuthSessions(
	ctx: ApiContext,
	userId: UserID,
	authSessions: ReadonlyArray<AuthSession>,
): Promise<void> {
	if (authSessions.length === 0) {
		return;
	}
	await revokeAuthSessions(
		ctx.services,
		userId,
		authSessions.map((authSession) => ({
			sessionIdHash: authSession.sessionIdHash,
			encodedIdHash: encodeSessionIdHash(authSession.sessionIdHash),
		})),
	);
}

function encodeSessionIdHash(sessionIdHash: Uint8Array): string {
	return Buffer.from(sessionIdHash).toString('base64url');
}

async function dispatchAuthSessionChange(ctx: ApiContext, params: DispatchAuthSessionChangeParams): Promise<void> {
	const {gateway} = ctx.services;
	const {userId, oldAuthSessionIdHash, newAuthSessionIdHash} = params;
	await gateway.dispatchPresence({
		userId,
		event: 'AUTH_SESSION_CHANGE',
		data: {
			old_auth_session_id_hash: oldAuthSessionIdHash,
			new_auth_session_id_hash: newAuthSessionIdHash,
		},
	});
}

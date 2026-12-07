// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import type {ApiContext} from '@app/api/ApiContext';
import * as AuthMfa from '@app/api/auth/AuthMfa';
import {applyPendingRecovery} from '@app/api/auth/AuthRecoveryKit';
import * as AuthSession from '@app/api/auth/AuthSession';
import * as AuthUtility from '@app/api/auth/AuthUtility';
import {getLocalPartAtInstance, usernameFromInstanceLocalPart} from '@app/api/auth/InstanceAddress';
import type {SsoService} from '@app/api/auth/services/SsoService';
import {resolveWebAuthnSecondFactor} from '@app/api/auth/services/WebAuthnSecondFactor';
import {
	createInviteCode,
	createIpAuthorizationTicket,
	createIpAuthorizationToken,
	createMfaTicket,
	createUserID,
} from '@app/api/BrandedTypes';
import {getContentMessage} from '@app/api/content_i18n/ContentI18n';
import {emitActivity} from '@app/api/infrastructure/activity/ActivityEvents';
import {emitProductEvent} from '@app/api/infrastructure/events/ProductEvents';
import {
	REGISTRATION_PENDING_APPROVAL_TRAIT,
	REGISTRATION_REJECTED_TRAIT,
} from '@app/api/instance/InstanceConfigRepository';
import type {InviteService} from '@app/api/invite/InviteService';
import {Logger} from '@app/api/Logger';
import {createRequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {AuthSession as AuthSessionModel} from '@app/api/models/AuthSession';
import type {User} from '@app/api/models/User';
import {tierContextFromRequest} from '@app/api/user/AccountTier';
import {findPersonByLoginHandle, type ParsedLoginHandle, parseLoginHandle} from '@app/api/user/UniqueUsernames';
import {BELOW_MINIMUM_AGE_TRAIT} from '@app/api/user/UserTraits';
import {lookupGeoip} from '@app/api/utils/IpUtils';
import {verifyPassword} from '@app/api/utils/PasswordUtils';
import * as RandomUtils from '@app/api/utils/RandomUtils';
import {createRateLimitError} from '@app/api/utils/RateLimitUtils';
import {requireConfiguredClientIp} from '@app/api/utils/RequestClientIp';
import {AccountIdentityModes} from '@fluxer/constants/src/AccountIdentityConstants';
import {UserAuthenticatorTypes, UserFlags} from '@fluxer/constants/src/UserConstants';
import {type ValidationErrorCode, ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {AccountBelowMinimumAgeError} from '@fluxer/errors/src/domains/auth/AccountBelowMinimumAgeError';
import {IpAuthorizationRequiredError} from '@fluxer/errors/src/domains/auth/IpAuthorizationRequiredError';
import {IpAuthorizationResendCooldownError} from '@fluxer/errors/src/domains/auth/IpAuthorizationResendCooldownError';
import {IpAuthorizationResendLimitExceededError} from '@fluxer/errors/src/domains/auth/IpAuthorizationResendLimitExceededError';
import {MfaNotEnabledError} from '@fluxer/errors/src/domains/auth/MfaNotEnabledError';
import {RegistrationPendingApprovalError} from '@fluxer/errors/src/domains/auth/RegistrationPendingApprovalError';
import {RegistrationRejectedError} from '@fluxer/errors/src/domains/auth/RegistrationRejectedError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {getSameIpDecisionKey} from '@fluxer/ip_utils/src/IpAddress';
import type {LoginRequest} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import {EmailType} from '@fluxer/schema/src/primitives/UserValidators';
import {formatGeoipLocation} from '@pkgs/geoip/src/GeoipLookup';
import type {AuthenticationResponseJSON} from '@simplewebauthn/server';
import {ms, seconds} from 'itty-time';

type LoginMethod = 'password' | 'email_code' | 'passkey' | 'other';

const DUMMY_ARGON2_HASH =
	'$argon2id$v=19$m=65536,t=3,p=4$fT6tGpAyxFiz+n1RbkRqWQ$v05UT17QGeqhsgRjcVjIWcGw6gUDYeCcAA8FiZ63MtA';

interface LoginParams {
	data: LoginRequest;
	request: Request;
	captchaVerified?: boolean;
}

export type SsoPendingLinks = Pick<SsoService, 'completePendingLink'>;

interface LoginMfaTotpParams {
	code: string;
	ticket: string;
	request: Request;
	ssoLinks: SsoPendingLinks;
}

interface LoginMfaWebAuthnParams {
	response: AuthenticationResponseJSON;
	challenge: string;
	ticket: string;
	request: Request;
	ssoLinks: SsoPendingLinks;
}

export interface LoginDependencies {
	inviteService: InviteService;
}

interface LoginTokenResult {
	user_id: string;
	token: string;
}

export interface LoginMfaResult {
	mfa: true;
	ticket: string;
	allowed_methods: Array<string>;
	totp: boolean;
	webauthn: boolean;
	backup_codes: boolean;
}

type LoginResult = LoginTokenResult | LoginMfaResult;

interface LoginIdentifierRateLimit {
	identifier: string;
	maxAttempts: number;
	windowMs: number;
}

interface LoginIdentifier {
	field: 'email' | 'login';
	rateLimits: Array<LoginIdentifierRateLimit>;
	sourceRateLimits: (sourceKey: string) => Array<LoginIdentifierRateLimit>;
	failureRateLimit: LoginIdentifierRateLimit | null;
	invalidCode: ValidationErrorCode;
	lookup: () => Promise<User | null>;
}

export interface IpAuthorizationTicketCache {
	userId: string;
	email: string;
	origin: AuthSession.SessionOrigin;
	authToken: string;
	clientLocation: string;
	locale?: string | null;
	inviteCode?: string | null;
	resendUsed?: boolean;
	createdAt: number;
	pendingKey?: string;
}

const IP_AUTHORIZATION_RESEND_DELAY_SECONDS = 30;
const IP_AUTHORIZATION_TICKET_TTL_SECONDS = seconds('15 minutes');
const PENDING_TICKET_LOCK_SECONDS = 10;
const PENDING_TICKET_WAIT_STEPS = 8;
const PENDING_TICKET_WAIT_MS = 250;

export function getTicketCacheKey(ticket: string): string {
	return `ip-auth-ticket-v2:${ticket}`;
}

function getPendingTicketKey(userId: string, ip: string): string {
	return `ip-auth-pending:${userId}:${createHash('sha256').update(ip).digest('hex')}`;
}

async function findPendingTicket(
	cache: ApiContext['services']['cache'],
	user: User,
	pendingKey: string,
): Promise<{ticket: string; payload: IpAuthorizationTicketCache} | null> {
	const ticket = await cache.get<string>(pendingKey);
	if (!ticket) return null;
	const payload = await cache.get<IpAuthorizationTicketCache>(getTicketCacheKey(ticket));
	if (!payload || payload.userId !== user.id.toString() || payload.email !== user.email) return null;
	if (user.passwordLastChangedAt !== null && payload.createdAt < user.passwordLastChangedAt.getTime()) return null;
	return {ticket, payload};
}

function pendingTicketResendIn(payload: IpAuthorizationTicketCache, now: number): number {
	const elapsed = Math.floor((now - payload.createdAt) / 1000);
	if (payload.resendUsed) return Math.max(0, IP_AUTHORIZATION_TICKET_TTL_SECONDS - elapsed);
	return Math.max(0, IP_AUTHORIZATION_RESEND_DELAY_SECONDS - elapsed);
}

async function waitForPendingTicket(
	cache: ApiContext['services']['cache'],
	user: User,
	pendingKey: string,
): Promise<{ticket: string; payload: IpAuthorizationTicketCache} | null> {
	for (let step = 0; step < PENDING_TICKET_WAIT_STEPS; step++) {
		await new Promise((resolve) => setTimeout(resolve, PENDING_TICKET_WAIT_MS));
		const pending = await findPendingTicket(cache, user, pendingKey);
		if (pending) return pending;
	}
	return null;
}

function getTokenCacheKey(token: string): string {
	return `ip-auth-token:${token}`;
}

export function emitLogin(
	user: User,
	ok: boolean,
	details: {failure?: string; mfa?: boolean; newIp?: boolean; method?: LoginMethod} = {},
): void {
	void emitActivity('login', user.id.toString(), {
		user_id: user.id.toString(),
		ok,
		method: details.method ?? 'password',
		failure: details.failure ?? null,
		mfa: details.mfa ?? false,
		new_ip: details.newIp ?? false,
	});
	emitProductEvent('auth.sign_in', {
		user_id: user.id.toString(),
		ok,
		method: details.method ?? 'password',
		failure: details.failure ?? null,
		mfa: details.mfa ?? false,
		new_location: details.newIp ?? false,
	});
}

export async function assertIpAuthorizationNetworkAllowed(ctx: ApiContext, userId: string): Promise<void> {
	if (!ctx.request.blockedNetworkSignIn) return;
	const user = await ctx.services.users.findUnique(createUserID(BigInt(userId)));
	AuthUtility.assertNetworkAllowed(ctx, user);
}

export async function resendIpAuthorization(
	ctx: ApiContext,
	ticket: string,
): Promise<{
	retryAfter?: number;
}> {
	const {cache, email} = ctx.services;
	const cacheKey = getTicketCacheKey(ticket);
	const payload = await cache.get<IpAuthorizationTicketCache>(cacheKey);
	if (!payload) {
		throw InputValidationError.fromCode('ticket', ValidationErrorCodes.INVALID_OR_EXPIRED_AUTHORIZATION_TICKET);
	}
	await assertIpAuthorizationNetworkAllowed(ctx, payload.userId);
	const now = Date.now();
	const secondsSinceCreation = Math.floor((now - payload.createdAt) / 1000);
	if (payload.resendUsed) {
		throw new IpAuthorizationResendLimitExceededError();
	}
	const minDelay = IP_AUTHORIZATION_RESEND_DELAY_SECONDS;
	if (secondsSinceCreation < minDelay) {
		throw new IpAuthorizationResendCooldownError(minDelay - secondsSinceCreation);
	}
	await email.send(
		'ip_authorization',
		payload.email,
		{authorizationToken: payload.authToken, ipAddress: payload.origin.ip, location: payload.clientLocation},
		payload.locale ?? null,
	);
	const ttl = await cache.ttl(cacheKey);
	await cache.set(
		cacheKey,
		{
			...payload,
			resendUsed: true,
		},
		ttl > 0 ? ttl : undefined,
	);
	return {};
}

export async function completeIpAuthorization(
	ctx: ApiContext,
	token: string,
): Promise<{
	token: string;
	user_id: string;
	ticket: string;
}> {
	const {users, cache} = ctx.services;
	const tokenMapping = await cache.get<{
		ticket: string;
	}>(getTokenCacheKey(token));
	if (!tokenMapping?.ticket) {
		throw InputValidationError.fromCode('token', ValidationErrorCodes.INVALID_OR_EXPIRED_AUTHORIZATION_TOKEN);
	}
	const cacheKey = getTicketCacheKey(tokenMapping.ticket);
	const payload = await cache.get<IpAuthorizationTicketCache>(cacheKey);
	if (!payload) {
		throw InputValidationError.fromCode('token', ValidationErrorCodes.INVALID_OR_EXPIRED_AUTHORIZATION_TOKEN);
	}
	const user = await users.findUniqueAssert(createUserID(BigInt(payload.userId)));
	AuthUtility.assertNetworkAllowed(ctx, user);
	if (user.passwordLastChangedAt !== null && payload.createdAt < user.passwordLastChangedAt.getTime()) {
		await cache.delete(cacheKey);
		await cache.delete(getTokenCacheKey(token));
		throw InputValidationError.fromCode('token', ValidationErrorCodes.INVALID_OR_EXPIRED_AUTHORIZATION_TOKEN);
	}
	const repoResult = await ctx.services.users.authorizeIpByToken(token);
	if (!repoResult || repoResult.userId.toString() !== payload.userId) {
		throw InputValidationError.fromCode('token', ValidationErrorCodes.INVALID_OR_EXPIRED_AUTHORIZATION_TOKEN);
	}
	AuthUtility.assertNonBotUser(ctx, user);
	await users.createAuthorizedIp(user, payload.origin.ip);
	const [sessionToken] = await AuthSession.createAuthSession(ctx, {user, origin: payload.origin});
	emitLogin(user, true, {newIp: true});
	await cache.delete(cacheKey);
	await cache.delete(getTokenCacheKey(token));
	if (payload.pendingKey) await cache.delete(payload.pendingKey);
	return {token: sessionToken, user_id: user.id.toString(), ticket: tokenMapping.ticket};
}

export async function login(
	ctx: ApiContext,
	deps: LoginDependencies,
	{data, request, captchaVerified = false}: LoginParams,
): Promise<LoginResult> {
	const {users, cache, rateLimit, email, config} = ctx.services;
	const {inviteService} = deps;
	const skipRateLimits = config.dev.testModeEnabled || config.dev.disableRateLimits;
	const identifier = await resolveLoginIdentifier(ctx, data);
	const invalidCredentials = () =>
		InputValidationError.fromCodes([
			{path: identifier.field, code: identifier.invalidCode},
			{path: 'password', code: identifier.invalidCode},
		]);
	const enforceRateLimits = async (limits: Array<LoginIdentifierRateLimit>) => {
		for (const limit of limits) {
			const result = await rateLimit.checkLimit(limit);
			if (!result.allowed && !skipRateLimits) {
				throw createRateLimitError(result);
			}
		}
	};
	await enforceRateLimits(identifier.rateLimits);
	const clientIp = requireConfiguredClientIp(request, config.proxy);
	const sourceKey = getSameIpDecisionKey(clientIp) ?? clientIp;
	await enforceRateLimits(identifier.sourceRateLimits(sourceKey));
	const ipFailureLimit = {identifier: `login:ip:${sourceKey}`, maxAttempts: 10, windowMs: ms('30 minutes')};
	const ipFailureState = await rateLimit.peekLimit(ipFailureLimit);
	if (!ipFailureState.allowed && !skipRateLimits) {
		throw createRateLimitError(ipFailureState);
	}
	const failureLimit = identifier.failureRateLimit;
	const failureState = failureLimit ? await rateLimit.peekLimit(failureLimit) : null;
	const failureLockout =
		failureLimit && failureState !== null && failureState.remaining === 0 && !skipRateLimits
			? {
					...failureState,
					allowed: false,
					retryAfter: Math.ceil(failureLimit.windowMs / failureLimit.maxAttempts / 1000),
				}
			: null;
	if (failureLockout && ctx.request.blockedNetworkSignIn) {
		throw createRateLimitError(failureLockout);
	}
	const rejectCredentials = async (): Promise<never> => {
		await rateLimit.checkLimit(ipFailureLimit);
		if (failureLimit) {
			await rateLimit.checkLimit(failureLimit);
		}
		if (failureLockout) {
			throw createRateLimitError(failureLockout);
		}
		AuthUtility.assertNetworkAllowed(ctx);
		throw invalidCredentials();
	};
	const user = await identifier.lookup();
	if (!user) {
		if (identifier.invalidCode === ValidationErrorCodes.INVALID_LOGIN_OR_PASSWORD) {
			await verifyPassword({password: data.password, passwordHash: DUMMY_ARGON2_HASH});
		}
		return await rejectCredentials();
	}
	AuthUtility.assertNonBotUser(ctx, user);
	if (!user.passwordHash) {
		await verifyPassword({password: data.password, passwordHash: DUMMY_ARGON2_HASH});
		emitLogin(user, false, {failure: 'no_password'});
		return await rejectCredentials();
	}
	const isMatch = await verifyPassword({
		password: data.password,
		passwordHash: user.passwordHash,
	});
	if (!isMatch) {
		emitLogin(user, false, {failure: 'bad_password'});
		return await rejectCredentials();
	}
	if (failureLockout && !captchaVerified && !(await users.checkIpAuthorized(user.id, clientIp))) {
		throw createRateLimitError(failureLockout);
	}
	const hasMfa =
		user.authenticatorTypes.has(UserAuthenticatorTypes.TOTP) ||
		user.authenticatorTypes.has(UserAuthenticatorTypes.WEBAUTHN);
	if (hasMfa) {
		AuthUtility.assertMfaTicketAllowed(ctx, user);
	}
	const currentUser = hasMfa ? user : await AuthUtility.assertSignInAllowed(ctx, user);
	if (currentUser.traits.has(REGISTRATION_PENDING_APPROVAL_TRAIT)) {
		throw new RegistrationPendingApprovalError();
	}
	if (currentUser.traits.has(REGISTRATION_REJECTED_TRAIT)) {
		throw new RegistrationRejectedError();
	}
	if (currentUser.traits.has(BELOW_MINIMUM_AGE_TRAIT)) {
		throw new AccountBelowMinimumAgeError();
	}
	const isAppStoreReviewer = (currentUser.flags & UserFlags.APP_STORE_REVIEWER) !== 0n;
	let newIp = false;
	if (!hasMfa && !isAppStoreReviewer) {
		const isIpAuthorized = await users.checkIpAuthorized(currentUser.id, clientIp);
		newIp = !isIpAuthorized;
		if (!isIpAuthorized) {
			const instanceConfigRepository = getInstanceConfigRepository();
			const [integrationsConfig, effectiveEmailConfig] = await Promise.all([
				instanceConfigRepository.getInstanceIntegrationsConfig(),
				instanceConfigRepository.getEffectiveEmailConfig(),
			]);
			if (integrationsConfig.email.disable_new_ip_authorization || !effectiveEmailConfig.enabled) {
				await users.createAuthorizedIp(currentUser, clientIp);
			} else {
				const pendingKey = getPendingTicketKey(currentUser.id.toString(), clientIp);
				const lockKey = `${pendingKey}:lock`;
				let pending = await findPendingTicket(cache, currentUser, pendingKey);
				const lockToken = pending ? null : await cache.acquireLock(lockKey, PENDING_TICKET_LOCK_SECONDS);
				if (!pending && !lockToken) {
					pending = await waitForPendingTicket(cache, currentUser, pendingKey);
				}
				if (pending) {
					emitLogin(currentUser, false, {failure: 'ip_authorization_required', newIp: true});
					throw new IpAuthorizationRequiredError({
						ticket: pending.ticket,
						email: currentUser.email!,
						resendAvailableIn: pendingTicketResendIn(pending.payload, Date.now()),
					});
				}
				const ticket = createIpAuthorizationTicket(await RandomUtils.randomString(64));
				const authToken = createIpAuthorizationToken(await RandomUtils.randomString(64));
				const geoipResult = await lookupGeoip(clientIp);
				const clientLocation =
					formatGeoipLocation(geoipResult, currentUser.locale) ??
					getContentMessage('auth.unknown_location', currentUser.locale);
				const cachePayload: IpAuthorizationTicketCache = {
					userId: currentUser.id.toString(),
					email: currentUser.email!,
					origin: AuthSession.resolveSessionOrigin(ctx, request),
					authToken,
					clientLocation,
					locale: currentUser.locale,
					inviteCode: data.invite_code ?? null,
					resendUsed: false,
					createdAt: Date.now(),
					pendingKey,
				};
				const ttlSeconds = IP_AUTHORIZATION_TICKET_TTL_SECONDS;
				await cache.set<IpAuthorizationTicketCache>(getTicketCacheKey(ticket), cachePayload, ttlSeconds);
				await cache.set<string>(pendingKey, ticket, ttlSeconds);
				if (lockToken) await cache.releaseLock(lockKey, lockToken);
				await cache.set<{
					ticket: string;
				}>(`ip-auth-token:${authToken}`, {ticket}, ttlSeconds);
				await users.createIpAuthorizationToken(currentUser.id, authToken, currentUser.email!);
				const sent = await email.send(
					'ip_authorization',
					currentUser.email!,
					{authorizationToken: authToken, ipAddress: clientIp, location: clientLocation},
					currentUser.locale,
				);
				if (!sent) await cache.delete(pendingKey);
				emitLogin(currentUser, false, {failure: 'ip_authorization_required', newIp: true});
				throw new IpAuthorizationRequiredError({
					ticket,
					email: currentUser.email!,
					resendAvailableIn: IP_AUTHORIZATION_RESEND_DELAY_SECONDS,
				});
			}
		}
	}
	if (hasMfa) {
		const webauthnIsSecondFactor = await resolveWebAuthnSecondFactor(ctx, currentUser);
		return await createMfaTicketResponse(ctx, currentUser, webauthnIsSecondFactor);
	}
	if (data.invite_code) {
		try {
			await inviteService.acceptInvite({
				userId: currentUser.id,
				inviteCode: createInviteCode(data.invite_code),
				requestCache: createRequestCache(),
				tierContext: tierContextFromRequest(request),
				ip: clientIp,
			});
		} catch (error) {
			Logger.warn({inviteCode: data.invite_code, error}, 'Failed to auto-join invite on login');
		}
	}
	const [token] = await AuthSession.createAuthSession(ctx, {
		user: currentUser,
		origin: AuthSession.resolveSessionOrigin(ctx, request),
	});
	emitLogin(currentUser, true, {newIp});
	return {
		user_id: currentUser.id.toString(),
		token,
	};
}

function emailLoginRateLimits(emailAddress: string): Array<LoginIdentifierRateLimit> {
	return [{identifier: `login:email:${emailAddress.toLowerCase()}`, maxAttempts: 5, windowMs: ms('15 minutes')}];
}

async function resolveLoginIdentifier(ctx: ApiContext, data: LoginRequest): Promise<LoginIdentifier> {
	const {users} = ctx.services;
	const mode = await getInstanceConfigRepository().getAccountIdentityMode();
	if (mode === AccountIdentityModes.USERNAME) {
		const field = data.email !== undefined ? 'email' : 'login';
		const input = (field === 'email' ? data.email : data.login) ?? '';
		const handle = field === 'email' ? parseOlderAppLoginHandle(ctx, input) : parseLoginHandle(input);
		return {
			field,
			rateLimits: [],
			sourceRateLimits: (sourceKey) => {
				if (!handle) {
					return [{identifier: `login:id-unparsed:${sourceKey}`, maxAttempts: 5, windowMs: ms('15 minutes')}];
				}
				const lowered = handle.username.toLowerCase();
				return [{identifier: `login:id:${lowered}:${sourceKey}`, maxAttempts: 5, windowMs: ms('15 minutes')}];
			},
			failureRateLimit: handle
				? {identifier: `login:id:${handle.username.toLowerCase()}`, maxAttempts: 100, windowMs: ms('1 hour')}
				: null,
			invalidCode: ValidationErrorCodes.INVALID_LOGIN_OR_PASSWORD,
			lookup: async () => (handle ? await findPersonByLoginHandle(users, handle) : null),
		};
	}
	if (data.email !== undefined) {
		const emailAddress = data.email;
		return {
			field: 'email',
			rateLimits: emailLoginRateLimits(emailAddress),
			sourceRateLimits: () => [],
			failureRateLimit: null,
			invalidCode: ValidationErrorCodes.INVALID_EMAIL_OR_PASSWORD,
			lookup: () => users.findByEmail(emailAddress),
		};
	}
	const parsedEmail = EmailType.safeParse(data.login);
	if (!parsedEmail.success) {
		throw InputValidationError.fromCode('login', ValidationErrorCodes.INVALID_EMAIL_FORMAT);
	}
	const emailAddress = parsedEmail.data;
	return {
		field: 'login',
		rateLimits: emailLoginRateLimits(emailAddress),
		sourceRateLimits: () => [],
		failureRateLimit: null,
		invalidCode: ValidationErrorCodes.INVALID_EMAIL_OR_PASSWORD,
		lookup: () => users.findByEmail(emailAddress),
	};
}

function parseOlderAppLoginHandle(ctx: ApiContext, input: string): ParsedLoginHandle | null {
	if (!input.includes('@')) return parseLoginHandle(input);
	const localPart = getLocalPartAtInstance(ctx.services.config, input.trim());
	const username = localPart === null ? null : usernameFromInstanceLocalPart(localPart);
	return username === null ? null : parseLoginHandle(username);
}

const MFA_TICKET_MAX_ATTEMPTS = 5;
const MFA_USER_MAX_ATTEMPTS = 10;

export async function consumeMfaAttempt(
	ctx: ApiContext,
	{userId, ticket, field}: {userId: string; ticket: string; field: string},
): Promise<void> {
	const {cache, rateLimit} = ctx.services;
	const userLimit = await rateLimit.checkLimit({
		identifier: `mfa:user:${userId}`,
		maxAttempts: MFA_USER_MAX_ATTEMPTS,
		windowMs: ms('15 minutes'),
	});
	if (!userLimit.allowed) {
		throw InputValidationError.fromCode(field, ValidationErrorCodes.INVALID_CODE);
	}
	const ticketLimit = await rateLimit.checkLimit({
		identifier: `mfa:ticket:${ticket}`,
		maxAttempts: MFA_TICKET_MAX_ATTEMPTS,
		windowMs: ms('5 minutes'),
	});
	if (!ticketLimit.allowed) {
		await cache.delete(`mfa-ticket:${ticket}`);
		throw InputValidationError.fromCode(field, ValidationErrorCodes.INVALID_CODE);
	}
}

export async function loginMfaTotp(
	ctx: ApiContext,
	{code, ticket, request, ssoLinks}: LoginMfaTotpParams,
): Promise<LoginTokenResult> {
	const user = await requireMfaTicketUser(ctx, ticket);
	const hasTotp = Boolean(user.totpSecret) && user.authenticatorTypes.has(UserAuthenticatorTypes.TOTP);
	if (!hasTotp && !(await AuthMfa.hasUnconsumedBackupCodes(ctx, user.id))) {
		throw InputValidationError.fromCode('code', ValidationErrorCodes.TOTP_NOT_ENABLED);
	}
	await consumeMfaAttempt(ctx, {userId: user.id.toString(), ticket, field: 'code'});
	const isValid = await AuthMfa.verifyMfaCode(ctx, {
		userId: user.id,
		mfaSecret: hasTotp ? user.totpSecret : null,
		code,
		allowBackup: true,
	});
	if (!isValid) {
		throw InputValidationError.fromCode('code', ValidationErrorCodes.INVALID_CODE);
	}
	const [token] = await completeMfaLogin(ctx, user, ticket, request, ssoLinks);
	return {user_id: user.id.toString(), token};
}

export async function createLoginSession(
	ctx: ApiContext,
	user: User,
	request: Request,
	authMethod?: 'sso',
): Promise<[token: string, AuthSessionModel]> {
	return AuthSession.createAuthSession(ctx, {user, origin: AuthSession.resolveSessionOrigin(ctx, request), authMethod});
}

export async function completeMfaLogin(
	ctx: ApiContext,
	user: User,
	ticket: string,
	request: Request,
	ssoLinks: SsoPendingLinks,
): Promise<[token: string, AuthSessionModel]> {
	const {cache, rateLimit} = ctx.services;
	const {user: sessionUser, authMethod} = await ssoLinks.completePendingLink(
		await applyPendingRecovery(ctx, user, ticket),
		ticket,
	);
	await cache.delete(`mfa-ticket:${ticket}`);
	await rateLimit.resetLimit(`mfa:ticket:${ticket}`);
	await rateLimit.resetLimit(`mfa:user:${user.id}`);
	const session = await createLoginSession(ctx, sessionUser, request, authMethod);
	emitLogin(sessionUser, true, {mfa: true});
	return session;
}

export async function loginMfaWebAuthn(
	ctx: ApiContext,
	{response, challenge, ticket, request, ssoLinks}: LoginMfaWebAuthnParams,
): Promise<LoginTokenResult> {
	const user = await requireMfaTicketUser(ctx, ticket);
	if (!(await resolveWebAuthnSecondFactor(ctx, user))) {
		throw new MfaNotEnabledError();
	}
	await consumeMfaAttempt(ctx, {userId: user.id.toString(), ticket, field: 'ticket'});
	await AuthMfa.verifyWebAuthnAuthentication(ctx, user.id, response, challenge, 'mfa', ticket);
	const [token] = await completeMfaLogin(ctx, user, ticket, request, ssoLinks);
	return {user_id: user.id.toString(), token};
}

export async function createMfaTicketResponse(
	ctx: ApiContext,
	user: User,
	webauthnIsSecondFactor: boolean,
): Promise<LoginMfaResult> {
	const {cache} = ctx.services;
	const ticket = createMfaTicket(await RandomUtils.randomString(64));
	await cache.set(`mfa-ticket:${ticket}`, user.id.toString(), seconds('5 minutes'));
	const hasTotp = user.authenticatorTypes.has(UserAuthenticatorTypes.TOTP);
	const hasBackupCodes = await AuthMfa.hasUnconsumedBackupCodes(ctx, user.id);
	const allowedMethods: Array<string> = [];
	if (hasTotp) allowedMethods.push('totp');
	if (webauthnIsSecondFactor) allowedMethods.push('webauthn');
	if (hasBackupCodes) allowedMethods.push('backup_codes');
	return {
		mfa: true,
		ticket,
		allowed_methods: allowedMethods,
		totp: hasTotp,
		webauthn: webauthnIsSecondFactor,
		backup_codes: hasBackupCodes,
	};
}

export async function requireMfaTicketUser(ctx: ApiContext, ticket: string, expectedUserId?: string): Promise<User> {
	const userId = await ctx.services.cache.get<string>(`mfa-ticket:${ticket}`);
	if (!userId || (expectedUserId !== undefined && userId !== expectedUserId)) {
		throw InputValidationError.fromCode('ticket', ValidationErrorCodes.SESSION_TIMEOUT);
	}
	const user = await ctx.services.users.findUniqueAssert(createUserID(BigInt(userId)));
	AuthUtility.assertNonBotUser(ctx, user);
	return user;
}

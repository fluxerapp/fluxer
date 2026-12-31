// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {Config} from '@app/api/Config';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {getRequestClientIp} from '@app/api/utils/RequestClientIp';
import {readRequestJsonBody} from '@app/api/utils/RequestJsonBody';
import {constantTimeEquals} from '@app/api/utils/SecretHash';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {RateLimitError} from '@fluxer/errors/src/domains/core/RateLimitError';
import {getSameIpDecisionKey, parseIpAddress} from '@fluxer/ip_utils/src/IpAddress';
import type {
	BucketConfig,
	IRateLimitService,
	RateLimitResult,
	RateLimitScope,
} from '@pkgs/rate_limit/src/IRateLimitService';
import type {Context, MiddlewareHandler} from 'hono';
import {createMiddleware} from 'hono/factory';

type AccountType = 'user' | 'bot' | 'webhook';

export interface RouteRateLimitConfig {
	bucket: string;
	config: BucketConfig;
	scope?: RateLimitScope;
	trustForwardedClientIp?: boolean;
	emailBucket?: {
		bucket: string;
		config: BucketConfig;
	};
}

const TEST_ENABLE_RATE_LIMITS_HEADER = 'x-fluxer-test-enable-rate-limits';
const INTERNAL_KEY_HEADER = 'x-fluxer-internal-key';
const FORWARDED_CLIENT_IP_HEADER = 'x-fluxer-client-ip';

export function shouldEnforceRateLimits(ctx: Context<HonoEnv>): boolean {
	if (!Config.dev.testModeEnabled) {
		return !Config.dev.disableRateLimits;
	}
	return ctx.req.header(TEST_ENABLE_RATE_LIMITS_HEADER) === 'true';
}

function getAccountType(ctx: Context<HonoEnv>): AccountType {
	const user = ctx.get('user');
	if (!user) {
		const params = ctx.req.param();
		if ('token' in params && 'webhook_id' in params) {
			return 'webhook';
		}
		return 'user';
	}
	if (user.isBot) {
		return 'bot';
	}
	return 'user';
}

function shouldShowHeadersOnSuccess(accountType: AccountType): boolean {
	return accountType === 'bot' || accountType === 'webhook';
}

function isTrustedCallerForBucket(ctx: Context<HonoEnv>, bucket: string): boolean {
	const providedKey = ctx.req.header(INTERNAL_KEY_HEADER);
	if (!providedKey) return false;
	let trusted = false;
	for (const caller of Config.internal.trustedCallers) {
		if (!caller.buckets.includes(bucket)) continue;
		if (constantTimeEquals(caller.key, providedKey)) trusted = true;
	}
	return trusted;
}

export function getTrustedForwardedClientIp(ctx: Context<HonoEnv>, bucket: string): string | null {
	if (!isTrustedCallerForBucket(ctx, bucket)) return null;
	const rawHeader = ctx.req.header(FORWARDED_CLIENT_IP_HEADER);
	const headerValue = rawHeader?.split(',', 1)[0].trim();
	if (!headerValue) return null;
	return parseIpAddress(headerValue)?.normalized ?? null;
}

function getForwardedClientIdentifier(ctx: Context<HonoEnv>, bucket: string): string | null {
	const clientIp = getTrustedForwardedClientIp(ctx, bucket);
	if (!clientIp) return null;
	return `ip:${getSameIpDecisionKey(clientIp) ?? clientIp}`;
}

function getClientIdentifier(ctx: Context<HonoEnv>, routeConfig: RouteRateLimitConfig): string {
	const principal = ctx.get('adminServicePrincipal');
	if (principal) return `admin-service:${principal.name}`;
	const user = ctx.get('user');
	if (user?.id) {
		const tokenType = ctx.get('authTokenType') ?? 'session';
		if (tokenType === 'bearer') {
			return `user:${user.id}:bearer:${ctx.get('oauthBearerApplicationId') ?? 'unknown'}`;
		}
		return `user:${user.id}:${tokenType}`;
	}
	if (routeConfig.trustForwardedClientIp) {
		const forwardedIdentifier = getForwardedClientIdentifier(ctx, routeConfig.bucket);
		if (forwardedIdentifier) return forwardedIdentifier;
	}
	const ip = getRequestClientIp(ctx);
	if (!ip) return 'internal';
	return `ip:${getSameIpDecisionKey(ip) ?? ip}`;
}

async function getRequestEmailIdentifier(ctx: Context<HonoEnv>): Promise<string | null> {
	const body = await readRequestJsonBody(ctx.req);
	if (!body.parsed || typeof body.value !== 'object' || body.value === null) return null;
	const email = Reflect.get(body.value, 'email');
	if (typeof email !== 'string') return null;
	const normalizedEmail = email.trim().toLowerCase();
	if (!normalizedEmail) return null;
	return `email:${createHash('sha256').update(normalizedEmail).digest('hex').slice(0, 32)}`;
}

function getGlobalRateLimit(ctx: Context<HonoEnv>): number {
	const user = ctx.get('user');
	if (user?.flags && (user.flags & UserFlags.HIGH_GLOBAL_RATE_LIMIT) !== 0n) {
		return 1200;
	}
	return 50;
}

function resolveBucketParams(bucket: string, ctx: Context<HonoEnv>): string {
	let resolved = bucket;
	const params = ctx.req.param();
	for (const [key, value] of Object.entries(params)) {
		resolved = resolved.replace(`:${key}`, String(value));
	}
	return resolved;
}

function resolveBucket(bucket: string, clientId: string, ctx: Context<HonoEnv>): string {
	return `${clientId}:${resolveBucketParams(bucket, ctx)}`;
}

function getBucketHash(bucket: string): string {
	return createHash('sha256').update(bucket).digest('hex').slice(0, 16);
}

function formatRateLimitSeconds(value: number): string {
	const clampedValue = Number.isFinite(value) && value > 0 ? value : 0;
	const rounded = Math.round(clampedValue * 1000) / 1000;
	return rounded.toFixed(3).replace(/\.?0+$/, '');
}

function setRateLimitHeaders(ctx: Context<HonoEnv>, result: RateLimitResult, bucketHash: string): void {
	ctx.header('X-RateLimit-Limit', result.limit.toString());
	ctx.header('X-RateLimit-Remaining', result.remaining.toString());
	ctx.header('X-RateLimit-Reset', Math.floor(result.resetTime.getTime() / 1000).toString());
	ctx.header('X-RateLimit-Reset-After', formatRateLimitSeconds(result.resetAfterDecimal));
	ctx.header('X-RateLimit-Bucket', bucketHash);
}

function getRetryAfterSeconds(result: RateLimitResult): number {
	if (result.retryAfter !== undefined) {
		return result.retryAfter;
	}
	if (result.retryAfterDecimal !== undefined) {
		return Math.max(1, Math.ceil(result.retryAfterDecimal));
	}
	return Math.max(1, Math.ceil((result.resetTime.getTime() - Date.now()) / 1000));
}

function bucketRateLimitError(result: RateLimitResult, bucketHash: string | undefined, scope: RateLimitScope) {
	return new RateLimitError({
		retryAfter: getRetryAfterSeconds(result),
		retryAfterDecimal: result.retryAfterDecimal,
		limit: result.limit,
		resetTime: result.resetTime,
		resetAfterDecimal: result.resetAfterDecimal,
		bucketHash,
		scope,
	});
}

function enforcingRateLimitService(ctx: Context<HonoEnv>): IRateLimitService | null {
	if (!shouldEnforceRateLimits(ctx)) return null;
	const user = ctx.get('user');
	if (user?.flags && (user.flags & UserFlags.RATE_LIMIT_BYPASS) !== 0n) return null;
	return ctx.get('rateLimitService') ?? null;
}

export async function chargeRouteRateLimit(
	ctx: Context<HonoEnv>,
	routeConfig: RouteRateLimitConfig,
	cost: number,
): Promise<void> {
	if (cost <= 0) return;
	const rateLimitService = enforcingRateLimitService(ctx);
	if (!rateLimitService) return;
	const bucket = resolveBucket(routeConfig.bucket, getClientIdentifier(ctx, routeConfig), ctx);
	const results = await Promise.all(
		Array.from({length: cost}, () => rateLimitService.checkBucketLimit(bucket, routeConfig.config)),
	);
	const denied = results.find((result) => !result.allowed);
	if (denied) throw bucketRateLimitError(denied, getBucketHash(routeConfig.bucket), routeConfig.scope ?? 'user');
}

export async function chargeSharedRouteRateLimit(
	ctx: Context<HonoEnv>,
	routeConfig: RouteRateLimitConfig,
): Promise<void> {
	const rateLimitService = enforcingRateLimitService(ctx);
	if (!rateLimitService) return;
	const result = await rateLimitService.checkBucketLimit(
		resolveBucketParams(routeConfig.bucket, ctx),
		routeConfig.config,
	);
	if (!result.allowed) throw bucketRateLimitError(result, getBucketHash(routeConfig.bucket), 'shared');
}

interface RateLimitMiddlewareOptions {
	skipRouteLimit?: (ctx: Context<HonoEnv>) => Promise<boolean>;
}

export function RateLimitMiddleware(
	routeConfig: RouteRateLimitConfig,
	options: RateLimitMiddlewareOptions = {},
): MiddlewareHandler<HonoEnv> {
	const routeBucketHash = getBucketHash(routeConfig.bucket);
	const emailBucketHash = routeConfig.emailBucket ? getBucketHash(routeConfig.emailBucket.bucket) : undefined;
	return createMiddleware<HonoEnv>(async (ctx, next) => {
		const rateLimitService = enforcingRateLimitService(ctx);
		if (!rateLimitService) {
			await next();
			return;
		}
		const accountType = getAccountType(ctx);
		const showHeaders = shouldShowHeadersOnSuccess(accountType);
		const clientId = getClientIdentifier(ctx, routeConfig);
		if (!routeConfig.config.exemptFromGlobal) {
			const globalLimit = getGlobalRateLimit(ctx);
			const globalResult = await rateLimitService.checkGlobalLimit(clientId, globalLimit);
			if (!globalResult.allowed) {
				throw new RateLimitError({
					global: true,
					retryAfter: getRetryAfterSeconds(globalResult),
					retryAfterDecimal: globalResult.retryAfterDecimal,
					limit: globalResult.limit,
					resetTime: globalResult.resetTime,
					resetAfterDecimal: globalResult.resetAfterDecimal,
					scope: 'global',
				});
			}
		}
		if (options.skipRouteLimit && (await options.skipRouteLimit(ctx))) {
			await next();
			return;
		}
		const bucket = resolveBucket(routeConfig.bucket, clientId, ctx);
		const bucketResult = await rateLimitService.checkBucketLimit(bucket, routeConfig.config);
		if (!bucketResult.allowed) {
			throw bucketRateLimitError(bucketResult, routeBucketHash, routeConfig.scope ?? 'user');
		}
		const emailBucketConfig = routeConfig.emailBucket;
		if (emailBucketConfig) {
			const emailIdentifier = await getRequestEmailIdentifier(ctx);
			if (emailIdentifier) {
				const emailBucketResult = await rateLimitService.checkBucketLimit(
					resolveBucket(emailBucketConfig.bucket, emailIdentifier, ctx),
					emailBucketConfig.config,
				);
				if (!emailBucketResult.allowed) {
					throw bucketRateLimitError(emailBucketResult, emailBucketHash, 'shared');
				}
			}
		}
		if (showHeaders) {
			setRateLimitHeaders(ctx, bucketResult, routeBucketHash);
		}
		await next();
	});
}

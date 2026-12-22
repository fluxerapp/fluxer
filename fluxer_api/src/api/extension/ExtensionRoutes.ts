// SPDX-License-Identifier: AGPL-3.0-or-later

import {recordAdminWrite} from '@app/api/admin/AdminAuditRecorder';
import {requireSudoMode} from '@app/api/auth/services/SudoVerificationService';
import {Config} from '@app/api/Config';
import {applyExtensionEffects, parseExtensionEffects} from '@app/api/extension/ExtensionEffects';
import {type Extension, type ExtensionRoute, getExtensions, requestExtension} from '@app/api/extension/Extensions';
import {Logger} from '@app/api/Logger';
import {requireAdminACL} from '@app/api/middleware/AdminMiddleware';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {SudoModeMiddleware} from '@app/api/middleware/SudoModeMiddleware';
import type {User} from '@app/api/models/User';
import type {AuthTokenType, HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {resolvePurchaseEligibility, tierContextFrom} from '@app/api/user/AccountTier';
import {lookupGeoip} from '@app/api/utils/IpUtils';
import {parseUntrustedJson} from '@app/api/utils/LosslessJsonParser';
import {getRequestClientIp} from '@app/api/utils/RequestClientIp';
import {stripApiPrefix} from '@app/api/utils/RequestPathUtils';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';
import {SudoVerificationSchema} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import type {Context, MiddlewareHandler} from 'hono';
import type {ContentfulStatusCode, StatusCode} from 'hono/utils/http-status';
import {z} from 'zod';

const REPLY_HEADERS = ['content-type', 'content-disposition', 'cache-control', 'location'] as const;

const ReplySchema = z.object({
	status: z.number().int().min(200).max(599),
	body: z.unknown().optional(),
	body_base64: z.string().optional(),
	headers: z.record(z.string(), z.string()).default({}),
	effects: z.unknown().optional(),
	audit: z
		.object({
			action: z.string().regex(/^[a-z0-9_]{1,64}$/),
			target_type: z.string().min(1).max(64),
			target_id: z
				.string()
				.regex(/^\d{1,20}$/)
				.nullable(),
			access: z.enum(['read', 'write']),
			metadata: z.record(z.string(), z.string()).default({}),
		})
		.optional(),
	validation: z
		.array(
			z.object({
				path: z.string().min(1),
				code: z.enum(ValidationErrorCodes),
				variables: z.record(z.string(), z.unknown()).optional(),
			}),
		)
		.min(1)
		.optional(),
});

async function readForwardedBody(
	ctx: Context<HonoEnv>,
	route: ExtensionRoute,
): Promise<{body: unknown; rawBody: string | null}> {
	if (route.method === 'GET') return {body: null, rawBody: null};
	const bytes = new Uint8Array(await ctx.req.arrayBuffer());
	if (route.rawBody) return {body: null, rawBody: Buffer.from(bytes).toString('base64')};
	const text = new TextDecoder().decode(bytes);
	if (text.trim() === '') return {body: null, rawBody: null};
	try {
		return {body: parseUntrustedJson(text), rawBody: null};
	} catch {
		throw InputValidationError.fromCode('body', ValidationErrorCodes.INVALID_FORMAT);
	}
}

function readForwardedHeaders(ctx: Context<HonoEnv>, route: ExtensionRoute): Record<string, string> {
	const headers: Record<string, string> = {};
	for (const name of route.forwardHeaders) {
		const value = ctx.req.header(name);
		if (value !== undefined) headers[name] = value;
	}
	const reason = ctx.req.header('x-audit-log-reason');
	if (route.auth === 'admin' && reason !== undefined) headers['x-audit-log-reason'] = reason;
	return headers;
}

async function buildRequestContext(ctx: Context<HonoEnv>) {
	const ip = getRequestClientIp(ctx);
	const geoip = ip ? await lookupGeoip(ip) : null;
	return {
		ip,
		country: geoip?.countryCode ?? null,
		region: geoip?.regionCode ?? null,
		request_id: ctx.get('requestId') ?? null,
		ua: ctx.req.header('user-agent') ?? null,
		locale: ctx.get('requestLocale') ?? null,
	};
}

function forwardedTokenType(tokenType: AuthTokenType | undefined): {token_type?: 'session' | 'bearer' | 'bot'} {
	return tokenType === 'session' || tokenType === 'bearer' || tokenType === 'bot' ? {token_type: tokenType} : {};
}

function forwardedUser(ctx: Context<HonoEnv>, user: User | undefined) {
	if (!user) return null;
	const eligibility = resolvePurchaseEligibility(user);
	return {
		id: user.id.toString(),
		flags: user.flags.toString(),
		locale: user.locale,
		...forwardedTokenType(ctx.get('authTokenType')),
		purchase_blocked: eligibility.allowed ? null : eligibility.blocked,
		capabilities: [...tierContextFrom(ctx).capabilities],
	};
}

function forwardedAdmin(ctx: Context<HonoEnv>, route: ExtensionRoute) {
	if (route.auth !== 'admin') return null;
	return {
		id: ctx.get('adminUserId').toString(),
		acls: [...(ctx.get('adminUserAcls') ?? [])],
		api_key_id: ctx.get('adminApiKeyId')?.toString() ?? null,
	};
}

function buildResponse(ctx: Context<HonoEnv>, reply: z.infer<typeof ReplySchema>): Response {
	const headers = new Headers();
	for (const name of REPLY_HEADERS) {
		const value = reply.headers[name];
		if (value !== undefined) headers.set(name, value);
	}
	const status = reply.status as StatusCode;
	if (reply.body_base64 !== undefined) {
		return new Response(Buffer.from(reply.body_base64, 'base64'), {status, headers});
	}
	if (reply.body === undefined || reply.body === null) {
		return ctx.body(null, status, Object.fromEntries(headers));
	}
	return ctx.json(reply.body, status as ContentfulStatusCode, Object.fromEntries(headers));
}

const SUDO_FIELDS = Object.keys(SudoVerificationSchema.shape);

async function verifySudo(ctx: Context<HonoEnv>, user: User | undefined, body: unknown): Promise<unknown> {
	const parsed = SudoVerificationSchema.safeParse(body ?? {});
	if (!user || !parsed.success) {
		throw InputValidationError.fromCode('body', ValidationErrorCodes.INVALID_FORMAT);
	}
	await requireSudoMode(ctx, user, parsed.data);
	if (body === null || typeof body !== 'object' || Array.isArray(body)) return body;
	return Object.fromEntries(Object.entries(body).filter(([key]) => !SUDO_FIELDS.includes(key)));
}

function forwardHandler(extension: Extension, route: ExtensionRoute): MiddlewareHandler<HonoEnv> {
	return async (ctx) => {
		const user = ctx.get('user') as User | undefined;
		const read = await readForwardedBody(ctx, route);
		const body = route.sudo ? await verifySudo(ctx, user, read.body) : read.body;
		const rawBody = read.rawBody;
		const raw = await requestExtension(extension, {
			v: 1,
			op: 'http',
			route: `${route.method} ${route.path}`,
			path: stripApiPrefix(ctx.req.path),
			params: ctx.req.param(),
			query: ctx.req.query(),
			body,
			raw_body: rawBody,
			headers: readForwardedHeaders(ctx, route),
			user: route.auth === 'none' ? null : forwardedUser(ctx, user),
			admin: forwardedAdmin(ctx, route),
			ctx: await buildRequestContext(ctx),
		});
		const parsed = ReplySchema.safeParse(raw);
		if (!parsed.success) {
			Logger.warn({extension: extension.name, route: route.path}, '[hooks] invalid reply');
			throw new ServiceUnavailableError();
		}
		const reply = parsed.data;
		if (reply.validation) {
			throw InputValidationError.fromCodes(reply.validation);
		}
		if (route.auth === 'admin' && !reply.audit && reply.status < 400) {
			Logger.warn({extension: extension.name, route: route.path}, '[hooks] admin reply without an audit entry');
			throw new ServiceUnavailableError();
		}
		let effects: ReturnType<typeof parseExtensionEffects>;
		try {
			effects = parseExtensionEffects(extension, reply.effects);
		} catch (error) {
			Logger.warn({error, extension: extension.name, route: route.path}, '[hooks] effects refused');
			throw new ServiceUnavailableError();
		}
		await applyExtensionEffects(extension, effects, {
			apiContext: ctx.get('apiContext'),
			requestUser: route.auth === 'user' ? user : undefined,
			...(route.auth === 'admin'
				? {adminUserId: ctx.get('adminUserId'), auditLogReason: ctx.get('auditLogReason') ?? null}
				: {}),
		});
		if (reply.audit) {
			await recordAdminWrite(ctx, {
				targetType: reply.audit.target_type,
				targetId: BigInt(reply.audit.target_id ?? '0'),
				action: reply.audit.action,
				metadata: {...reply.audit.metadata, access: reply.audit.access, extension: extension.name},
			});
		}
		return buildResponse(ctx, reply);
	};
}

function warnUntrustedForwardedClientIp(extension: Extension, route: ExtensionRoute): void {
	const bucket = route.rateLimit?.trustForwardedClientIp ? route.rateLimit.bucket : null;
	if (!bucket || Config.internal.trustedCallers.some((caller) => caller.buckets.includes(bucket))) return;
	Logger.warn(
		{extension: extension.name, route: route.path, bucket},
		'[hooks] no trusted caller may pass a client address for this route, so it is rate limited by the caller address',
	);
}

export function registerExtensionRoutes(app: Pick<HonoApp, 'on'>): void {
	for (const extension of getExtensions()) {
		for (const route of extension.routes) {
			warnUntrustedForwardedClientIp(extension, route);
			const middlewares: Array<MiddlewareHandler<HonoEnv>> = [];
			if (route.rateLimit) middlewares.push(RateLimitMiddleware(route.rateLimit));
			if (route.extraRateLimit) middlewares.push(RateLimitMiddleware(route.extraRateLimit));
			if (route.auth === 'user') middlewares.push(LoginRequired, DefaultUserOnly);
			if (route.sudo) middlewares.push(SudoModeMiddleware);
			if (route.auth === 'admin' && route.acl) middlewares.push(requireAdminACL(route.acl));
			app.on(route.method, [route.path], ...middlewares, forwardHandler(extension, route));
		}
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {Logger} from '@app/api/Logger';
import type {RouteRateLimitConfig} from '@app/api/middleware/RateLimitMiddleware';
import {readOptionalEnv} from '@app/api/utils/IntegerOptions';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';
import type {INatsConnectionManager} from '@pkgs/nats/src/INatsConnectionManager';
import {NatsConnectionManager} from '@pkgs/nats/src/NatsConnectionManager';
import {z} from 'zod';

const EXTENSION_EFFECT_TYPES = [
	'user.age_assurance',
	'user.premium_source',
	'user.badges',
	'user.extension_data',
	'user.dispatch',
	'user.system_dm',
	'user.purchase_hold',
	'user.badge_visibility',
	'email.send',
	'gift_code.issue',
	'gift_code.reverse',
	'gift_code.restore',
	'admin_audit.record',
	'admin_audit.redact',
] as const;
export type ExtensionEffectType = (typeof EXTENSION_EFFECT_TYPES)[number];

const EXTENSION_LIFECYCLE_OPS = [
	'user.export',
	'user.delete',
	'user.retention',
	'billing.event',
	'billing.checkout',
	'billing.document',
	'billing.owner',
	'billing.dispute',
	'premium.state',
] as const;
type ExtensionLifecycleOp = (typeof EXTENSION_LIFECYCLE_OPS)[number];

const HEADER_NAME = z
	.string()
	.regex(/^[a-z0-9-]+$/)
	.refine((name) => !['cookie', 'host', 'content-length', 'x-forwarded-for'].includes(name));

const RateLimitSchema = z.object({
	bucket: z.string().regex(/^ext:[a-z0-9_:.-]+$/),
	limit: z.number().int().positive(),
	window_s: z.number().int().positive(),
	fail_closed: z.boolean().default(false),
	exempt_from_global: z.boolean().default(false),
	trust_forwarded_client_ip: z.boolean().default(false),
	email_bucket: z
		.object({
			bucket: z.string().regex(/^ext:[a-z0-9_:.-]+$/),
			limit: z.number().int().positive(),
			window_s: z.number().int().positive(),
			fail_closed: z.boolean().default(false),
		})
		.optional(),
});

function toRouteRateLimit(rateLimit: z.infer<typeof RateLimitSchema> | undefined): RouteRateLimitConfig | null {
	if (!rateLimit) return null;
	return {
		bucket: rateLimit.bucket,
		config: {
			limit: rateLimit.limit,
			windowMs: rateLimit.window_s * 1000,
			exemptFromGlobal: rateLimit.exempt_from_global,
		},
		trustForwardedClientIp: rateLimit.trust_forwarded_client_ip,
		...(rateLimit.email_bucket
			? {
					emailBucket: {
						bucket: rateLimit.email_bucket.bucket,
						config: {
							limit: rateLimit.email_bucket.limit,
							windowMs: rateLimit.email_bucket.window_s * 1000,
						},
					},
				}
			: {}),
	};
}

const RouteSchema = z
	.object({
		method: z.enum(['GET', 'POST', 'PUT', 'PATCH', 'DELETE']),
		path: z.string().regex(/^\/[A-Za-z0-9@._~:/-]*$/),
		auth: z.enum(['user', 'optional', 'admin', 'none']),
		acl: z.string().min(1).optional(),
		sudo: z.boolean().default(false),
		forward_headers: z.array(HEADER_NAME).default([]),
		raw_body: z.boolean().default(false),
		rate_limit: RateLimitSchema.optional(),
		extra_rate_limit: RateLimitSchema.optional(),
	})
	.refine((route) => (route.auth === 'admin') === (route.acl !== undefined), {
		message: 'admin routes need an acl and other routes take none',
	})
	.refine((route) => !route.sudo || route.auth === 'user', {message: 'only user routes can ask for sudo mode'})
	.refine((route) => !route.extra_rate_limit || route.rate_limit !== undefined, {
		message: 'an extra rate limit needs a rate limit',
	})
	.refine((route) => !route.extra_rate_limit || route.extra_rate_limit.bucket !== route.rate_limit?.bucket, {
		message: 'an extra rate limit needs its own bucket',
	});

const ExtensionSchema = z.object({
	name: z.string().regex(/^[a-z][a-z0-9_-]*$/),
	subject: z.string().min(1),
	effects_subject: z.string().min(1).optional(),
	timeout_ms: z.number().int().positive().max(60_000).default(10_000),
	effects: z.array(z.enum(EXTENSION_EFFECT_TYPES)).default([]),
	lifecycle: z.array(z.enum(EXTENSION_LIFECYCLE_OPS)).default([]),
	user_fields: z.array(z.string().regex(/^[a-z][a-z0-9_]*$/)).default([]),
	billing_metadata_flags: z.array(z.string().regex(/^[a-z][a-z0-9_]*$/)).default([]),
	dispatch_events: z.array(z.string().regex(/^[A-Z][A-Z0-9_]*$/)).default([]),
	admin_read_actions: z.array(z.string().regex(/^[a-z][a-z0-9_]*$/)).default([]),
	routes: z.array(RouteSchema).default([]),
});

export interface ExtensionRoute {
	method: z.infer<typeof RouteSchema>['method'];
	path: string;
	auth: 'user' | 'optional' | 'admin' | 'none';
	acl: string | null;
	sudo: boolean;
	forwardHeaders: ReadonlyArray<string>;
	rawBody: boolean;
	rateLimit: RouteRateLimitConfig | null;
	extraRateLimit: RouteRateLimitConfig | null;
}

export interface Extension {
	name: string;
	subject: string;
	effectsSubject: string | null;
	timeoutMs: number;
	effects: ReadonlySet<ExtensionEffectType>;
	lifecycle: ReadonlySet<ExtensionLifecycleOp>;
	userFields: ReadonlyArray<string>;
	billingMetadataFlags: ReadonlyArray<string>;
	dispatchEvents: ReadonlySet<string>;
	adminReadActions: ReadonlyArray<string>;
	routes: ReadonlyArray<ExtensionRoute>;
	failClosedBuckets: ReadonlyArray<string>;
}

function parseExtensions(raw: string | undefined): Array<Extension> {
	if (raw === undefined || raw.trim() === '') return [];
	const parsed = z.array(ExtensionSchema).safeParse(JSON.parse(raw));
	if (!parsed.success) {
		throw new Error(`FLUXER_API_EXTENSIONS is not valid: ${parsed.error.message}`);
	}
	const names = new Set<string>();
	return parsed.data.map((extension) => {
		if (names.has(extension.name)) {
			throw new Error(`FLUXER_API_EXTENSIONS lists ${extension.name} more than once`);
		}
		names.add(extension.name);
		return {
			name: extension.name,
			subject: extension.subject,
			effectsSubject: extension.effects_subject ?? null,
			timeoutMs: extension.timeout_ms,
			effects: new Set(extension.effects),
			lifecycle: new Set(extension.lifecycle),
			userFields: extension.user_fields,
			billingMetadataFlags: extension.billing_metadata_flags,
			dispatchEvents: new Set(extension.dispatch_events),
			adminReadActions: extension.admin_read_actions,
			routes: extension.routes.map((route) => ({
				method: route.method,
				path: route.path,
				auth: route.auth,
				acl: route.acl ?? null,
				sudo: route.sudo,
				forwardHeaders: route.forward_headers,
				rawBody: route.raw_body,
				rateLimit: toRouteRateLimit(route.rate_limit),
				extraRateLimit: toRouteRateLimit(route.extra_rate_limit),
			})),
			failClosedBuckets: extension.routes.flatMap((route) =>
				[route.rate_limit, route.extra_rate_limit].flatMap((rateLimit) => [
					...(rateLimit?.fail_closed ? [rateLimit.bucket] : []),
					...(rateLimit?.email_bucket?.fail_closed ? [rateLimit.email_bucket.bucket] : []),
				]),
			),
		};
	});
}

let extensions: ReadonlyArray<Extension> | undefined;

export function getExtensions(): ReadonlyArray<Extension> {
	extensions ??= parseExtensions(readOptionalEnv('FLUXER_API_EXTENSIONS'));
	return extensions;
}

export function getExtension(name: string): Extension | null {
	return getExtensions().find((extension) => extension.name === name) ?? null;
}

export function extensionsWithLifecycle(op: ExtensionLifecycleOp): ReadonlyArray<Extension> {
	return getExtensions().filter((extension) => extension.lifecycle.has(op));
}

export function extensionHandlesPaymentDisputes(): boolean {
	return extensionsWithLifecycle('billing.dispute').length > 0;
}

export function extensionsWithEffect(type: ExtensionEffectType): ReadonlyArray<Extension> {
	return getExtensions().filter((extension) => extension.effects.has(type));
}

export function isExtensionBillingObject(metadata: Readonly<Record<string, string>> | null | undefined): boolean {
	if (!metadata) return false;
	return getExtensions().some((extension) => extension.billingMetadataFlags.some((flag) => metadata[flag] === 'true'));
}

let connectionManager: INatsConnectionManager | undefined;

export function getExtensionConnectionManager(): INatsConnectionManager {
	connectionManager ??= new NatsConnectionManager({
		url: Config.nats.coreUrl,
		token: Config.nats.authToken || undefined,
		name: 'fluxer-api-extensions',
	});
	return connectionManager;
}

const textEncoder = new TextEncoder();
const textDecoder = new TextDecoder();

export async function requestExtension(extension: Extension, payload: unknown): Promise<unknown> {
	const manager = getExtensionConnectionManager();
	try {
		if (manager.isClosed()) await manager.connect();
		const reply = await manager
			.getConnection()
			.request(extension.subject, textEncoder.encode(JSON.stringify(payload)), {timeout: extension.timeoutMs});
		return JSON.parse(textDecoder.decode(reply.data));
	} catch (error) {
		Logger.warn({error, extension: extension.name}, '[hooks] request failed');
		throw new ServiceUnavailableError();
	}
}

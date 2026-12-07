// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {Logger} from '@app/api/Logger';
import type {RouteRateLimitConfig} from '@app/api/middleware/RateLimitMiddleware';
import {readOptionalEnv} from '@app/api/utils/IntegerOptions';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';
import type {INatsConnectionManager} from '@pkgs/nats/src/INatsConnectionManager';
import {NatsConnectionManager} from '@pkgs/nats/src/NatsConnectionManager';
import {z} from 'zod';

const EXTENSION_EFFECT_TYPES = ['user.age_assurance'] as const;
type ExtensionEffectType = (typeof EXTENSION_EFFECT_TYPES)[number];

const EXTENSION_LIFECYCLE_OPS = ['user.export', 'user.delete'] as const;
type ExtensionLifecycleOp = (typeof EXTENSION_LIFECYCLE_OPS)[number];

const RouteSchema = z.object({
	method: z.enum(['GET', 'POST', 'PUT', 'PATCH', 'DELETE']),
	path: z.string().regex(/^\/[A-Za-z0-9@._~:/-]*$/),
	auth: z.enum(['user', 'none']),
	rate_limit: z
		.object({
			bucket: z.string().regex(/^ext:[a-z0-9_:.-]+$/),
			limit: z.number().int().positive(),
			window_s: z.number().int().positive(),
			fail_closed: z.boolean().default(false),
		})
		.optional(),
});

const ExtensionSchema = z.object({
	name: z.string().regex(/^[a-z][a-z0-9_-]*$/),
	subject: z.string().min(1),
	timeout_ms: z.number().int().positive().max(60_000).default(10_000),
	effects: z.array(z.enum(EXTENSION_EFFECT_TYPES)).default([]),
	lifecycle: z.array(z.enum(EXTENSION_LIFECYCLE_OPS)).default([]),
	routes: z.array(RouteSchema).default([]),
});

interface ExtensionRoute {
	method: z.infer<typeof RouteSchema>['method'];
	path: string;
	auth: 'user' | 'none';
	rateLimit: RouteRateLimitConfig | null;
}

export interface Extension {
	name: string;
	subject: string;
	timeoutMs: number;
	effects: ReadonlySet<ExtensionEffectType>;
	lifecycle: ReadonlySet<ExtensionLifecycleOp>;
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
			timeoutMs: extension.timeout_ms,
			effects: new Set(extension.effects),
			lifecycle: new Set(extension.lifecycle),
			routes: extension.routes.map((route) => ({
				method: route.method,
				path: route.path,
				auth: route.auth,
				rateLimit: route.rate_limit
					? {
							bucket: route.rate_limit.bucket,
							config: {limit: route.rate_limit.limit, windowMs: route.rate_limit.window_s * 1000},
						}
					: null,
			})),
			failClosedBuckets: extension.routes.flatMap((route) =>
				route.rate_limit?.fail_closed ? [route.rate_limit.bucket] : [],
			),
		};
	});
}

let extensions: ReadonlyArray<Extension> | undefined;

export function getExtensions(): ReadonlyArray<Extension> {
	extensions ??= parseExtensions(readOptionalEnv('FLUXER_API_EXTENSIONS'));
	return extensions;
}

let connectionManager: INatsConnectionManager | undefined;

function getConnectionManager(): INatsConnectionManager {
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
	const manager = getConnectionManager();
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

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import {createUserID} from '@app/api/BrandedTypes';
import {type Extension, getExtensions, requestExtension} from '@app/api/extension/Extensions';
import {Logger} from '@app/api/Logger';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import type {User} from '@app/api/models/User';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {applyAdultAgeRange, isAgePolicyRestrictedRegion, removeAgeRange} from '@app/api/user/AgeRange';
import {lookupGeoip} from '@app/api/utils/IpUtils';
import {getRequestClientIp} from '@app/api/utils/RequestClientIp';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';
import type {Context, MiddlewareHandler} from 'hono';
import type {ContentfulStatusCode, StatusCode} from 'hono/utils/http-status';
import {z} from 'zod';

const EffectSchema = z.discriminatedUnion('type', [
	z.object({
		type: z.literal('user.age_assurance'),
		user_id: z.string().regex(/^\d+$/),
		floor: z.literal('adult').nullable(),
		at: z.iso.datetime().optional(),
	}),
]);

const ReplySchema = z.object({
	status: z.number().int().min(200).max(599),
	body: z.unknown().optional(),
	effects: z.array(EffectSchema).default([]),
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

type ExtensionEffect = z.infer<typeof EffectSchema>;

async function readForwardedBody(ctx: Context<HonoEnv>): Promise<unknown> {
	const text = await ctx.req.text();
	if (text.trim() === '') return null;
	try {
		return JSON.parse(text);
	} catch {
		throw InputValidationError.fromCode('body', ValidationErrorCodes.INVALID_FORMAT);
	}
}

async function buildRequestContext(ctx: Context<HonoEnv>) {
	const ip = getRequestClientIp(ctx);
	const geoip = ip ? await lookupGeoip(ip) : null;
	return {
		ip,
		country: geoip?.countryCode ?? null,
		region: geoip?.regionCode ?? null,
		age_policy_restricted: geoip ? isAgePolicyRestrictedRegion(geoip) : false,
		request_id: ctx.get('requestId') ?? null,
		ua: ctx.req.header('user-agent') ?? null,
		locale: ctx.get('requestLocale') ?? null,
	};
}

async function applyEffect(
	apiContext: ApiContext,
	requestUser: User | undefined,
	effect: ExtensionEffect,
): Promise<void> {
	switch (effect.type) {
		case 'user.age_assurance': {
			const userId = createUserID(BigInt(effect.user_id));
			if (requestUser && requestUser.id !== userId) {
				throw new Error('[hooks] effect targets a user other than the caller');
			}
			const user = requestUser ?? (await apiContext.services.users.findUnique(userId));
			if (!user) return;
			if (effect.floor === null) {
				await removeAgeRange(apiContext, user);
				return;
			}
			await applyAdultAgeRange(apiContext, user, effect.at ? new Date(effect.at) : new Date());
			return;
		}
	}
}

function forwardHandler(extension: Extension, method: string, path: string): MiddlewareHandler<HonoEnv> {
	return async (ctx) => {
		const user = ctx.get('user') as User | undefined;
		const raw = await requestExtension(extension, {
			v: 1,
			op: 'http',
			route: `${method} ${path}`,
			params: ctx.req.param(),
			query: ctx.req.query(),
			body: await readForwardedBody(ctx),
			user: user ? {id: user.id.toString(), flags: user.flags.toString(), locale: user.locale} : null,
			ctx: await buildRequestContext(ctx),
		});
		const reply = ReplySchema.safeParse(raw);
		if (!reply.success) {
			Logger.warn({extension: extension.name, route: path}, '[hooks] invalid reply');
			throw new ServiceUnavailableError();
		}
		if (reply.data.validation) {
			throw InputValidationError.fromCodes(reply.data.validation);
		}
		for (const effect of reply.data.effects) {
			if (!extension.effects.has(effect.type)) {
				Logger.warn({extension: extension.name, effect: effect.type}, '[hooks] effect not allowed');
				throw new ServiceUnavailableError();
			}
			await applyEffect(ctx.get('apiContext'), user, effect);
		}
		const {status, body} = reply.data;
		if (body === undefined || body === null) {
			return ctx.body(null, status as StatusCode);
		}
		return ctx.json(body, status as ContentfulStatusCode);
	};
}

export function registerExtensionRoutes(app: Pick<HonoApp, 'on'>): void {
	for (const extension of getExtensions()) {
		for (const route of extension.routes) {
			const middlewares: Array<MiddlewareHandler<HonoEnv>> = [];
			if (route.rateLimit) middlewares.push(RateLimitMiddleware(route.rateLimit));
			if (route.auth === 'user') middlewares.push(LoginRequired, DefaultUserOnly);
			app.on(route.method, [route.path], ...middlewares, forwardHandler(extension, route.method, route.path));
		}
	}
}

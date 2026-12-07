// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {removeAgeRange} from '@app/api/user/AgeRange';
import {mapUserToPrivateResponse} from '@app/api/user/UserMappers';
import {FeatureNotAvailableSelfHostedError} from '@fluxer/errors/src/domains/core/FeatureNotAvailableSelfHostedError';
import {
	AgeRangeSubmitRequest,
	AgeRangeSubmitResponse,
	AppAttestChallengeRequest,
	AppAttestChallengeResponse,
	AppAttestKeyRegisterRequest,
	PlayIntegrityAgeSubmitRequest,
} from '@fluxer/schema/src/domains/user/AgeRangeSchemas';
import {UserPrivateResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import type {MiddlewareHandler} from 'hono';

const rejectOnSelfHostedInstances: MiddlewareHandler = async (_ctx, next) => {
	if (Config.instance.selfHosted) {
		throw new FeatureNotAvailableSelfHostedError();
	}
	await next();
};

export function UserAgeRangeController(app: HonoApp) {
	app.delete(
		'/users/@me/age-range',
		RateLimitMiddleware(RateLimitConfigs.USER_AGE_RANGE_REMOVE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'remove_age_range',
			summary: 'Remove the stored age range',
			responseSchema: UserPrivateResponse,
			statusCode: 200,
			security: ['sessionToken'],
			tags: ['Users'],
			description:
				'Removes the stored age range with the time it was received. After that, mature content is locked again in regions where a date of birth typed in is not enough for mature content. The date of birth and settings do not change. When no age range is stored, the request still succeeds. Returns the updated user.',
		}),
		async (ctx) => {
			return ctx.json(mapUserToPrivateResponse(await removeAgeRange(ctx.get('apiContext'), ctx.get('user'))));
		},
	);
	app.post(
		'/users/@me/app-attest/challenge',
		LoginRequired,
		DefaultUserOnly,
		rejectOnSelfHostedInstances,
		OpenAPI({
			operationId: 'create_app_attest_challenge',
			responseSchema: AppAttestChallengeResponse,
			requestSchema: AppAttestChallengeRequest,
			statusCode: 200,
			errorStatusCodes: [403, 404],
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
		}),
	);
	app.post(
		'/users/@me/app-attest/keys',
		LoginRequired,
		DefaultUserOnly,
		rejectOnSelfHostedInstances,
		OpenAPI({
			operationId: 'register_app_attest_key',
			responseSchema: null,
			requestSchema: AppAttestKeyRegisterRequest,
			statusCode: 204,
			errorStatusCodes: [403, 404, 409],
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
		}),
	);
	app.post(
		'/users/@me/age-range',
		LoginRequired,
		DefaultUserOnly,
		rejectOnSelfHostedInstances,
		OpenAPI({
			operationId: 'submit_age_range',
			responseSchema: AgeRangeSubmitResponse,
			requestSchema: AgeRangeSubmitRequest,
			statusCode: 200,
			errorStatusCodes: [403, 404],
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
		}),
	);
	app.post(
		'/users/@me/play-integrity/challenge',
		LoginRequired,
		DefaultUserOnly,
		rejectOnSelfHostedInstances,
		OpenAPI({
			operationId: 'create_play_integrity_challenge',
			responseSchema: AppAttestChallengeResponse,
			statusCode: 200,
			errorStatusCodes: [403, 404],
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
		}),
	);
	app.post(
		'/users/@me/age-range/play-integrity',
		LoginRequired,
		DefaultUserOnly,
		rejectOnSelfHostedInstances,
		OpenAPI({
			operationId: 'submit_play_integrity_age_range',
			responseSchema: AgeRangeSubmitResponse,
			requestSchema: PlayIntegrityAgeSubmitRequest,
			statusCode: 200,
			errorStatusCodes: [403, 404, 503],
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
		}),
	);
}

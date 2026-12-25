// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {getVoiceIdentityService} from '@app/api/middleware/ServiceSingletons';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {FluxerVoiceRouteGate} from '@app/api/voice/FluxerVoiceRouteGate';
import {serializeVoiceIdentityKeyMatch} from '@app/api/voice/VoiceIdentityResponseSerializer';
import {InvalidTokenError} from '@fluxer/errors/src/domains/core/InvalidTokenError';
import {UserIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {
	VoiceDavePublicKeyMatchRequest,
	VoiceDavePublicKeyMatchResponse,
	VoiceDavePublicKeyUploadRequest,
} from '@fluxer/schema/src/domains/voice/VoiceIdentitySchemas';

export function VoiceIdentityController(app: HonoApp) {
	app.put(
		'/voice/public-keys',
		RateLimitMiddleware(RateLimitConfigs.VOICE_DAVE_PUBLIC_KEY_UPLOAD),
		FluxerVoiceRouteGate,
		LoginRequired,
		DefaultUserOnly,
		Validator('json', VoiceDavePublicKeyUploadRequest),
		OpenAPI({
			operationId: 'publish_voice_public_key',
			summary: 'Publish voice public key',
			description:
				'Publishes the DAVE identity public key of the current session with its self-signature, for end-to-end encrypted calls. Each account keeps up to 16 keys, and a new session past that replaces the least recently used one.',
			requestSchema: VoiceDavePublicKeyUploadRequest,
			responseSchema: null,
			statusCode: 204,
			security: ['sessionToken'],
			tags: ['Voice'],
		}),
		async (ctx) => {
			const authSession = ctx.get('authSession');
			if (!authSession) throw new InvalidTokenError();
			const body = ctx.req.valid('json');
			await getVoiceIdentityService().publishPublicKey({
				userId: ctx.get('user').id,
				authSessionIdHash: authSession.sessionIdHash,
				keyVersion: body.key_version,
				publicKey: body.public_key,
				signature: body.signature,
			});
			return ctx.body(null, 204);
		},
	);

	app.post(
		'/voice/:user_id/match-public-key',
		RateLimitMiddleware(RateLimitConfigs.VOICE_DAVE_PUBLIC_KEY_MATCH),
		FluxerVoiceRouteGate,
		LoginRequired,
		DefaultUserOnly,
		Validator('param', UserIdParam),
		Validator('json', VoiceDavePublicKeyMatchRequest),
		OpenAPI({
			operationId: 'match_voice_public_key',
			summary: 'Match voice public key',
			description: 'Checks whether a DAVE identity public key is one the selected user currently has published.',
			requestSchema: VoiceDavePublicKeyMatchRequest,
			responseSchema: VoiceDavePublicKeyMatchResponse,
			statusCode: 200,
			security: ['sessionToken'],
			tags: ['Voice'],
		}),
		async (ctx) => {
			const body = ctx.req.valid('json');
			const isMatch = await getVoiceIdentityService().matchPublicKey({
				userId: createUserID(ctx.req.valid('param').user_id),
				keyVersion: body.key_version,
				publicKey: body.public_key,
			});
			return ctx.json(serializeVoiceIdentityKeyMatch(isMatch));
		},
	);
}

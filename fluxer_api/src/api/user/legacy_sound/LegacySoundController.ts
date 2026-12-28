// SPDX-License-Identifier: AGPL-3.0-or-later

import {createLegacySoundID} from '@app/api/BrandedTypes';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {SoundboardRouteGate, SoundboardUserGate} from '@app/api/voice/soundboard/SoundboardSwitch';
import {SoundIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {LegacySoundListResponse} from '@fluxer/schema/src/domains/user/LegacySoundSchemas';

export function LegacySoundController(app: HonoApp) {
	app.get(
		'/users/@me/legacy-sounds',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.USER_LEGACY_SOUND_LIST),
		LoginRequired,
		DefaultUserOnly,
		SoundboardUserGate,
		OpenAPI({
			operationId: 'list_legacy_sounds',
			summary: 'List your legacy sounds',
			description:
				'Returns the entrance sounds you had before the soundboard as soundboard sound objects without a guild_id. A legacy sound can only be your own join_sound, with guild_id 0. It cannot be sent, shared or used by anyone else, and no route creates or edits one. Empty for users who never had an entrance sound.',
			responseSchema: LegacySoundListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
		}),
		async (ctx) => ctx.json(await ctx.get('legacySoundService').listSounds(ctx.get('user').id), 200),
	);
	app.delete(
		'/users/@me/legacy-sounds/:sound_id',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.USER_LEGACY_SOUND_DELETE),
		LoginRequired,
		DefaultUserOnly,
		SoundboardUserGate,
		Validator('param', SoundIdParam),
		OpenAPI({
			operationId: 'delete_legacy_sound',
			summary: 'Delete a legacy sound',
			description:
				'Deletes one of your legacy sounds and its audio, and clears every join_sound of yours that pointed at it, with a USER_GUILD_SETTINGS_UPDATE for each changed settings row.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Users'],
		}),
		async (ctx) => {
			const soundId = createLegacySoundID(ctx.req.valid('param').sound_id);
			await ctx.get('legacySoundService').deleteSound(ctx.get('user').id, soundId);
			return ctx.body(null, 204);
		},
	);
}

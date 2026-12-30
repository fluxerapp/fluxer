// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID} from '@app/api/BrandedTypes';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {
	chargeRouteRateLimit,
	chargeSharedRouteRateLimit,
	RateLimitMiddleware,
} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {SoundboardRouteGate} from '@app/api/voice/soundboard/SoundboardSwitch';
import {VoiceChannelEffectAnimationTypes} from '@fluxer/constants/src/SoundboardConstants';
import {ChannelIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {
	CustomCallSoundRequest,
	SoundboardSoundSendRequest,
} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';

export function SoundboardSendController(app: HonoApp) {
	app.post(
		'/channels/:channel_id/send-soundboard-sound',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.VOICE_SOUNDBOARD_SOUND_SEND, {skipRouteLimit: async () => true}),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('json', SoundboardSoundSendRequest),
		OpenAPI({
			operationId: 'send_soundboard_sound',
			summary: 'Send soundboard sound',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Soundboard'],
			description:
				'Plays a soundboard sound in the voice channel you are connected to and sends a Voice Channel Effect Send event to everyone in it, you included. You cannot be server muted, deafened or suppressed, and you need SPEAK and USE_SOUNDBOARD. A sound from another guild also needs USE_EXTERNAL_SOUNDS, premium and membership of that guild.',
		}),
		async (ctx) => {
			const {sound_id, source_guild_id} = ctx.req.valid('json');
			await ctx.get('soundboardSendService').sendSoundboardSound({
				userId: ctx.get('user').id,
				channelId: createChannelID(ctx.req.valid('param').channel_id),
				soundId: sound_id,
				sourceGuildId: source_guild_id ?? null,
				chargeSend: async () => {
					await chargeRouteRateLimit(ctx, RateLimitConfigs.VOICE_SOUNDBOARD_SOUND_SEND, 1);
					await chargeSharedRouteRateLimit(ctx, RateLimitConfigs.VOICE_SOUNDBOARD_CHANNEL_SEND);
				},
			});
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/channels/:channel_id/custom-call-sounds',
		SoundboardRouteGate,
		RateLimitMiddleware(RateLimitConfigs.VOICE_CUSTOM_CALL_SOUND_SEND),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('json', CustomCallSoundRequest),
		OpenAPI({
			operationId: 'send_custom_call_sound',
			summary: 'Send custom call sound',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Soundboard'],
			description:
				"Plays your entrance sound (join_sound) in the guild voice channel you are connected to. The guild's settings row is used first, then the null guild row. Needs the entrance sound perk and the same rules as Send soundboard sound. Answers 204 without an event in DM calls or when no entrance sound is set.",
		}),
		async (ctx) => {
			const {animation_type, animation_id} = ctx.req.valid('json');
			await ctx.get('soundboardSendService').sendCustomCallSound({
				userId: ctx.get('user').id,
				channelId: createChannelID(ctx.req.valid('param').channel_id),
				animationType: animation_type ?? VoiceChannelEffectAnimationTypes.BASIC,
				animationId: animation_id ?? 0,
			});
			return ctx.body(null, 204);
		},
	);
}

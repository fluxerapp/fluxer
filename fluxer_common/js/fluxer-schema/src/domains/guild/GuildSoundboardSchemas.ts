// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	SOUNDBOARD_SOUND_MAX_BYTES,
	SOUNDBOARD_SOUND_NAME_MAX_LENGTH,
	SOUNDBOARD_SOUND_NAME_MIN_LENGTH,
	SOUNDBOARD_SOUND_VOLUME_MAX,
	SOUNDBOARD_SOUND_VOLUME_MIN,
	VOICE_CHANNEL_EFFECT_ANIMATION_ID_MAX,
	VoiceChannelEffectAnimationTypes,
} from '@fluxer/constants/src/SoundboardConstants';
import {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {UnicodeRoleEmojiType} from '@fluxer/schema/src/primitives/EmojiValidators';
import {base64LengthForBytes, createBase64StringType} from '@fluxer/schema/src/primitives/FileValidators';
import {
	createNamedLiteralUnion,
	createStringType,
	SnowflakeStringType,
	SnowflakeType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

const SoundboardSoundNameType = createStringType(SOUNDBOARD_SOUND_NAME_MIN_LENGTH, SOUNDBOARD_SOUND_NAME_MAX_LENGTH);

const SoundboardSoundVolumeType = z.number().min(SOUNDBOARD_SOUND_VOLUME_MIN).max(SOUNDBOARD_SOUND_VOLUME_MAX);

export const SoundboardSoundResponse = z.object({
	sound_id: SnowflakeStringType.describe('The ID of the soundboard sound'),
	name: z.string().describe('The name of the soundboard sound (2-32 characters)'),
	volume: SoundboardSoundVolumeType.describe('The volume of the soundboard sound, from 0 to 1'),
	emoji_id: SnowflakeStringType.nullable().describe("The ID of the sound's custom emoji"),
	emoji_name: z.string().nullable().describe("The unicode character of the sound's emoji"),
	guild_id: SnowflakeStringType.optional().describe('The ID of the source guild'),
	available: z.boolean().describe('Whether this guild sound can be used'),
	user: z
		.lazy(() => UserPartialResponse)
		.optional()
		.describe('The user who created this sound, for expression managers and create or update contexts'),
	user_id: SnowflakeStringType.optional().describe(
		'The ID of the user who created this sound, in soundboard gateway events',
	),
});

export type SoundboardSoundResponse = z.infer<typeof SoundboardSoundResponse>;

export const GuildSoundboardSoundCreateRequest = z.object({
	name: SoundboardSoundNameType.describe('The name of the soundboard sound (2-32 characters)'),
	sound: createBase64StringType(1, base64LengthForBytes(SOUNDBOARD_SOUND_MAX_BYTES)).describe(
		'The MP3 or OGG sound file as a data URI, at most 512 KiB and 5.2 seconds',
	),
	volume: SoundboardSoundVolumeType.nullish().describe('The volume of the soundboard sound, from 0 to 1 (default 1)'),
	emoji_id: SnowflakeType.nullish().describe("The ID of the sound's custom emoji"),
	emoji_name: UnicodeRoleEmojiType.nullish().describe("The unicode character of the sound's emoji"),
});

export type GuildSoundboardSoundCreateRequest = z.infer<typeof GuildSoundboardSoundCreateRequest>;

export const GuildSoundboardSoundUpdateRequest = GuildSoundboardSoundCreateRequest.omit({sound: true}).partial();

export type GuildSoundboardSoundUpdateRequest = z.infer<typeof GuildSoundboardSoundUpdateRequest>;

export const GuildSoundboardSoundListResponse = z.object({
	items: z.array(SoundboardSoundResponse).describe('The soundboard sounds in the guild'),
});

export type GuildSoundboardSoundListResponse = z.infer<typeof GuildSoundboardSoundListResponse>;

export const SoundboardDefaultSoundListResponse = z
	.array(SoundboardSoundResponse)
	.describe('The default soundboard sounds every user can use');

export type SoundboardDefaultSoundListResponse = z.infer<typeof SoundboardDefaultSoundListResponse>;

export const SoundboardSoundSendRequest = z.object({
	sound_id: SnowflakeType.describe('The ID of the soundboard sound to send'),
	source_guild_id: SnowflakeType.nullish().describe("The ID of the sound's source guild, if applicable"),
});

export type SoundboardSoundSendRequest = z.infer<typeof SoundboardSoundSendRequest>;

const VoiceChannelEffectAnimationTypeSchema = createNamedLiteralUnion(
	[
		[VoiceChannelEffectAnimationTypes.PREMIUM, 'PREMIUM', 'A fun animation, for premium users'],
		[VoiceChannelEffectAnimationTypes.BASIC, 'BASIC', 'The standard animation'],
	] as const,
	'The type of voice channel effect animation',
);

export const CustomCallSoundRequest = z.object({
	animation_type: VoiceChannelEffectAnimationTypeSchema.nullish().describe('The type of animation (default BASIC)'),
	animation_id: z
		.number()
		.int()
		.min(0)
		.max(VOICE_CHANNEL_EFFECT_ANIMATION_ID_MAX)
		.nullish()
		.describe('The ID of the animation, from 0 to 20 (default 0)'),
});

export type CustomCallSoundRequest = z.infer<typeof CustomCallSoundRequest>;

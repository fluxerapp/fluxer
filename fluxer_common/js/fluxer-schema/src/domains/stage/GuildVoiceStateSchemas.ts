// SPDX-License-Identifier: AGPL-3.0-or-later

import {SnowflakeType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

export const VoiceStateUpdateSelfRequest = z.object({
	channel_id: SnowflakeType.describe('The ID of the stage channel the user is in'),
	suppress: z
		.boolean()
		.optional()
		.describe('Whether the user is in the audience. Setting false needs MUTE_MEMBERS or MODERATE_STAGE'),
	request_to_speak_timestamp: z.iso
		.datetime({offset: true})
		.nullish()
		.describe(
			'When the user asked to speak, now or up to 7 days ahead. Needs REQUEST_TO_SPEAK. Null clears the request or accepts an invite to speak',
		),
	silent: z.boolean().optional().describe('Accept an invite to speak without posting a speaker message'),
});

export type VoiceStateUpdateSelfRequest = z.infer<typeof VoiceStateUpdateSelfRequest>;

export const VoiceStateUpdateUserRequest = z.object({
	channel_id: SnowflakeType.describe('The ID of the stage channel the user is in'),
	suppress: z
		.boolean()
		.optional()
		.describe('False invites the user to speak, or makes a bot a speaker. True moves the user to the audience'),
});

export type VoiceStateUpdateUserRequest = z.infer<typeof VoiceStateUpdateUserRequest>;

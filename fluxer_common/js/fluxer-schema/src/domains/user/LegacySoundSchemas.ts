// SPDX-License-Identifier: AGPL-3.0-or-later

import {SoundboardSoundResponse} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';
import {z} from 'zod';

export const LegacySoundListResponse = z
	.array(SoundboardSoundResponse)
	.describe('Your earlier entrance sounds, usable only as your own join_sound');

export type LegacySoundListResponse = z.infer<typeof LegacySoundListResponse>;

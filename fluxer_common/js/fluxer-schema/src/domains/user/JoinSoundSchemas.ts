// SPDX-License-Identifier: AGPL-3.0-or-later

import {SnowflakeStringType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

export const JoinSound = z.object({
	sound_id: SnowflakeStringType.describe('The ID of the soundboard sound played when joining a voice channel'),
	guild_id: SnowflakeStringType.describe('The ID of the source guild of the sound, 0 for default and legacy sounds'),
});

export type JoinSound = z.infer<typeof JoinSound>;

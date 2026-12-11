// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';

export interface StageInstanceRow {
	guild_id: GuildID;
	channel_id: ChannelID;
	id: bigint;
	topic: string;
	privacy_level: number;
	discoverable_disabled: boolean;
	guild_scheduled_event_id: bigint | null;
	started_by: UserID | null;
	created_at: Date;
}

export const STAGE_INSTANCE_COLUMNS = [
	'guild_id',
	'channel_id',
	'id',
	'topic',
	'privacy_level',
	'discoverable_disabled',
	'guild_scheduled_event_id',
	'started_by',
	'created_at',
] as const satisfies ReadonlyArray<keyof StageInstanceRow>;

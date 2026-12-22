// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';

export interface StageInstanceWire {
	id: string;
	guild_id: string;
	channel_id: string;
	topic: string;
	privacy_level: number;
	discoverable_disabled?: boolean;
	guild_scheduled_event_id?: string | null;
}

export interface StageCountsWire {
	channel_id: string;
	listener_count: number;
	speaker_count: number;
	request_count: number;
	video_enabled?: boolean;
}

export interface StageCountsUpdatePayload extends StageCountsWire {
	guild_id: string;
}

interface StageAudienceUserWire {
	username?: string;
	discriminator?: string;
	global_name?: string | null;
	avatar?: string | null;
	avatar_color?: number | null;
	bot?: boolean;
	flags?: number;
}

export interface StageAudienceRowWire {
	user_id: string;
	connection_id: string;
	suppress: boolean;
	request_to_speak_timestamp?: string;
	moderator?: boolean;
	user: StageAudienceUserWire;
	nick?: string | null;
	avatar?: string | null;
}

interface StageAudienceSyncOpWire {
	op: 'SYNC';
	range: [number, number];
	items: Array<StageAudienceRowWire>;
}

export interface StageAudienceListUpdatePayload {
	guild_id: string;
	channel_id: string;
	count: number;
	ops: Array<StageAudienceSyncOpWire>;
}

export interface VoiceJoinQueuedPayload {
	guild_id: string;
	channel_id: string;
	retry_after_ms: number;
}

export interface StageVoiceStatesSyncPayload {
	guild_id: string;
	channel_id: string;
	voice_states: Array<VoiceState>;
}

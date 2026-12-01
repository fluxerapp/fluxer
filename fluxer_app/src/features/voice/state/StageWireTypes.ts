// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import type {GuildMemberData} from '@fluxer/schema/src/domains/guild/GuildMemberSchemas';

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

export interface StageAudienceItemWire {
	voice_state: VoiceState;
	member?: GuildMemberData;
}

type StageAudienceListOpWire =
	| {op: 'SYNC'; range: [number, number]; items: Array<StageAudienceItemWire>}
	| {op: 'INSERT' | 'UPDATE'; index: number; item: StageAudienceItemWire}
	| {op: 'DELETE'; index: number};

export interface StageAudienceListUpdatePayload {
	guild_id: string;
	channel_id: string;
	count: number;
	ops: Array<StageAudienceListOpWire>;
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

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import StageChannels from '@app/features/voice/state/StageChannels';
import {noteRaisedHandsSnapshot} from '@app/features/voice/state/StageRaiseHandLines';
import type {
	StageAudienceListUpdatePayload,
	StageCountsUpdatePayload,
	StageInstanceWire,
	StageVoiceStatesSyncPayload,
	VoiceJoinQueuedPayload,
} from '@app/features/voice/state/StageWireTypes';

export function handleStageInstanceCreate(data: StageInstanceWire, _context: GatewayHandlerContext): void {
	StageChannels.upsertInstance(data);
}

export function handleStageInstanceUpdate(data: StageInstanceWire, _context: GatewayHandlerContext): void {
	StageChannels.upsertInstance(data);
}

export function handleStageInstanceDelete(data: StageInstanceWire, _context: GatewayHandlerContext): void {
	StageChannels.deleteInstance(data);
}

export function handleStageCountsUpdate(data: StageCountsUpdatePayload, _context: GatewayHandlerContext): void {
	StageChannels.applyCounts(data.guild_id, data);
}

export function handleStageAudienceListUpdate(
	data: StageAudienceListUpdatePayload,
	_context: GatewayHandlerContext,
): void {
	StageChannels.applyAudienceListUpdate(data);
}

export function handleVoiceJoinQueued(data: VoiceJoinQueuedPayload, _context: GatewayHandlerContext): void {
	VoiceRuntime.engine?.handleVoiceJoinQueued(data.guild_id ?? null, data.channel_id, data.retry_after_ms);
}

export function handleStageVoiceStatesSync(data: StageVoiceStatesSyncPayload, _context: GatewayHandlerContext): void {
	noteRaisedHandsSnapshot(data.channel_id, data.voice_states);
	VoiceRuntime.handleStageVoiceStatesSync(data.guild_id, data.channel_id, data.voice_states);
}

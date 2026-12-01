// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import {createUserID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import type {StageRelayClient} from '@app/api/stage/StageRelayClient';
import type {StageRoomAssigner} from '@app/api/stage/StageRoomAssigner';

const SPEAKER_SYNC_DELAY_MS = 250;

const pending = new Map<string, NodeJS.Timeout>();

export function scheduleStageRelaySpeakerSync(params: {
	guildId: GuildID;
	channelId: ChannelID;
	gatewayService: IGatewayService;
	assigner: StageRoomAssigner | null;
	relayClient: StageRelayClient;
}): void {
	const {guildId, channelId, gatewayService, assigner, relayClient} = params;
	if (!assigner || !relayClient.isConfigured()) return;
	const key = `${guildId}:${channelId}`;
	if (pending.has(key)) return;
	const timer = setTimeout(() => {
		pending.delete(key);
		void syncSpeakers({guildId, channelId, gatewayService, assigner, relayClient});
	}, SPEAKER_SYNC_DELAY_MS);
	timer.unref?.();
	pending.set(key, timer);
}

async function syncSpeakers(params: {
	guildId: GuildID;
	channelId: ChannelID;
	gatewayService: IGatewayService;
	assigner: StageRoomAssigner;
	relayClient: StageRelayClient;
}): Promise<void> {
	const {guildId, channelId, gatewayService, assigner, relayClient} = params;
	try {
		if (!(await assigner.hasShards(channelId))) return;
		const {voiceStates} = await gatewayService.getVoiceStatesForChannel({guildId, channelId, speakersOnly: true});
		const speakerIds = [
			...new Set(voiceStates.filter((state) => state.stageRole !== 'audience').map((state) => state.userId)),
		].map((id) => createUserID(BigInt(id)));
		const speakers = await assigner.relaySpeakerRooms(channelId, speakerIds);
		await assigner.ensureRelay(guildId, channelId);
		await relayClient.syncSpeakers({guildId, channelId, speakers});
	} catch (error) {
		Logger.warn(
			{error, guildId: guildId.toString(), channelId: channelId.toString()},
			'Stage relay speaker sync failed',
		);
	}
}

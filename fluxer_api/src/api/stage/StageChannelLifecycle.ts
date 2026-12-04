// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import type {Channel} from '@app/api/models/Channel';
import type {StageInstanceRepository} from '@app/api/stage/StageInstanceRepository';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {StageInstanceRemoveReasons} from '@fluxer/constants/src/StageConstants';

export async function endStageForDeletedChannel(params: {
	channel: Channel;
	gatewayService: IGatewayService;
	repository: StageInstanceRepository;
}): Promise<void> {
	const {channel, gatewayService, repository} = params;
	if (channel.type !== ChannelTypes.GUILD_STAGE_VOICE || !channel.guildId) return;
	try {
		const current = await repository.get(channel.guildId, channel.id);
		if (!current) return;
		await repository.deleteIfId(channel.guildId, channel.id, current.id);
		await gatewayService.stageInstanceRemove({
			guildId: channel.guildId,
			channelId: channel.id,
			instanceId: current.id,
			reason: StageInstanceRemoveReasons.CHANNEL_DELETE,
			disconnectAll: true,
		});
	} catch (error) {
		Logger.warn({error, channelId: channel.id.toString()}, 'Failed to end the stage of a deleted channel');
	}
}

export async function endAllStagesForGuild(params: {
	guildId: GuildID;
	gatewayService: IGatewayService;
	repository: StageInstanceRepository;
}): Promise<void> {
	const {guildId, gatewayService, repository} = params;
	for (const row of await repository.listByGuild(guildId)) {
		if (!(await repository.deleteIfId(guildId, row.channel_id, row.id))) continue;
		try {
			await gatewayService.stageInstanceRemove({
				guildId,
				channelId: row.channel_id,
				instanceId: row.id,
				reason: StageInstanceRemoveReasons.DELETE,
				disconnectAll: true,
			});
		} catch (error) {
			Logger.warn({error, guildId: guildId.toString()}, 'Failed to end a stage after stages were turned off');
		}
	}
}

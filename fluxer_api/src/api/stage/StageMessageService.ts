// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {createMessageID} from '@app/api/BrandedTypes';
import {dispatchMessageCreateBroadcast} from '@app/api/channel/services/message/MessageGatewayDispatch';
import type {MessagePersistenceService} from '@app/api/channel/services/message/MessagePersistenceService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import {Logger} from '@app/api/Logger';
import type {Channel} from '@app/api/models/Channel';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {MessageFlags, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import {STAGE_LIMITS} from '@fluxer/constants/src/StageConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';

type StageMessageType =
	| typeof MessageTypes.STAGE_START
	| typeof MessageTypes.STAGE_END
	| typeof MessageTypes.STAGE_SPEAKER
	| typeof MessageTypes.STAGE_RAISE_HAND
	| typeof MessageTypes.STAGE_TOPIC;

export class StageMessageService {
	constructor(
		private readonly persistence: MessagePersistenceService,
		private readonly gatewayService: IGatewayService,
		private readonly snowflakeService: ISnowflakeService,
		private readonly workerService: IWorkerService<WorkerTaskName>,
		private readonly kv: IKVProvider,
	) {}

	async postStart(channel: Channel, userId: UserID, topic: string, notifyEveryone: boolean): Promise<void> {
		await this.post(channel, userId, MessageTypes.STAGE_START, topic, notifyEveryone);
	}

	async postEnd(channel: Channel, userId: UserID, topic: string): Promise<void> {
		await this.post(channel, userId, MessageTypes.STAGE_END, topic, false);
	}

	async postAutoEnd(channel: Channel, startedBy: UserID, topic: string): Promise<void> {
		await this.post(channel, startedBy, MessageTypes.STAGE_END, topic, false, MessageFlags.STAGE_ENDED_AUTOMATICALLY);
	}

	async postTopic(channel: Channel, userId: UserID, topic: string): Promise<void> {
		await this.post(channel, userId, MessageTypes.STAGE_TOPIC, topic, false);
	}

	async postSpeaker(channel: Channel, userId: UserID): Promise<void> {
		const key = `stage:speaker_message:${channel.id}:${userId}`;
		const first = await this.kv.setnx(key, '1', Math.ceil(STAGE_LIMITS.SPEAKER_MESSAGE_INTERVAL_MS / 1000));
		if (!first) return;
		await this.post(channel, userId, MessageTypes.STAGE_SPEAKER, null, false);
	}

	async postRaiseHand(channel: Channel, userId: UserID): Promise<void> {
		const key = `stage:raise_hand_message:${channel.id}:${userId}`;
		const first = await this.kv.setnx(key, '1', Math.ceil(STAGE_LIMITS.RAISE_HAND_MESSAGE_INTERVAL_MS / 1000));
		if (!first) return;
		await this.post(channel, userId, MessageTypes.STAGE_RAISE_HAND, null, false);
	}

	private async post(
		channel: Channel,
		userId: UserID,
		type: StageMessageType,
		content: string | null,
		mentionEveryone: boolean,
		flags = 0,
	): Promise<void> {
		try {
			const messageId = createMessageID(await this.snowflakeService.generateForChannel(channel.id));
			const {message} = await this.persistence.createMessage({
				messageId,
				channelId: channel.id,
				userId,
				type,
				content,
				flags,
				guildId: channel.guildId,
				channel,
				allowEmbeds: false,
				mentionData: {
					flags,
					mentionUserIds: [],
					mentionRoleIds: [],
					mentionChannelIds: [],
					mentionEveryone,
				},
			});
			await dispatchMessageCreateBroadcast({gatewayService: this.gatewayService, channel, message});
			if (mentionEveryone) {
				await this.workerService.addJob(
					'handleMentions',
					{
						guildId: channel.guildId?.toString(),
						channelId: channel.id.toString(),
						messageId: message.id.toString(),
						authorId: userId.toString(),
						mentionHere: false,
						mentionEveryone: true,
						mentionUserIds: [],
						mentionRoleIds: [],
					},
					{skipLedger: true},
				);
			}
		} catch (error) {
			Logger.warn({error, channelId: channel.id.toString(), type}, 'Failed to post stage system message');
		}
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ChannelID, createMessageID, type UserID} from '@app/api/BrandedTypes';
import {mapChannelToResponse} from '@app/api/channel/ChannelMappers';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {DMPermissionValidator} from '@app/api/channel/services/DMPermissionValidator';
import {buildBroadcastMessageData} from '@app/api/channel/services/message/MessageGatewayDispatch';
import {incrementDmMentionCounts} from '@app/api/channel/services/message/ReadStateHelpers';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {CallCaller, CallData, IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {IVoiceRoomStore} from '@app/api/infrastructure/IVoiceRoomStore';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import {voiceRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import {getFluxerVoiceResources} from '@app/api/middleware/ServiceRegistry';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {Channel} from '@app/api/models/Channel';
import type {ReadStateService} from '@app/api/read_state/ReadStateService';
import {canTierPerform, NO_TIER_CONTEXT} from '@app/api/user/AccountTier';
import {assertMayStartConversation} from '@app/api/user/NewConversationLimit';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {fluxerVoiceEnabledNow} from '@app/api/voice/FluxerVoiceActivation';
import {voiceOpsLegacyReplaceReady, voiceOpsRegionChanged} from '@app/api/voice/ops/VoiceOpsHooks';
import {
	isRegionPickable,
	type VoiceAccessContext,
	type VoiceAvailabilityService,
} from '@app/api/voice/VoiceAvailabilityService';
import {TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {
	AUTOMATIC_VOICE_REGION_ID,
	ChannelTypes,
	MessageFlags,
	MessageTypes,
} from '@fluxer/constants/src/ChannelConstants';
import {IncomingCallFlags, RelationshipTypes} from '@fluxer/constants/src/UserConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {CallAlreadyExistsError} from '@fluxer/errors/src/domains/channel/CallAlreadyExistsError';
import {InvalidChannelTypeForCallError} from '@fluxer/errors/src/domains/channel/InvalidChannelTypeForCallError';
import {NoActiveCallError} from '@fluxer/errors/src/domains/channel/NoActiveCallError';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {isDirectOn} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';
import * as BucketUtils from '@fluxer/snowflake/src/SnowflakeBuckets';

const DIRECT_RING_HOLD_MS = 30_000;

export class CallService {
	private async requireCallChannel(channelId: ChannelID, userId: UserID): Promise<Channel> {
		const channel = await this.channelRepository.channelData.findUnique(channelId);
		if (!channel) throw new UnknownChannelError();
		if (channel.type !== ChannelTypes.DM && channel.type !== ChannelTypes.GROUP_DM) {
			throw new InvalidChannelTypeForCallError();
		}
		this.ensureRequesterIsRecipient({
			channelType: channel.type,
			channelRecipientIds: channel.recipientIds,
			userId,
		});
		return channel;
	}
	private dmPermissionValidator: DMPermissionValidator;

	constructor(
		private channelRepository: ChannelRepository,
		private userRepository: UserRepository,
		private guildRepository: GuildRepository,
		private gatewayService: IGatewayService,
		private userCacheService: UserCacheService,
		private snowflakeService: ISnowflakeService,
		private readStateService: ReadStateService,
		private voiceAvailabilityService: VoiceAvailabilityService | null,
		private voiceRoomStore: IVoiceRoomStore,
	) {
		this.dmPermissionValidator = new DMPermissionValidator({
			userRepository: this.userRepository,
			guildRepository: this.guildRepository,
		});
	}

	async checkCallEligibility({userId, channelId}: {userId: UserID; channelId: ChannelID}): Promise<{
		ringable: boolean;
		silent?: boolean;
	}> {
		const channel = await this.requireCallChannel(channelId, userId);
		const caller = await this.userRepository.findUnique(userId);
		const callAction = channel.type === ChannelTypes.DM ? TierGatedActions.CALL : TierGatedActions.GROUP_CALL;
		if (caller && !canTierPerform(caller, callAction, NO_TIER_CONTEXT)) {
			return {ringable: false};
		}
		const call = await this.gatewayService.getCall(channelId);
		const alreadyInCall = call ? call.voice_states.some((vs) => vs.user_id === userId.toString()) : false;
		if (alreadyInCall) {
			return {ringable: false};
		}
		if (channel.type === ChannelTypes.DM) {
			const recipientId = Array.from(channel.recipientIds).find((id) => id !== userId);
			if (!recipientId) {
				return {ringable: true};
			}
			return this.evaluateRecipientRingPolicy({callerId: userId, recipientId});
		}
		return {ringable: true};
	}

	private async evaluateRecipientRingPolicy({callerId, recipientId}: {callerId: UserID; recipientId: UserID}): Promise<{
		ringable: boolean;
		silent: boolean;
	}> {
		const blockedByRecipient = await this.userRepository.getRelationship(
			recipientId,
			callerId,
			RelationshipTypes.BLOCKED,
		);
		if (blockedByRecipient) {
			return {ringable: false, silent: false};
		}
		const recipientSettings = await this.userRepository.findSettings(recipientId);
		if (!recipientSettings) {
			return {ringable: true, silent: false};
		}
		const incomingCallFlags = recipientSettings.incomingCallFlags;
		if ((incomingCallFlags & IncomingCallFlags.NOBODY) === IncomingCallFlags.NOBODY) {
			return {ringable: false, silent: false};
		}
		const friendship = await this.userRepository.getRelationship(callerId, recipientId, RelationshipTypes.FRIEND);
		const areFriends = friendship !== null;
		if ((incomingCallFlags & IncomingCallFlags.FRIENDS_ONLY) === IncomingCallFlags.FRIENDS_ONLY) {
			return {ringable: areFriends, silent: false};
		}
		if (areFriends) {
			return {ringable: true, silent: false};
		}
		const shouldBeSilent =
			(incomingCallFlags & IncomingCallFlags.SILENT_EVERYONE) === IncomingCallFlags.SILENT_EVERYONE;
		if ((incomingCallFlags & IncomingCallFlags.FRIENDS_OF_FRIENDS) === IncomingCallFlags.FRIENDS_OF_FRIENDS) {
			const callerRelationships = await this.userRepository.listRelationships(callerId);
			const recipientRelationships = await this.userRepository.listRelationships(recipientId);
			const callerFriendIds = new Set(
				callerRelationships.filter((r) => r.type === RelationshipTypes.FRIEND).map((r) => r.targetUserId.toString()),
			);
			const hasMutualFriends = recipientRelationships
				.filter((r) => r.type === RelationshipTypes.FRIEND)
				.some((r) => callerFriendIds.has(r.targetUserId.toString()));
			if (hasMutualFriends) {
				return {ringable: true, silent: shouldBeSilent};
			}
		}
		if ((incomingCallFlags & IncomingCallFlags.GUILD_MEMBERS) === IncomingCallFlags.GUILD_MEMBERS) {
			const callerGuildIds = new Set(
				(await this.userRepository.getUserGuildIds(callerId)).map((guildId) => guildId.toString()),
			);
			const recipientGuildIds = await this.userRepository.getUserGuildIds(recipientId);
			const hasMutualGuilds = recipientGuildIds.some((guildId) => callerGuildIds.has(guildId.toString()));
			if (hasMutualGuilds) {
				return {ringable: true, silent: shouldBeSilent};
			}
		}
		if ((incomingCallFlags & IncomingCallFlags.EVERYONE) === IncomingCallFlags.EVERYONE) {
			return {ringable: true, silent: shouldBeSilent};
		}
		return {ringable: false, silent: false};
	}

	async createOrGetCall({
		userId,
		channelId,
		ringing,
		suppressNotifications,
	}: {
		userId: UserID;
		channelId: ChannelID;
		ringing: Array<UserID>;
		suppressNotifications: boolean;
	}): Promise<CallData> {
		const channel = await this.requireCallChannel(channelId, userId);
		this.validateExplicitRingRecipients({
			channelRecipientIds: channel.recipientIds,
			userId,
			recipients: ringing,
		});
		const recipientIds = Array.from(channel.recipientIds);
		const channelRecipients = recipientIds.length > 0 ? await this.userRepository.listUsers(recipientIds) : [];
		await this.assertMayRingDm(channel, userId);
		const existingCall = await this.gatewayService.getCall(channelId);
		if (existingCall) {
			throw new CallAlreadyExistsError();
		}
		const selectedRegion = AUTOMATIC_VOICE_REGION_ID;
		const allRecipients = Array.from(new Set([userId, ...Array.from(channel.recipientIds)]));
		const messageId = createMessageID(await this.snowflakeService.generateForChannel(channelId));
		await this.channelRepository.messages.upsertMessage({
			channel_id: channelId,
			bucket: BucketUtils.makeBucket(messageId),
			message_id: messageId,
			author_id: userId,
			type: MessageTypes.CALL,
			webhook_id: null,
			webhook_name: null,
			webhook_avatar_hash: null,
			content: null,
			edited_timestamp: null,
			pinned_timestamp: null,
			flags: suppressNotifications ? MessageFlags.SUPPRESS_NOTIFICATIONS : 0,
			mention_everyone: false,
			mention_users: new Set(),
			mention_roles: null,
			mention_channels: null,
			attachments: null,
			embeds: null,
			poll: null,
			sticker_items: null,
			message_reference: null,
			message_snapshots: null,
			call: {
				participant_ids: new Set(allRecipients),
				ended_timestamp: null,
			},
			has_reaction: false,
			version: 1,
		});
		const author = await this.userRepository.findUnique(userId);
		const call = await this.gatewayService.createCall(
			channelId,
			messageId.toString(),
			selectedRegion,
			ringing.map((id) => id.toString()),
			allRecipients.map((id) => id.toString()),
			author
				? {
						id: userId.toString(),
						name: this.resolveCallerName({
							channel,
							userId,
							globalName: author.globalName,
							username: author.username,
						}),
						avatar: author.avatarHash,
					}
				: undefined,
		);
		await incrementDmMentionCounts({
			readStateService: this.readStateService,
			userRepository: this.userRepository,
			user: author,
			recipients: channelRecipients,
			channelId,
			messageId,
		});
		if (author && !author.isBot) {
			await this.readStateService.ackMessage({
				userId,
				channelId,
				messageId,
				mentionCount: 0,
				implicit: {unreadThrough: channel.lastMessageId},
				emitGateway: false,
			});
		}
		const message = await this.channelRepository.messages.getMessage(channelId, messageId);
		if (message) {
			const messageResponse = await buildBroadcastMessageData({
				channel,
				message,
			});
			for (const recipientId of allRecipients) {
				await this.gatewayService.dispatchPresence({
					userId: recipientId,
					event: 'MESSAGE_CREATE',
					data: messageResponse,
				});
			}
		}
		return call;
	}

	private async startCall({
		channel,
		userId,
		ringing,
		suppressNotifications,
	}: {
		channel: Channel;
		userId: UserID;
		ringing: Array<UserID>;
		suppressNotifications: boolean;
	}): Promise<void> {
		const channelId = channel.id;
		const allRecipients = Array.from(new Set([userId, ...Array.from(channel.recipientIds)]));
		const author = await this.userRepository.findUnique(userId);
		const caller: CallCaller | undefined = author
			? {
					id: userId.toString(),
					name: this.resolveCallerName({
						channel,
						userId,
						globalName: author.globalName,
						username: author.username,
					}),
					avatar: author.avatarHash,
				}
			: undefined;
		const messageId = createMessageID(await this.snowflakeService.generateForChannel(channelId));
		await this.channelRepository.messages.upsertMessage({
			channel_id: channelId,
			bucket: BucketUtils.makeBucket(messageId),
			message_id: messageId,
			author_id: userId,
			type: MessageTypes.CALL,
			webhook_id: null,
			webhook_name: null,
			webhook_avatar_hash: null,
			content: null,
			edited_timestamp: null,
			pinned_timestamp: null,
			flags: suppressNotifications ? MessageFlags.SUPPRESS_NOTIFICATIONS : 0,
			mention_everyone: false,
			mention_users: new Set(),
			mention_roles: null,
			mention_channels: null,
			attachments: null,
			embeds: null,
			poll: null,
			sticker_items: null,
			message_reference: null,
			message_snapshots: null,
			call: {
				participant_ids: new Set(allRecipients),
				ended_timestamp: null,
			},
			has_reaction: false,
			version: 1,
		});
		let call: CallData;
		try {
			call = await this.gatewayService.createCall(
				channelId,
				messageId.toString(),
				AUTOMATIC_VOICE_REGION_ID,
				ringing.map((id) => id.toString()),
				allRecipients.map((id) => id.toString()),
				caller,
			);
		} catch (error) {
			const liveCall = await this.gatewayService.getCall(channelId).catch(() => {
				throw error;
			});
			if (!liveCall) {
				await this.channelRepository.messages.deleteMessage(channelId, messageId, userId);
				throw error;
			}
			call = liveCall;
		}
		if (call.message_id !== messageId.toString()) {
			await this.channelRepository.messages.deleteMessage(channelId, messageId, userId);
			await this.gatewayService.ringCallRecipients(
				channelId,
				ringing.map((id) => id.toString()),
				caller,
			);
			return;
		}
		const recipientIds = Array.from(channel.recipientIds);
		const channelRecipients = recipientIds.length > 0 ? await this.userRepository.listUsers(recipientIds) : [];
		await incrementDmMentionCounts({
			readStateService: this.readStateService,
			userRepository: this.userRepository,
			user: author,
			recipients: channelRecipients,
			channelId,
			messageId,
		});
		if (author && !author.isBot) {
			await this.readStateService.ackMessage({
				userId,
				channelId,
				messageId,
				mentionCount: 0,
				implicit: {unreadThrough: channel.lastMessageId},
				emitGateway: false,
			});
		}
		const message = await this.channelRepository.messages.getMessage(channelId, messageId);
		if (message) {
			const messageResponse = await buildBroadcastMessageData({
				channel,
				message,
			});
			for (const recipientId of allRecipients) {
				await this.gatewayService.dispatchPresence({
					userId: recipientId,
					event: 'MESSAGE_CREATE',
					data: messageResponse,
				});
			}
		}
	}

	async updateCall({
		userId,
		channelId,
		region,
	}: {
		userId: UserID;
		channelId: ChannelID;
		region?: string | null;
	}): Promise<void> {
		await this.requireCallChannel(channelId, userId);
		const call = await this.gatewayService.getCall(channelId);
		if (!call) {
			throw new NoActiveCallError();
		}
		if (region !== undefined) {
			if (region !== null && region !== AUTOMATIC_VOICE_REGION_ID && region !== call.region) {
				this.ensureCallRegionAccessible(userId, region);
			}
			const selectedRegion =
				region === null || region === AUTOMATIC_VOICE_REGION_ID ? AUTOMATIC_VOICE_REGION_ID : region;
			await this.voiceRoomStore.deleteRoomServer(undefined, channelId);
			if (!fluxerVoiceEnabledNow()) {
				await this.gatewayService.updateCallRegion(channelId, selectedRegion);
				return;
			}
			const moving = await voiceOpsRegionChanged({
				guildId: undefined,
				channelId,
				regionId: selectedRegion === AUTOMATIC_VOICE_REGION_ID ? null : selectedRegion,
				cause: 'call_region',
			});
			if (!moving) await this.voiceRoomStore.fluxerVoice.delete(undefined, channelId);
			const keepFluxerVoice = moving && (await voiceOpsLegacyReplaceReady());
			await this.gatewayService.updateCallRegion(channelId, selectedRegion, {keepFluxerVoice});
		}
	}

	async ringCallRecipients({
		userId,
		channelId,
		recipients,
		requestCache,
	}: {
		userId: UserID;
		channelId: ChannelID;
		recipients?: Array<UserID>;
		requestCache: RequestCache;
	}): Promise<void> {
		const channel = await this.requireCallChannel(channelId, userId);
		if (recipients !== undefined) {
			this.validateExplicitRingRecipients({
				channelRecipientIds: channel.recipientIds,
				userId,
				recipients,
			});
		}
		await this.assertMayRingDm(channel, userId);
		const callerRequestedNoRing = recipients !== undefined && recipients.length === 0;
		const recipientsToNotify = (
			callerRequestedNoRing ? Array.from(channel.recipientIds) : recipients || Array.from(channel.recipientIds)
		).filter((id) => id !== userId);
		const recipientsToRing: Array<UserID> = [];
		if (!callerRequestedNoRing) {
			const candidateRecipientIds =
				channel.type === ChannelTypes.DM
					? Array.from(channel.recipientIds).filter((id) => id !== userId)
					: recipientsToNotify;
			for (const recipientId of candidateRecipientIds) {
				const {ringable, silent} = await this.evaluateRecipientRingPolicy({
					callerId: userId,
					recipientId,
				});
				if (ringable && !silent) {
					recipientsToRing.push(recipientId);
				}
			}
		}
		if (channel.type === ChannelTypes.DM || channel.type === ChannelTypes.GROUP_DM) {
			const callerHasChannelOpen = await this.userRepository.isDmChannelOpen(userId, channelId);
			if (!callerHasChannelOpen) {
				await this.userRepository.openPrivateChannelForUser(userId, channel);
				const channelResponse = await mapChannelToResponse({
					channel,
					currentUserId: userId,
					userCacheService: this.userCacheService,
					requestCache,
				});
				await this.gatewayService.dispatchPresence({
					userId,
					event: 'CHANNEL_CREATE',
					data: channelResponse,
				});
			}
			for (const recipientId of recipientsToNotify) {
				const isOpen = await this.userRepository.isDmChannelOpen(recipientId, channelId);
				if (!isOpen) {
					await this.userRepository.openPrivateChannelForUser(recipientId, channel);
					const channelResponse = await mapChannelToResponse({
						channel,
						currentUserId: recipientId,
						userCacheService: this.userCacheService,
						requestCache,
					});
					await this.gatewayService.dispatchPresence({
						userId: recipientId,
						event: 'CHANNEL_CREATE',
						data: channelResponse,
					});
				}
			}
		}
		const existingCall = await this.gatewayService.getCall(channelId);
		if (!existingCall) {
			if (fluxerVoiceEnabledNow()) {
				await this.startCall({
					channel,
					userId,
					ringing: recipientsToRing,
					suppressNotifications: callerRequestedNoRing,
				});
			} else {
				await this.createOrGetCall({
					userId,
					channelId,
					ringing: recipientsToRing,
					suppressNotifications: callerRequestedNoRing,
				});
			}
		} else {
			if (channel.type === ChannelTypes.GROUP_DM && fluxerVoiceEnabledNow()) {
				void this.holdDirectForRing(channelId, existingCall, userId, recipientsToRing);
			}
			const caller = await this.userCacheService.getUserPartialResponse(userId, requestCache);
			await this.gatewayService.ringCallRecipients(
				channelId,
				recipientsToRing.map((id) => id.toString()),
				{
					id: userId.toString(),
					name: this.resolveCallerName({
						channel,
						userId,
						globalName: caller.global_name,
						username: caller.username,
					}),
					avatar: caller.avatar,
				},
			);
		}
	}

	private async holdDirectForRing(
		channelId: ChannelID,
		call: CallData,
		userId: UserID,
		ringing: ReadonlyArray<UserID>,
	): Promise<void> {
		const present = new Set(call.voice_states.map((state) => state.user_id));
		if (present.size !== 2) return;
		const third = !present.has(userId.toString()) || ringing.some((id) => !present.has(id.toString()));
		if (!third) return;
		const tokens = getFluxerVoiceResources()?.tokens;
		if (tokens === undefined) return;
		const room = voiceRoomName(undefined, channelId);
		try {
			if (!isDirectOn(await getInstanceConfigRepository().getFluxerVoiceConfig())) return;
			const servers = await this.voiceRoomStore.resolveRoomServers(undefined, channelId);
			await Promise.all(
				servers
					.filter((server) => server.backend === 'fluxer_voice')
					.map((server) =>
						tokens.setDirectRing({regionId: server.regionId, serverId: server.serverId}, room, DIRECT_RING_HOLD_MS),
					),
			);
		} catch (error) {
			Logger.warn(
				{error, channelId: channelId.toString()},
				'fluxer_voice direct ring hold did not reach the voice server',
			);
		}
	}

	private async assertMayRingDm(channel: Channel, userId: UserID): Promise<void> {
		if (channel.type !== ChannelTypes.DM) {
			return;
		}
		const dmRecipientIds = Array.from(channel.recipientIds).filter((id) => id !== userId);
		if (dmRecipientIds.length !== 1) {
			return;
		}
		await this.dmPermissionValidator.validate({senderId: userId, recipientId: dmRecipientIds[0]});
		const caller = await this.userRepository.findUnique(userId);
		if (caller) {
			await assertMayStartConversation({
				user: caller,
				targetId: dmRecipientIds[0]!,
				users: this.userRepository,
				messages: this.channelRepository.messages,
				channel,
			});
		}
	}

	private resolveCallerName({
		channel,
		userId,
		globalName,
		username,
	}: {
		channel: Channel;
		userId: UserID;
		globalName: string | null;
		username: string;
	}): string {
		const nickname = channel.nicknames.get(userId.toString());
		if (nickname) {
			return nickname;
		}
		if (globalName) {
			return globalName;
		}
		return username;
	}

	async stopRingingCallRecipients({
		userId,
		channelId,
		recipients,
	}: {
		userId: UserID;
		channelId: ChannelID;
		recipients?: Array<UserID>;
	}): Promise<void> {
		await this.requireCallChannel(channelId, userId);
		const call = await this.gatewayService.getCall(channelId);
		if (!call) {
			throw new NoActiveCallError();
		}
		const toStop = recipients || [userId];
		await this.gatewayService.stopRingingCallRecipients(
			channelId,
			toStop.map((id) => id.toString()),
		);
	}

	private ensureCallRegionAccessible(userId: UserID, region: string): void {
		if (this.voiceAvailabilityService === null) {
			return;
		}
		const context: VoiceAccessContext = {
			requestingUserId: userId,
		};
		const availableRegions = this.voiceAvailabilityService.getAvailableRegions(context);
		const isAllowed = availableRegions.some(
			(availableRegion) => availableRegion.id === region && isRegionPickable(availableRegion),
		);
		if (!isAllowed) {
			throw InputValidationError.fromCode('region', ValidationErrorCodes.INVALID_OR_RESTRICTED_RTC_REGION, {
				region,
			});
		}
	}

	private ensureRequesterIsRecipient({
		channelType,
		channelRecipientIds,
		userId,
	}: {
		channelType: number;
		channelRecipientIds: Set<UserID>;
		userId: UserID;
	}): void {
		if (channelType !== ChannelTypes.DM && channelType !== ChannelTypes.GROUP_DM) {
			return;
		}
		if (!channelRecipientIds.has(userId)) {
			throw new UnknownChannelError();
		}
	}

	private validateExplicitRingRecipients({
		channelRecipientIds,
		userId,
		recipients,
	}: {
		channelRecipientIds: Set<UserID>;
		userId: UserID;
		recipients: Array<UserID>;
	}): void {
		const allowedRecipientIds = new Set(Array.from(channelRecipientIds).filter((id) => id !== userId));
		for (const recipientId of recipients) {
			if (!allowedRecipientIds.has(recipientId)) {
				throw InputValidationError.fromCode('recipients', ValidationErrorCodes.USER_NOT_IN_CHANNEL);
			}
		}
	}
}

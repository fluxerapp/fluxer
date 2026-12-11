// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ChannelID, createEmojiID, type MessageID, type UserID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {ReactionEmojiKey} from '@app/api/channel/repositories/MessageInteractionRepository';
import type {AuthenticatedChannel} from '@app/api/channel/services/AuthenticatedChannel';
import {dispatchChannelEvent} from '@app/api/channel/services/ChannelGatewayDispatch';
import {
	type ResolvedEmoji,
	resolveExpressionEmoji,
} from '@app/api/channel/services/interaction/ExpressionEmojiValidation';
import {
	assertCanInteractWithMessage,
	assertMessageHistoryAccess,
} from '@app/api/channel/services/interaction/MessageInteractionGuards';
import {withReactionWriteLock} from '@app/api/channel/services/interaction/ReactionWriteLock';
import {buildUserPage, type UserPage} from '@app/api/channel/services/interaction/UserPage';
import {ensureTextChannel, isOperationDisabled} from '@app/api/channel/services/message/MessageHelpers';
import {assertThreadInteractionAllowed} from '@app/api/channel/services/thread/ThreadInteractionGuards';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {resolveGuildLimit} from '@app/api/guild/services/content/ExpressionHelpers';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {Channel} from '@app/api/models/Channel';
import type {MessageReaction} from '@app/api/models/MessageReaction';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GuildOperations} from '@fluxer/constants/src/GuildConstants';
import {MAX_REACTIONS_PER_MESSAGE, MAX_USERS_PER_MESSAGE_REACTION} from '@fluxer/constants/src/LimitConstants';
import {MaxReactionsPerMessageError} from '@fluxer/errors/src/domains/channel/MaxReactionsPerMessageError';
import {MaxUsersPerMessageReactionError} from '@fluxer/errors/src/domains/channel/MaxUsersPerMessageReactionError';
import {UnknownMessageError} from '@fluxer/errors/src/domains/channel/UnknownMessageError';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';

const UNICODE_EMOJI_ID = createEmojiID(0n);
const REACTION_CUSTOM_EMOJI_REGEX = /^<?(?:a?:)?[^:<>]*:(\d+)>?$/;
const UNCOUNTED_LIMIT_CHECK_MAX_ROWS = 1_000;

function toParsedEmoji(reaction: MessageReaction): ResolvedEmoji {
	if (reaction.emojiId === UNICODE_EMOJI_ID) {
		return {name: reaction.emojiName};
	}
	return {id: reaction.emojiId.toString(), name: reaction.emojiName, animated: reaction.isEmojiAnimated};
}

export class MessageReactionService {
	private async assertReactionRemovalAllowed(authChannel: AuthenticatedChannel, messageId: MessageID): Promise<void> {
		const {channel, guild} = authChannel;
		ensureTextChannel(channel);
		assertThreadInteractionAllowed(authChannel, 'react', {ignoreTimeout: true});
		await assertMessageHistoryAccess(authChannel, messageId);
		if (isOperationDisabled(guild, GuildOperations.REACTIONS)) {
			throw new FeatureTemporarilyDisabledError();
		}
	}
	constructor(
		private gatewayService: IGatewayService,
		private channelRepository: ChannelRepository,
		private userRepository: UserRepository,
		private guildRepository: GuildRepository,
		private limitConfigService: LimitConfigService,
		private cacheService: ICacheService,
	) {}

	private withReactionLock<T>(
		channelId: ChannelID,
		messageId: MessageID,
		emojiKey: ReactionEmojiKey,
		userId: UserID,
		run: () => Promise<T>,
	): Promise<T> {
		const emojiPart = emojiKey.id ?? Buffer.from(emojiKey.name).toString('hex');
		return withReactionWriteLock({
			cacheService: this.cacheService,
			lockKey: `reaction:${messageId}:${emojiPart}:${userId}`,
			recountKey: `reaction-recount-mark:${messageId}`,
			run,
			markForRecount: () => this.channelRepository.messageInteractions.markReactionsForRecount(channelId, messageId),
		});
	}

	async getUsersForReaction({
		authChannel,
		messageId,
		emoji,
		limit,
		after,
	}: {
		authChannel: AuthenticatedChannel;
		messageId: MessageID;
		emoji: string;
		limit?: number;
		after?: UserID;
	}): Promise<UserPage> {
		const {channel, guild} = authChannel;
		ensureTextChannel(channel);
		await assertMessageHistoryAccess(authChannel, messageId);
		const runtimeMaxUsers = resolveGuildLimit(
			this.limitConfigService,
			'max_users_per_message_reaction',
			MAX_USERS_PER_MESSAGE_REACTION,
			guild?.features ?? null,
		);
		const limitCap = runtimeMaxUsers > 0 ? runtimeMaxUsers : Number.MAX_SAFE_INTEGER;
		const defaultLimit = Math.min(limitCap, 25);
		const requestedLimit = limit !== undefined && Number.isFinite(limit) ? Math.floor(limit) : defaultLimit;
		const validatedLimit = Math.min(Math.max(requestedLimit, 1), limitCap);
		const message = await this.channelRepository.messages.getMessage(channel.id, messageId);
		if (!message) throw new UnknownMessageError();
		const reactions = await this.channelRepository.messageInteractions.listReactionUsers(
			channel.id,
			messageId,
			this.parseReactionEmojiKey(emoji),
			validatedLimit + 1,
			after,
		);
		return buildUserPage(
			this.userRepository,
			reactions.map((reaction) => reaction.userId),
			validatedLimit,
		);
	}

	async addReaction({
		authChannel,
		messageId,
		emoji,
		userId,
		sessionId,
	}: {
		authChannel: AuthenticatedChannel;
		messageId: MessageID;
		emoji: string;
		userId: UserID;
		sessionId?: string;
	}): Promise<void> {
		const channel = authChannel.channel;
		const {guild, hasPermission, checkPermission} = authChannel;
		await assertCanInteractWithMessage({
			authChannel,
			messageId,
			operation: GuildOperations.REACTIONS,
			user: await this.userRepository.findUnique(userId),
		});
		const message = await this.channelRepository.messages.getMessage(channel.id, messageId);
		if (!message) throw new UnknownMessageError();
		const guildFeatures = guild?.features ?? null;
		const maxUsersPerReaction = resolveGuildLimit(
			this.limitConfigService,
			'max_users_per_message_reaction',
			MAX_USERS_PER_MESSAGE_REACTION,
			guildFeatures,
		);
		const maxReactionsPerMessage = resolveGuildLimit(
			this.limitConfigService,
			'max_reactions_per_message',
			MAX_REACTIONS_PER_MESSAGE,
			guildFeatures,
		);
		const emojiKey = this.parseReactionEmojiKey(emoji);
		const addedEmoji = await this.withReactionLock(channel.id, messageId, emojiKey, userId, async () => {
			const userReactionExists = await this.channelRepository.messageInteractions.checkUserReactionExists(
				channel.id,
				messageId,
				userId,
				emojiKey,
			);
			if (userReactionExists) {
				return null;
			}
			const existingReactions = await this.channelRepository.messageInteractions.listReactionUsers(
				channel.id,
				messageId,
				emojiKey,
				1,
			);
			const reactionCount = existingReactions.length;
			if (reactionCount === 0 && guild) {
				await checkPermission(Permissions.ADD_REACTIONS);
			}
			let parsedEmoji: ResolvedEmoji;
			if (reactionCount > 0) {
				parsedEmoji = toParsedEmoji(existingReactions[0]);
			} else {
				parsedEmoji = await this.validateEmoji({
					emojiKey,
					guildId: channel.guildId?.toString() || undefined,
					userId,
					hasPermission: channel.guildId ? hasPermission : undefined,
				});
			}
			if (await this.reactionUsersAtLimit(channel.id, messageId, emojiKey, reactionCount, maxUsersPerReaction)) {
				throw new MaxUsersPerMessageReactionError(maxUsersPerReaction);
			}
			if (reactionCount === 0) {
				const uniqueReactionCount = await this.channelRepository.messageInteractions.countUniqueReactions(
					channel.id,
					messageId,
					maxReactionsPerMessage,
				);
				if (uniqueReactionCount >= maxReactionsPerMessage) {
					throw new MaxReactionsPerMessageError(maxReactionsPerMessage);
				}
			}
			await this.channelRepository.messageInteractions.addReaction(
				channel.id,
				messageId,
				userId,
				parsedEmoji.name,
				emojiKey.id,
				parsedEmoji.animated ?? false,
			);
			return parsedEmoji;
		});
		if (!addedEmoji) return;
		await this.dispatchMessageReactionAdd({
			channel,
			messageId,
			emoji: addedEmoji,
			userId,
			sessionId,
		});
	}

	async removeReaction({
		authChannel,
		messageId,
		emoji,
		targetId,
		sessionId,
		actorId,
	}: {
		authChannel: AuthenticatedChannel;
		messageId: MessageID;
		emoji: string;
		targetId: UserID;
		sessionId?: string;
		actorId: UserID;
	}): Promise<void> {
		const channel = authChannel.channel;
		const {hasPermission} = authChannel;
		await this.assertReactionRemovalAllowed(authChannel, messageId);
		const emojiKey = this.parseReactionEmojiKey(emoji);
		const message = await this.channelRepository.messages.getMessage(channel.id, messageId);
		if (!message) return;
		const isRemovingOwnReaction = targetId === actorId;
		if (!isRemovingOwnReaction) {
			await this.assertCanModerateMessageReactions({channel, hasPermission});
		}
		const parsedEmoji = await this.findStoredEmoji(channel.id, messageId, emojiKey);
		if (!parsedEmoji) return;
		const removed = await this.withReactionLock(channel.id, messageId, emojiKey, targetId, () =>
			this.channelRepository.messageInteractions.removeReaction(channel.id, messageId, targetId, emojiKey),
		);
		if (!removed) return;
		await this.dispatchMessageReactionRemove({
			channel,
			messageId,
			emoji: parsedEmoji,
			userId: targetId,
			sessionId,
		});
	}

	async removeAllReactionsForEmoji({
		authChannel,
		messageId,
		emoji,
	}: {
		authChannel: AuthenticatedChannel;
		messageId: MessageID;
		emoji: string;
	}): Promise<void> {
		const channel = authChannel.channel;
		const {hasPermission} = authChannel;
		await this.assertReactionRemovalAllowed(authChannel, messageId);
		const emojiKey = this.parseReactionEmojiKey(emoji);
		const message = await this.channelRepository.messages.getMessage(channel.id, messageId);
		if (!message) return;
		await this.assertCanModerateMessageReactions({channel, hasPermission});
		const parsedEmoji = await this.findStoredEmoji(channel.id, messageId, emojiKey);
		if (!parsedEmoji) return;
		await this.channelRepository.messageInteractions.removeAllReactionsForEmoji(channel.id, messageId, emojiKey);
		await this.dispatchMessageReactionRemoveAllForEmoji({
			channel,
			messageId,
			emoji: parsedEmoji,
		});
	}

	async removeAllReactions({
		authChannel,
		messageId,
	}: {
		authChannel: AuthenticatedChannel;
		messageId: MessageID;
	}): Promise<void> {
		const channel = authChannel.channel;
		const {hasPermission} = authChannel;
		await this.assertReactionRemovalAllowed(authChannel, messageId);
		const message = await this.channelRepository.messages.getMessage(channel.id, messageId);
		if (!message) return;
		await this.assertCanModerateMessageReactions({channel, hasPermission});
		await this.channelRepository.messageInteractions.removeAllReactions(channel.id, messageId);
		await this.dispatchMessageReactionRemoveAll({channel, messageId});
	}

	private async assertCanModerateMessageReactions({
		channel,
		hasPermission,
	}: {
		channel: Channel;
		hasPermission: (permission: bigint) => Promise<boolean>;
	}): Promise<void> {
		if (!channel.guildId) {
			throw new MissingPermissionsError();
		}
		const canManageMessages = await hasPermission(Permissions.MANAGE_MESSAGES);
		if (!canManageMessages) {
			throw new MissingPermissionsError();
		}
	}

	private async reactionUsersAtLimit(
		channelId: ChannelID,
		messageId: MessageID,
		emojiKey: ReactionEmojiKey,
		knownUsers: number,
		maxUsers: number,
	): Promise<boolean> {
		if (knownUsers >= maxUsers) return true;
		if (knownUsers === 0) return false;
		const counted = await this.channelRepository.messageInteractions.countReactionUsers(channelId, messageId, emojiKey);
		if (counted !== null) return counted >= maxUsers;
		if (maxUsers > UNCOUNTED_LIMIT_CHECK_MAX_ROWS) return false;
		const users = await this.channelRepository.messageInteractions.listReactionUsers(
			channelId,
			messageId,
			emojiKey,
			maxUsers,
		);
		return users.length >= maxUsers;
	}

	private parseReactionEmojiKey(emoji: string): ReactionEmojiKey {
		const decodedEmoji = decodeURIComponent(emoji);
		const customEmojiMatch = decodedEmoji.match(REACTION_CUSTOM_EMOJI_REGEX);
		if (customEmojiMatch) {
			return {id: createEmojiID(BigInt(customEmojiMatch[1]))};
		}
		return {name: decodedEmoji};
	}

	private async findStoredEmoji(
		channelId: ChannelID,
		messageId: MessageID,
		emojiKey: ReactionEmojiKey,
	): Promise<ResolvedEmoji | null> {
		const [reaction] = await this.channelRepository.messageInteractions.listReactionUsers(
			channelId,
			messageId,
			emojiKey,
			1,
		);
		if (reaction) return toParsedEmoji(reaction);
		return emojiKey.id === undefined ? {name: emojiKey.name} : null;
	}

	private validateEmoji(params: {
		emojiKey: ReactionEmojiKey;
		guildId?: string | undefined;
		userId?: UserID;
		hasPermission?: (permission: bigint) => Promise<boolean>;
	}): Promise<ResolvedEmoji> {
		return resolveExpressionEmoji({
			...params,
			field: 'emoji',
			userRepository: this.userRepository,
			guildRepository: this.guildRepository,
			limitConfigService: this.limitConfigService,
		});
	}

	private async dispatchMessageReactionAdd(params: {
		channel: Channel;
		messageId: MessageID;
		emoji: ResolvedEmoji;
		userId: UserID;
		sessionId?: string;
	}): Promise<void> {
		await dispatchChannelEvent({
			gatewayService: this.gatewayService,
			channel: params.channel,
			event: 'MESSAGE_REACTION_ADD',
			data: {
				channel_id: params.channel.id.toString(),
				message_id: params.messageId.toString(),
				emoji: params.emoji,
				user_id: params.userId.toString(),
				session_id: params.sessionId,
			},
		});
	}

	private async dispatchMessageReactionRemove(params: {
		channel: Channel;
		messageId: MessageID;
		emoji: ResolvedEmoji;
		userId: UserID;
		sessionId?: string;
	}): Promise<void> {
		await dispatchChannelEvent({
			gatewayService: this.gatewayService,
			channel: params.channel,
			event: 'MESSAGE_REACTION_REMOVE',
			data: {
				channel_id: params.channel.id.toString(),
				message_id: params.messageId.toString(),
				emoji: params.emoji,
				user_id: params.userId.toString(),
				session_id: params.sessionId,
			},
		});
	}

	private async dispatchMessageReactionRemoveAllForEmoji(params: {
		channel: Channel;
		messageId: MessageID;
		emoji: ResolvedEmoji;
	}): Promise<void> {
		await dispatchChannelEvent({
			gatewayService: this.gatewayService,
			channel: params.channel,
			event: 'MESSAGE_REACTION_REMOVE_EMOJI',
			data: {
				channel_id: params.channel.id.toString(),
				message_id: params.messageId.toString(),
				emoji: params.emoji,
			},
		});
	}

	private async dispatchMessageReactionRemoveAll(params: {channel: Channel; messageId: MessageID}): Promise<void> {
		await dispatchChannelEvent({
			gatewayService: this.gatewayService,
			channel: params.channel,
			event: 'MESSAGE_REACTION_REMOVE_ALL',
			data: {
				channel_id: params.channel.id.toString(),
				message_id: params.messageId.toString(),
			},
		});
	}
}

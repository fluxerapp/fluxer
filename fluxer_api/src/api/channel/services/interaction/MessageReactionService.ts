// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ChannelID, createEmojiID, type MessageID, type UserID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {ReactionEmojiKey} from '@app/api/channel/repositories/MessageInteractionRepository';
import type {AuthenticatedChannel} from '@app/api/channel/services/AuthenticatedChannel';
import {dispatchChannelEvent} from '@app/api/channel/services/ChannelGatewayDispatch';
import {withReactionWriteLock} from '@app/api/channel/services/interaction/ReactionWriteLock';
import {ensureTextChannel, isOperationDisabled} from '@app/api/channel/services/message/MessageHelpers';
import {assertThreadInteractionAllowed} from '@app/api/channel/services/thread/ThreadInteractionGuards';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {resolveGuildLimit} from '@app/api/guild/services/content/ExpressionHelpers';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {Channel} from '@app/api/models/Channel';
import type {MessageReaction} from '@app/api/models/MessageReaction';
import {assertAccountNotLimited} from '@app/api/user/AccountLimit';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {mapUserToPartialResponse} from '@app/api/user/UserMappers';
import {checkUserGlobalExpressions} from '@app/api/utils/EmojiUtils';
import {assertGuildMemberCanCommunicate} from '@app/api/utils/GuildCommunicationUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GuildOperations} from '@fluxer/constants/src/GuildConstants';
import {MAX_REACTIONS_PER_MESSAGE, MAX_USERS_PER_MESSAGE_REACTION} from '@fluxer/constants/src/LimitConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {MaxReactionsPerMessageError} from '@fluxer/errors/src/domains/channel/MaxReactionsPerMessageError';
import {MaxUsersPerMessageReactionError} from '@fluxer/errors/src/domains/channel/MaxUsersPerMessageReactionError';
import {UnknownMessageError} from '@fluxer/errors/src/domains/channel/UnknownMessageError';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import type {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {isValidSingleUnicodeEmoji} from '@fluxer/schema/src/primitives/EmojiValidators';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';

interface ParsedEmoji {
	id?: string;
	name: string;
	animated?: boolean;
}

const UNICODE_EMOJI_ID = createEmojiID(0n);
const REACTION_CUSTOM_EMOJI_REGEX = /^<?(?:a?:)?[^:<>]*:(\d+)>?$/;
const UNCOUNTED_LIMIT_CHECK_MAX_ROWS = 1_000;

function toParsedEmoji(reaction: MessageReaction): ParsedEmoji {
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
		await this.assertMessageHistoryAccess({authChannel, messageId});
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

	private async assertMessageHistoryAccess({
		authChannel,
		messageId,
	}: {
		authChannel: AuthenticatedChannel;
		messageId: MessageID;
	}): Promise<void> {
		const {guild, hasPermission} = authChannel;
		if (!guild) {
			return;
		}
		if (await hasPermission(Permissions.READ_MESSAGE_HISTORY)) {
			return;
		}
		const cutoff = guild.message_history_cutoff;
		if (!cutoff || snowflakeToDate(messageId).getTime() < new Date(cutoff).getTime()) {
			throw new UnknownMessageError();
		}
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
	}): Promise<{
		users: Array<UserPartialResponse>;
		has_more: boolean;
		next_after: string | null;
	}> {
		const {channel, guild} = authChannel;
		ensureTextChannel(channel);
		await this.assertMessageHistoryAccess({authChannel, messageId});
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
		const hasMore = reactions.length > validatedLimit;
		const pageReactions = hasMore ? reactions.slice(0, validatedLimit) : reactions;
		if (!pageReactions.length) return {users: [], has_more: false, next_after: null};
		const nextAfter = hasMore ? pageReactions[pageReactions.length - 1].userId.toString() : null;
		const userIds = pageReactions.map((reaction: MessageReaction) => reaction.userId);
		const users = await this.userRepository.listUsers(userIds);
		const usersById = new Map(users.map((user) => [user.id.toString(), user]));
		const orderedUsers = pageReactions.flatMap((reaction) => {
			const user = usersById.get(reaction.userId.toString());
			return user ? [user] : [];
		});
		return {
			users: orderedUsers.map((user) => mapUserToPartialResponse(user)),
			has_more: hasMore,
			next_after: nextAfter,
		};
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
		ensureTextChannel(channel);
		assertThreadInteractionAllowed(authChannel, 'react');
		assertGuildMemberCanCommunicate(authChannel.member);
		await this.assertMessageHistoryAccess({authChannel, messageId});
		if (isOperationDisabled(guild, GuildOperations.REACTIONS)) {
			throw new FeatureTemporarilyDisabledError();
		}
		const message = await this.channelRepository.messages.getMessage(channel.id, messageId);
		if (!message) throw new UnknownMessageError();
		const requestingUser = await this.userRepository.findUnique(userId);
		if (requestingUser) {
			assertAccountNotLimited(requestingUser);
		}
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
			let parsedEmoji: ParsedEmoji;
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
	): Promise<ParsedEmoji | null> {
		const [reaction] = await this.channelRepository.messageInteractions.listReactionUsers(
			channelId,
			messageId,
			emojiKey,
			1,
		);
		if (reaction) return toParsedEmoji(reaction);
		return emojiKey.id === undefined ? {name: emojiKey.name} : null;
	}

	private async validateEmoji({
		emojiKey,
		guildId,
		userId,
		hasPermission,
	}: {
		emojiKey: ReactionEmojiKey;
		guildId?: string | undefined;
		userId?: UserID;
		hasPermission?: (permission: bigint) => Promise<boolean>;
	}): Promise<ParsedEmoji> {
		if (emojiKey.id !== undefined) {
			const hasGlobalExpressions = userId
				? await checkUserGlobalExpressions(userId, this.userRepository, this.limitConfigService)
				: 0;
			const emoji = await this.guildRepository.getEmojiById(emojiKey.id);
			if (!emoji) {
				throw InputValidationError.fromCode('emoji', ValidationErrorCodes.CUSTOM_EMOJI_NOT_FOUND);
			}
			const isExternalEmoji = emoji.guildId.toString() !== guildId;
			if (hasGlobalExpressions === 0 && isExternalEmoji) {
				throw InputValidationError.fromCode('emoji', ValidationErrorCodes.CUSTOM_EMOJIS_REQUIRE_PREMIUM_OUTSIDE_SOURCE);
			}
			if (hasPermission && isExternalEmoji) {
				const canUseExternalEmojis = await hasPermission(Permissions.USE_EXTERNAL_EMOJIS);
				if (!canUseExternalEmojis) {
					throw new MissingPermissionsError();
				}
			}
			return {
				id: emojiKey.id.toString(),
				name: emoji.name,
				animated: emoji.isAnimated,
			};
		}
		if (!isValidSingleUnicodeEmoji(emojiKey.name)) {
			throw InputValidationError.fromCode('emoji', ValidationErrorCodes.NOT_A_VALID_UNICODE_EMOJI);
		}
		return {name: emojiKey.name};
	}

	private async dispatchMessageReactionAdd(params: {
		channel: Channel;
		messageId: MessageID;
		emoji: ParsedEmoji;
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
		emoji: ParsedEmoji;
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
		emoji: ParsedEmoji;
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

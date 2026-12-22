// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, MessageID, UserID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {AuthenticatedChannel} from '@app/api/channel/services/AuthenticatedChannel';
import {MessageInteractionAuthService} from '@app/api/channel/services/interaction/MessageInteractionAuthService';
import {MessagePinService} from '@app/api/channel/services/interaction/MessagePinService';
import {MessageReactionService} from '@app/api/channel/services/interaction/MessageReactionService';
import {MessageReadStateService} from '@app/api/channel/services/interaction/MessageReadStateService';
import {PollVoteService} from '@app/api/channel/services/interaction/PollVoteService';
import type {UserPage} from '@app/api/channel/services/interaction/UserPage';
import {MessageChannelAuthService} from '@app/api/channel/services/message/MessageChannelAuthService';
import type {MessagePersistenceService} from '@app/api/channel/services/message/MessagePersistenceService';
import {maskThreadArtifactsFor} from '@app/api/channel/services/message/ThreadMessageResponses';
import {assertThreadAllowed} from '@app/api/channel/services/thread/ThreadDenials';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import type {GuildAuditLogService} from '@app/api/guild/GuildAuditLogService';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import type {Channel} from '@app/api/models/Channel';
import type {User} from '@app/api/models/User';
import {
	assertMayStartConversation,
	getNewConversationLimit,
	oneToOneDmRecipient,
} from '@app/api/user/NewConversationLimit';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {assertGuildMemberCanCommunicate} from '@app/api/utils/GuildCommunicationUtils';
import {ChannelTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {threadWriteBlock} from '@fluxer/constants/src/ThreadPermissionUtils';
import {InvalidChannelTypeError} from '@fluxer/errors/src/domains/channel/InvalidChannelTypeError';
import {NewConversationsLimitedError} from '@fluxer/errors/src/domains/user/NewConversationsLimitedError';
import type {ChannelPinResponse, MessageResponse} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';

export class MessageInteractionService {
	readonly authService: MessageInteractionAuthService;
	private pinAuthService: MessageChannelAuthService;
	private readStateService: MessageReadStateService;
	private pinService: MessagePinService;
	private reactionService: MessageReactionService;
	private pollVoteService: PollVoteService;

	constructor(
		private channelRepository: ChannelRepository,
		private userRepository: UserRepository,
		guildRepository: GuildRepository,
		gatewayService: IGatewayService,
		snowflakeService: ISnowflakeService,
		messagePersistenceService: MessagePersistenceService,
		guildAuditLogService: GuildAuditLogService,
		limitConfigService: LimitConfigService,
		cacheService: ICacheService,
	) {
		this.authService = new MessageInteractionAuthService(
			channelRepository,
			userRepository,
			guildRepository,
			gatewayService,
		);
		this.pinAuthService = new MessageChannelAuthService(
			channelRepository,
			userRepository,
			guildRepository,
			gatewayService,
		);
		this.readStateService = new MessageReadStateService(gatewayService);
		this.pinService = new MessagePinService(
			gatewayService,
			channelRepository,
			snowflakeService,
			messagePersistenceService,
			guildAuditLogService,
		);
		this.reactionService = new MessageReactionService(
			gatewayService,
			channelRepository,
			userRepository,
			guildRepository,
			limitConfigService,
			cacheService,
		);
		this.pollVoteService = new PollVoteService(
			gatewayService,
			channelRepository,
			userRepository,
			limitConfigService,
			cacheService,
		);
	}

	async startTyping({
		userId,
		channelId,
		viewer,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
	}): Promise<AuthenticatedChannel> {
		const authChannel = await this.authService.getChannelAuthenticated({userId, channelId, viewer});
		if (authChannel.channel.isThreadOnly()) throw new InvalidChannelTypeError();
		await authChannel.checkPermission(Permissions.SEND_MESSAGES);
		assertGuildMemberCanCommunicate(authChannel.member);
		if (authChannel.thread) {
			assertThreadAllowed(threadWriteBlock('send', authChannel.thread.actor));
		}
		if (!authChannel.guild && (await this.startsNewConversation(authChannel.channel, userId))) return authChannel;
		await this.readStateService.startTyping({authChannel, userId});
		return authChannel;
	}

	async getChannelPins({
		userId,
		viewer,
		channelId,
		beforeTimestamp,
		limit,
		includeSaved,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		beforeTimestamp?: Date;
		limit?: number;
		includeSaved: boolean;
	}): Promise<{
		items: Array<ChannelPinResponse>;
		has_more: boolean;
	}> {
		const authChannel = await this.pinAuthService.getChannelAuthenticated({
			userId,
			channelId,
			viewer,
			access: 'visitor_read',
		});
		const pins = await this.pinService.getChannelPins({authChannel, userId, beforeTimestamp, limit, includeSaved});
		const original = pins.items.map((item) => item.message as MessageResponse);
		const messages = maskThreadArtifactsFor(viewer, authChannel.channel.guildId, original);
		if (messages === original) return pins;
		const byId = new Map(messages.map((message) => [message.id, message]));
		return {
			...pins,
			items: pins.items.flatMap((item) => {
				const message = byId.get(item.message.id);
				return message ? [{...item, message}] : [];
			}),
		};
	}

	async pinMessage({
		userId,
		viewer,
		channelId,
		messageId,
		requestCache,
		auditLogReason,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		messageId: MessageID;
		requestCache: RequestCache;
		auditLogReason?: string | null;
	}): Promise<void> {
		const authChannel = await this.authService.getChannelAuthenticated({userId, channelId, viewer});
		if (!authChannel.guild && authChannel.channel.type !== ChannelTypes.DM_PERSONAL_NOTES) {
			await this.authService.validateDMSendPermissions({channel: authChannel.channel, userId});
			await this.assertConversationAllowed(authChannel.channel, userId);
		}
		await this.pinService.pinMessage({authChannel, messageId, userId, requestCache, auditLogReason});
	}

	async unpinMessage({
		userId,
		viewer,
		channelId,
		messageId,
		auditLogReason,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		messageId: MessageID;
		auditLogReason?: string | null;
	}): Promise<void> {
		const authChannel = await this.authService.getChannelAuthenticated({userId, channelId, viewer});
		if (!authChannel.guild && authChannel.channel.type !== ChannelTypes.DM_PERSONAL_NOTES) {
			await this.authService.validateDMSendPermissions({channel: authChannel.channel, userId});
		}
		await this.pinService.unpinMessage({authChannel, messageId, userId, auditLogReason});
	}

	async getUsersForReaction({
		userId,
		viewer,
		channelId,
		messageId,
		emoji,
		limit,
		after,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		messageId: MessageID;
		emoji: string;
		limit?: number;
		after?: UserID;
	}): Promise<UserPage> {
		const authChannel = await this.authService.getChannelAuthenticated({userId, channelId, viewer});
		return this.reactionService.getUsersForReaction({authChannel, messageId, emoji, limit, after});
	}

	async addReaction({
		userId,
		viewer,
		sessionId,
		channelId,
		messageId,
		emoji,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		sessionId?: string;
		channelId: ChannelID;
		messageId: MessageID;
		emoji: string;
		requestCache: RequestCache;
	}): Promise<void> {
		const authChannel = await this.authService.getChannelAuthenticated({userId, channelId, viewer});
		if (!authChannel.guild) {
			await this.assertConversationAllowed(authChannel.channel, userId);
		}
		await this.reactionService.addReaction({authChannel, messageId, emoji, userId, sessionId});
	}

	async setPollVotes({
		user,
		viewer,
		sessionId,
		channelId,
		messageId,
		answerIds,
		chargeVoteEvents,
	}: {
		user: User;
		viewer: ThreadViewer;
		sessionId?: string;
		channelId: ChannelID;
		messageId: MessageID;
		answerIds: ReadonlyArray<number>;
		chargeVoteEvents: (count: number) => Promise<void>;
	}): Promise<void> {
		const authChannel = await this.authService.getChannelAuthenticated({userId: user.id, channelId, viewer});
		if (!authChannel.guild) {
			await this.assertConversationAllowed(authChannel.channel, user.id);
		}
		await this.pollVoteService.setVotes({authChannel, user, messageId, answerIds, sessionId, chargeVoteEvents});
	}

	async getPollVoters({
		userId,
		viewer,
		channelId,
		messageId,
		answerId,
		limit,
		after,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		messageId: MessageID;
		answerId: number;
		limit?: number;
		after?: UserID;
	}): Promise<UserPage> {
		const authChannel = await this.authService.getChannelAuthenticated({userId, channelId, viewer});
		return this.pollVoteService.getVoters({authChannel, userId, messageId, answerId, limit, after});
	}

	removeOpenPollVotes(userId: UserID, guildId: GuildID | null, castBefore: Date | null): Promise<number> {
		return this.pollVoteService.removeOpenVotes(userId, guildId, castBefore);
	}

	private async startsNewConversation(channel: Channel, userId: UserID): Promise<boolean> {
		try {
			await this.assertConversationAllowed(channel, userId);
			return false;
		} catch (error) {
			if (error instanceof NewConversationsLimitedError) return true;
			throw error;
		}
	}

	private async assertConversationAllowed(channel: Channel, userId: UserID): Promise<void> {
		const targetId = oneToOneDmRecipient(channel, userId);
		if (targetId === null || !(await getNewConversationLimit(userId))) return;
		const user = await this.userRepository.findUnique(userId);
		if (!user) return;
		await assertMayStartConversation({
			user,
			targetId,
			users: this.userRepository,
			messages: this.channelRepository.messages,
			channel,
		});
	}

	async removeReaction({
		userId,
		viewer,
		sessionId,
		channelId,
		messageId,
		emoji,
		targetId,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		sessionId?: string;
		channelId: ChannelID;
		messageId: MessageID;
		emoji: string;
		targetId: UserID;
	}): Promise<void> {
		const authChannel = await this.authService.getChannelAuthenticated({userId, channelId, viewer});
		await this.reactionService.removeReaction({authChannel, messageId, emoji, targetId, sessionId, actorId: userId});
	}

	async removeOwnReaction({
		userId,
		viewer,
		sessionId,
		channelId,
		messageId,
		emoji,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		sessionId?: string;
		channelId: ChannelID;
		messageId: MessageID;
		emoji: string;
	}): Promise<void> {
		await this.removeReaction({userId, viewer, sessionId, channelId, messageId, emoji, targetId: userId});
	}

	async removeAllReactionsForEmoji({
		userId,
		viewer,
		channelId,
		messageId,
		emoji,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		messageId: MessageID;
		emoji: string;
	}): Promise<void> {
		const authChannel = await this.authService.getChannelAuthenticated({userId, channelId, viewer});
		await this.reactionService.removeAllReactionsForEmoji({authChannel, messageId, emoji});
	}

	async removeAllReactions({
		userId,
		viewer,
		channelId,
		messageId,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		messageId: MessageID;
	}): Promise<void> {
		const authChannel = await this.authService.getChannelAuthenticated({userId, channelId, viewer});
		await this.reactionService.removeAllReactions({authChannel, messageId});
	}
}

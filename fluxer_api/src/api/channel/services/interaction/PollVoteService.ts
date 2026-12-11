// SPDX-License-Identifier: AGPL-3.0-or-later

import type {MessageID, UserID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {AuthenticatedChannel} from '@app/api/channel/services/AuthenticatedChannel';
import {dispatchChannelEvent} from '@app/api/channel/services/ChannelGatewayDispatch';
import {
	assertCanInteractWithMessage,
	assertMessageHistoryAccess,
} from '@app/api/channel/services/interaction/MessageInteractionGuards';
import {withReactionWriteLock} from '@app/api/channel/services/interaction/ReactionWriteLock';
import {buildUserPage, type UserPage} from '@app/api/channel/services/interaction/UserPage';
import {ensureTextChannel} from '@app/api/channel/services/message/MessageHelpers';
import type {GatewayDispatchEvent} from '@app/api/constants/Gateway';
import type {MessagePoll} from '@app/api/database/types/MessageTypes';
import {resolveGuildLimit} from '@app/api/guild/services/content/ExpressionHelpers';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {Channel} from '@app/api/models/Channel';
import type {User} from '@app/api/models/User';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GuildOperations} from '@fluxer/constants/src/GuildConstants';
import {MAX_POLL_VOTES_PER_ANSWER} from '@fluxer/constants/src/LimitConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {BotsCannotVoteError} from '@fluxer/errors/src/domains/channel/BotsCannotVoteError';
import {CannotSelectMultipleAnswersError} from '@fluxer/errors/src/domains/channel/CannotSelectMultipleAnswersError';
import {MaxPollVotesError} from '@fluxer/errors/src/domains/channel/MaxPollVotesError';
import {NotAPollMessageError} from '@fluxer/errors/src/domains/channel/NotAPollMessageError';
import {PollExpiredError} from '@fluxer/errors/src/domains/channel/PollExpiredError';
import {UnknownMessageError} from '@fluxer/errors/src/domains/channel/UnknownMessageError';
import {UnknownPollAnswerError} from '@fluxer/errors/src/domains/channel/UnknownPollAnswerError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';

const DEFAULT_VOTERS_LIMIT = 25;

interface VoteChange {
	event: Extract<GatewayDispatchEvent, 'MESSAGE_POLL_VOTE_ADD' | 'MESSAGE_POLL_VOTE_REMOVE'>;
	answerId: number;
}

export class PollVoteService {
	constructor(
		private readonly gatewayService: IGatewayService,
		private readonly channelRepository: ChannelRepository,
		private readonly userRepository: UserRepository,
		private readonly limitConfigService: LimitConfigService,
		private readonly cacheService: ICacheService,
	) {}

	private async loadPoll(channel: Channel, messageId: MessageID): Promise<MessagePoll> {
		const message = await this.channelRepository.messages.getMessage(channel.id, messageId);
		if (!message) throw new UnknownMessageError();
		if (!message.poll) throw new NotAPollMessageError();
		return message.poll;
	}

	async setVotes({
		authChannel,
		user,
		messageId,
		answerIds,
		sessionId,
		chargeVoteEvents,
	}: {
		authChannel: AuthenticatedChannel;
		user: User;
		messageId: MessageID;
		answerIds: ReadonlyArray<number>;
		sessionId?: string;
		chargeVoteEvents: (count: number) => Promise<void>;
	}): Promise<void> {
		if (user.isBot) throw new BotsCannotVoteError();
		const {channel, guild} = authChannel;
		await assertCanInteractWithMessage({authChannel, messageId, operation: GuildOperations.POLLS, user});
		const requested = new Set(answerIds);
		if (requested.size !== answerIds.length) {
			throw InputValidationError.fromCode('answer_ids', ValidationErrorCodes.DUPLICATE_POLL_ANSWER_IDS_NOT_ALLOWED);
		}
		const poll = await this.loadPoll(channel, messageId);
		const polls = this.channelRepository.polls;
		await this.assertPollOpen(channel, messageId, poll);
		const pollAnswerIds = (poll.answers ?? []).map((answer) => answer.answer_id);
		for (const answerId of requested) {
			if (!pollAnswerIds.includes(answerId)) throw new UnknownPollAnswerError();
		}
		if (requested.size > 1 && !poll.allow_multiselect) throw new CannotSelectMultipleAnswersError();
		const maxVotes = resolveGuildLimit(
			this.limitConfigService,
			'max_poll_votes_per_answer',
			MAX_POLL_VOTES_PER_ANSWER,
			guild?.features ?? null,
		);
		const changes = await withReactionWriteLock({
			cacheService: this.cacheService,
			lockKey: `poll-vote:${messageId}:${user.id}`,
			recountKey: polls.recountKey(channel.id, messageId),
			markForRecount: () => polls.markForRecount(channel.id, messageId),
			run: async (): Promise<Array<VoteChange>> => {
				const [current, fresh] = await Promise.all([
					polls.getUserVotes(channel.id, messageId, user.id, pollAnswerIds),
					this.loadPoll(channel, messageId),
				]);
				await this.assertPollOpen(channel, messageId, fresh);
				const currentIds = new Set(current.map((vote) => vote.answerId));
				const removed = current.filter((vote) => !requested.has(vote.answerId));
				const added = [...requested].filter((answerId) => !currentIds.has(answerId));
				await chargeVoteEvents(removed.length + added.length);
				if (added.length > 0) {
					const counts = await polls.countAnswers(channel.id, messageId, added);
					if (counts && added.some((answerId) => (counts.get(answerId) ?? 0) >= maxVotes)) {
						throw new MaxPollVotesError(maxVotes);
					}
				}
				await Promise.all([
					...removed.map((vote) => polls.removeVote(channel.id, messageId, user.id, vote)),
					...added.map((answerId) => polls.addVote(channel.id, messageId, user.id, answerId)),
				]);
				return [
					...removed.map((vote): VoteChange => ({event: 'MESSAGE_POLL_VOTE_REMOVE', answerId: vote.answerId})),
					...added.map((answerId): VoteChange => ({event: 'MESSAGE_POLL_VOTE_ADD', answerId})),
				];
			},
		});
		if (!poll.anonymous_voting) {
			await Promise.all(
				changes.map((change) => this.dispatchVoteChange({channel, messageId, userId: user.id, change, sessionId})),
			);
			return;
		}
		await Promise.all(changes.map((change) => this.dispatchAnonymousVoteChange({channel, messageId, change})));
		if (changes.length > 0) {
			await this.dispatchOwnVotes({channel, messageId, userId: user.id, answerIds: [...requested]});
		}
	}

	private async assertPollOpen(channel: Channel, messageId: MessageID, poll: MessagePoll): Promise<void> {
		if (!poll.expiry || poll.expiry.getTime() <= Date.now()) throw new PollExpiredError();
		if ((await this.channelRepository.polls.getFinalState(channel.id, messageId)).finalized) {
			throw new PollExpiredError();
		}
	}

	async getVoters({
		authChannel,
		messageId,
		answerId,
		limit,
		after,
	}: {
		authChannel: AuthenticatedChannel;
		messageId: MessageID;
		answerId: number;
		limit?: number;
		after?: UserID;
	}): Promise<UserPage> {
		const {channel, guild, hasPermission} = authChannel;
		ensureTextChannel(channel);
		await assertMessageHistoryAccess(authChannel, messageId);
		const poll = await this.loadPoll(channel, messageId);
		if (!(poll.answers ?? []).some((answer) => answer.answer_id === answerId)) throw new UnknownPollAnswerError();
		if (poll.anonymous_voting && !(await this.canSeeAnonymousVotes(guild, hasPermission))) {
			throw new MissingPermissionsError();
		}
		const pageLimit = limit ?? DEFAULT_VOTERS_LIMIT;
		const voterIds = await this.channelRepository.polls.listVoters(
			channel.id,
			messageId,
			answerId,
			pageLimit + 1,
			after,
		);
		return buildUserPage(this.userRepository, voterIds, pageLimit);
	}

	private async canSeeAnonymousVotes(
		guild: AuthenticatedChannel['guild'],
		hasPermission: AuthenticatedChannel['hasPermission'],
	): Promise<boolean> {
		if (!guild) return false;
		if (await hasPermission(Permissions.MANAGE_MESSAGES)) return true;
		return hasPermission(Permissions.SEE_VOTES_ON_ANONYMOUS_POLLS);
	}

	private async dispatchVoteChange({
		channel,
		messageId,
		userId,
		change,
		sessionId,
	}: {
		channel: Channel;
		messageId: MessageID;
		userId: UserID;
		change: VoteChange;
		sessionId?: string;
	}): Promise<void> {
		await dispatchChannelEvent({
			gatewayService: this.gatewayService,
			channel,
			event: change.event,
			data: {
				user_id: userId.toString(),
				channel_id: channel.id.toString(),
				message_id: messageId.toString(),
				...(channel.guildId ? {guild_id: channel.guildId.toString()} : {}),
				answer_id: change.answerId,
				session_id: sessionId,
			},
		});
	}

	private async dispatchAnonymousVoteChange({
		channel,
		messageId,
		change,
	}: {
		channel: Channel;
		messageId: MessageID;
		change: VoteChange;
	}): Promise<void> {
		await dispatchChannelEvent({
			gatewayService: this.gatewayService,
			channel,
			event: change.event,
			data: {
				channel_id: channel.id.toString(),
				message_id: messageId.toString(),
				...(channel.guildId ? {guild_id: channel.guildId.toString()} : {}),
				answer_id: change.answerId,
			},
		});
	}

	private async dispatchOwnVotes({
		channel,
		messageId,
		userId,
		answerIds,
	}: {
		channel: Channel;
		messageId: MessageID;
		userId: UserID;
		answerIds: ReadonlyArray<number>;
	}): Promise<void> {
		await this.gatewayService.dispatchPresence({
			userId,
			event: 'MESSAGE_POLL_OWN_VOTES_UPDATE',
			data: {
				channel_id: channel.id.toString(),
				message_id: messageId.toString(),
				...(channel.guildId ? {guild_id: channel.guildId.toString()} : {}),
				answer_ids: [...answerIds].sort((left, right) => left - right),
			},
		});
	}
}

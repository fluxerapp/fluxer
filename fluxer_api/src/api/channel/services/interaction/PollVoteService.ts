// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, MessageID, UserID} from '@app/api/BrandedTypes';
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
import {PollResultsVisibility, pollResultsVisible} from '@fluxer/constants/src/PollConstants';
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
const PURGE_BACKSTOP_SECONDS = 86_400;

type VoteEventKind = 'public' | 'anonymous' | 'hidden';

function voteEventKind(poll: MessagePoll): VoteEventKind {
	if ((poll.results_visibility ?? PollResultsVisibility.ALWAYS) !== PollResultsVisibility.ALWAYS) return 'hidden';
	return poll.anonymous_voting ? 'anonymous' : 'public';
}

export function purgesVotesAtEnd(poll: MessagePoll): boolean {
	return poll.anonymous_voting === true && poll.moderators_see_votes !== true;
}

function secondsUntilPurgeBackstop(poll: MessagePoll): number {
	const expiry = poll.expiry?.getTime() ?? Date.now();
	return Math.max(0, Math.ceil((expiry - Date.now()) / 1000)) + PURGE_BACKSTOP_SECONDS;
}

function voteRowTtlSeconds(poll: MessagePoll): number | undefined {
	return purgesVotesAtEnd(poll) ? secondsUntilPurgeBackstop(poll) : undefined;
}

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
					...added.map((answerId) => polls.addVote(channel.id, messageId, user.id, answerId, voteRowTtlSeconds(fresh))),
				]);
				if (requested.size === 0) {
					await polls.unindexVoter(channel.id, messageId, user.id);
				} else if (added.length > 0) {
					await polls.indexVoter(channel.id, messageId, user.id, channel.guildId, secondsUntilPurgeBackstop(fresh));
				}
				return [
					...removed.map((vote): VoteChange => ({event: 'MESSAGE_POLL_VOTE_REMOVE', answerId: vote.answerId})),
					...added.map((answerId): VoteChange => ({event: 'MESSAGE_POLL_VOTE_ADD', answerId})),
				];
			},
		});
		await this.dispatchChanges({
			channel,
			messageId,
			userId: user.id,
			poll,
			changes,
			sessionId,
			answerIds: [...requested],
		});
	}

	async removeOpenVotes(userId: UserID, guildId: GuildID | null, castBefore: Date | null): Promise<number> {
		const indexed = await this.channelRepository.polls.listIndexedVotes(userId);
		let removed = 0;
		for (const entry of indexed) {
			if (guildId !== null && entry.guild_id !== guildId) continue;
			removed += await this.removeVotesOnPoll(entry.channel_id, entry.message_id, userId, castBefore);
		}
		return removed;
	}

	private async removeVotesOnPoll(
		channelId: ChannelID,
		messageId: MessageID,
		userId: UserID,
		castBefore: Date | null,
	): Promise<number> {
		const polls = this.channelRepository.polls;
		const channel = await this.channelRepository.channelData.findUnique(channelId);
		const poll = channel
			? ((await this.channelRepository.messages.getMessage(channelId, messageId))?.poll ?? null)
			: null;
		if (!channel || !poll || !(await this.isPollOpen(channel, messageId, poll))) {
			await polls.unindexVoter(channelId, messageId, userId);
			return 0;
		}
		const answerIds = (poll.answers ?? []).map((answer) => answer.answer_id);
		const changes = await withReactionWriteLock({
			cacheService: this.cacheService,
			lockKey: `poll-vote:${messageId}:${userId}`,
			recountKey: polls.recountKey(channelId, messageId),
			markForRecount: () => polls.markForRecount(channelId, messageId),
			run: async (): Promise<Array<VoteChange>> => {
				const current = await polls.getUserVotes(channelId, messageId, userId, answerIds);
				const stale = current.filter(
					(vote) => castBefore === null || vote.createdAt === null || vote.createdAt <= castBefore,
				);
				await Promise.all(stale.map((vote) => polls.removeVote(channelId, messageId, userId, vote)));
				if (stale.length === current.length) await polls.unindexVoter(channelId, messageId, userId);
				return stale.map((vote): VoteChange => ({event: 'MESSAGE_POLL_VOTE_REMOVE', answerId: vote.answerId}));
			},
		});
		await this.dispatchChanges({channel, messageId, userId, poll, changes, answerIds: []});
		return changes.length;
	}

	private async dispatchChanges({
		channel,
		messageId,
		userId,
		poll,
		changes,
		sessionId,
		answerIds,
	}: {
		channel: Channel;
		messageId: MessageID;
		userId: UserID;
		poll: MessagePoll;
		changes: ReadonlyArray<VoteChange>;
		sessionId?: string;
		answerIds: ReadonlyArray<number>;
	}): Promise<void> {
		const kind = voteEventKind(poll);
		if (kind === 'public') {
			await Promise.all(
				changes.map((change) => this.dispatchVoteChange({channel, messageId, userId, change, sessionId})),
			);
			return;
		}
		await Promise.all(
			changes.map((change) =>
				this.dispatchAnonymousVoteChange({
					channel,
					messageId,
					event: change.event,
					answerId: kind === 'anonymous' ? change.answerId : null,
				}),
			),
		);
		if (changes.length > 0) await this.dispatchOwnVotes({channel, messageId, userId, answerIds});
	}

	private async isPollOpen(channel: Channel, messageId: MessageID, poll: MessagePoll): Promise<boolean> {
		if (!poll.expiry || poll.expiry.getTime() <= Date.now()) return false;
		return !(await this.channelRepository.polls.getFinalState(channel.id, messageId)).finalized;
	}

	private async assertPollOpen(channel: Channel, messageId: MessageID, poll: MessagePoll): Promise<void> {
		if (!(await this.isPollOpen(channel, messageId, poll))) throw new PollExpiredError();
	}

	async getVoters({
		authChannel,
		userId,
		messageId,
		answerId,
		limit,
		after,
	}: {
		authChannel: AuthenticatedChannel;
		userId: UserID;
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
		if (poll.anonymous_voting && !(await this.canSeeAnonymousVotes(poll, guild, hasPermission))) {
			throw new MissingPermissionsError();
		}
		if (!(await this.resultsVisibleTo(channel, messageId, poll, userId))) throw new MissingPermissionsError();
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
		poll: MessagePoll,
		guild: AuthenticatedChannel['guild'],
		hasPermission: AuthenticatedChannel['hasPermission'],
	): Promise<boolean> {
		if (!guild || poll.moderators_see_votes !== true) return false;
		return hasPermission(Permissions.SEE_VOTES_ON_ANONYMOUS_POLLS);
	}

	private async resultsVisibleTo(
		channel: Channel,
		messageId: MessageID,
		poll: MessagePoll,
		userId: UserID,
	): Promise<boolean> {
		const visibility = poll.results_visibility ?? PollResultsVisibility.ALWAYS;
		if (visibility === PollResultsVisibility.ALWAYS) return true;
		const polls = this.channelRepository.polls;
		const ended =
			!poll.expiry ||
			poll.expiry.getTime() <= Date.now() ||
			(await polls.getFinalState(channel.id, messageId)).finalized;
		const answerIds = (poll.answers ?? []).map((answer) => answer.answer_id);
		const voted =
			!ended &&
			visibility === PollResultsVisibility.AFTER_VOTING &&
			(await polls.getUserVotes(channel.id, messageId, userId, answerIds)).length > 0;
		return pollResultsVisible(visibility, ended, voted);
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
		event,
		answerId,
	}: {
		channel: Channel;
		messageId: MessageID;
		event: VoteChange['event'];
		answerId: number | null;
	}): Promise<void> {
		await dispatchChannelEvent({
			gatewayService: this.gatewayService,
			channel,
			event,
			data: {
				channel_id: channel.id.toString(),
				message_id: messageId.toString(),
				...(channel.guildId ? {guild_id: channel.guildId.toString()} : {}),
				...(answerId !== null ? {answer_id: answerId} : {}),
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

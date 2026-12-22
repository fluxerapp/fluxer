// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ChannelID, createMessageID, type MessageID, type UserID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {AuthenticatedChannel} from '@app/api/channel/services/AuthenticatedChannel';
import {assertMessageHistoryAccess} from '@app/api/channel/services/interaction/MessageInteractionGuards';
import {purgesVotesAtEnd} from '@app/api/channel/services/interaction/PollVoteService';
import type {MessageChannelAuthService} from '@app/api/channel/services/message/MessageChannelAuthService';
import {dispatchMessageUpdateBroadcast} from '@app/api/channel/services/message/MessageGatewayDispatch';
import type {MessageSendService} from '@app/api/channel/services/message/MessageSendService';
import type {MessageWriteLock} from '@app/api/channel/services/message/MessageWriteLock';
import type {MessageEmbed, MessagePoll} from '@app/api/database/types/MessageTypes';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import {Logger} from '@app/api/Logger';
import type {Message} from '@app/api/models/Message';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {MessageReferenceTypes, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import {POLL_FINALIZE_GRACE_MS, POLL_RESULT_EMBED_TYPE} from '@fluxer/constants/src/PollConstants';
import {CannotEndOtherUsersPollError} from '@fluxer/errors/src/domains/channel/CannotEndOtherUsersPollError';
import {NotAPollMessageError} from '@fluxer/errors/src/domains/channel/NotAPollMessageError';
import {PollExpiredError} from '@fluxer/errors/src/domains/channel/PollExpiredError';
import {UnknownMessageError} from '@fluxer/errors/src/domains/channel/UnknownMessageError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';

const FINALIZE_LOCK_SECONDS = 30;

export type PollFinalizeOutcome = 'finalized' | 'already_final' | 'gone' | 'not_due' | 'busy' | 'counts_pending';

interface MessagePollServiceDeps {
	channelRepository: ChannelRepository;
	channelAuthService: MessageChannelAuthService;
	gatewayService: IGatewayService;
	snowflakeService: ISnowflakeService;
	workerService: IWorkerService<WorkerTaskName>;
	cacheService: ICacheService;
	messageWriteLock: MessageWriteLock;
	sendService: MessageSendService;
}

export function finalizePollJobKey(messageId: MessageID | string): string {
	return `poll-finalize:${messageId}`;
}

function answerIds(poll: MessagePoll): Array<number> {
	return (poll.answers ?? []).map((answer) => answer.answer_id);
}

function pollResultEmbed(poll: MessagePoll, counts: Map<number, number>): MessageEmbed {
	let totalVotes = 0;
	let topVotes = 0;
	let winners: Array<number> = [];
	for (const answerId of answerIds(poll)) {
		const count = counts.get(answerId) ?? 0;
		totalVotes += count;
		if (count > topVotes) {
			topVotes = count;
			winners = [answerId];
		} else if (count === topVotes && count > 0) {
			winners.push(answerId);
		}
	}
	const fields: Array<{name: string; value: string}> = [
		{name: 'poll_question_text', value: poll.question?.text ?? ''},
		{name: 'victor_answer_votes', value: String(topVotes)},
		{name: 'total_votes', value: String(totalVotes)},
	];
	const victor = winners.length === 1 ? poll.answers?.find((answer) => answer.answer_id === winners[0]) : undefined;
	if (victor) {
		const emoji = victor.poll_media?.emoji ?? null;
		fields.push(
			{name: 'victor_answer_id', value: String(victor.answer_id)},
			{name: 'victor_answer_text', value: victor.poll_media?.text ?? ''},
		);
		if (emoji?.id != null) fields.push({name: 'victor_answer_emoji_id', value: emoji.id.toString()});
		if (emoji?.name) fields.push({name: 'victor_answer_emoji_name', value: emoji.name});
		if (emoji?.id != null) fields.push({name: 'victor_answer_emoji_animated', value: String(emoji.animated ?? false)});
	}
	return {
		type: POLL_RESULT_EMBED_TYPE,
		title: null,
		description: null,
		url: null,
		timestamp: null,
		color: null,
		author: null,
		provider: null,
		thumbnail: null,
		image: null,
		video: null,
		footer: null,
		fields: fields.map((field) => ({...field, inline: false})),
		nsfw: null,
	};
}

export class MessagePollService {
	constructor(private readonly deps: MessagePollServiceDeps) {}

	async endPoll({
		userId,
		viewer,
		channelId,
		messageId,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		messageId: MessageID;
	}): Promise<{message: Message; authChannel: AuthenticatedChannel}> {
		const authChannel = await this.deps.channelAuthService.getChannelAuthenticated({userId, channelId, viewer});
		await assertMessageHistoryAccess(authChannel, messageId);
		const {channel} = authChannel;
		const message = await this.deps.channelRepository.messages.getMessage(channel.id, messageId);
		if (!message) throw new UnknownMessageError();
		if (!message.poll) throw new NotAPollMessageError();
		if (message.authorId !== userId) throw new CannotEndOtherUsersPollError();
		const now = new Date();
		const previousExpiry = message.poll.expiry;
		if (previousExpiry && previousExpiry.getTime() <= now.getTime()) throw new PollExpiredError();
		const state = await this.deps.channelRepository.polls.getFinalState(channel.id, messageId);
		if (state.finalized) throw new PollExpiredError();
		const updated = await this.deps.messageWriteLock.withFreshMessage(channel.id, messageId, async (fresh) => {
			if (!fresh?.poll) throw new UnknownMessageError();
			if (fresh.poll.expiry && fresh.poll.expiry.getTime() <= now.getTime()) throw new PollExpiredError();
			const previous = fresh.toRow();
			return this.deps.channelRepository.messages.upsertMessage(
				{...previous, poll: {...fresh.poll, expiry: now}},
				previous,
			);
		});
		const expiry = updated.poll?.expiry ?? now;
		if (previousExpiry && previousExpiry.getTime() !== expiry.getTime()) {
			await this.deps.channelRepository.polls.addExpiry(channel.id, messageId, expiry);
			await this.deps.channelRepository.polls.deleteExpiry(channel.id, messageId, previousExpiry);
		}
		await this.enqueueFinalize(channel.id, messageId, expiry, new Date(now.getTime() + POLL_FINALIZE_GRACE_MS));
		await dispatchMessageUpdateBroadcast({gatewayService: this.deps.gatewayService, channel, message: updated});
		return {message: updated, authChannel};
	}

	async enqueueFinalize(channelId: ChannelID, messageId: MessageID, expiresAt: Date, runAt?: Date): Promise<void> {
		await this.deps.workerService.addJob(
			'finalizePoll',
			{channelId: channelId.toString(), messageId: messageId.toString(), expiresAt: expiresAt.toISOString()},
			{jobKey: finalizePollJobKey(messageId), runAt, skipLedger: true},
		);
	}

	async finalize(channelId: ChannelID, messageId: MessageID, expiresAt: Date): Promise<PollFinalizeOutcome> {
		const lockKey = `poll-finalize:${messageId}`;
		const token = await this.deps.cacheService.acquireLock(lockKey, FINALIZE_LOCK_SECONDS);
		if (token === null) return 'busy';
		try {
			return await this.finalizeLocked(channelId, messageId, expiresAt);
		} finally {
			await this.deps.cacheService.releaseLock(lockKey, token).catch(() => false);
		}
	}

	private async finalizeLocked(
		channelId: ChannelID,
		messageId: MessageID,
		expiresAt: Date,
	): Promise<PollFinalizeOutcome> {
		const polls = this.deps.channelRepository.polls;
		const message = await this.deps.channelRepository.messages.getMessage(channelId, messageId);
		const poll = message?.poll ?? null;
		if (!message || !poll?.expiry) {
			await polls.deleteExpiry(channelId, messageId, expiresAt);
			return 'gone';
		}
		if (poll.expiry.getTime() !== expiresAt.getTime()) {
			await polls.deleteExpiry(channelId, messageId, expiresAt);
			return 'not_due';
		}
		if (poll.expiry.getTime() > Date.now()) return 'not_due';
		const channel = await this.deps.channelRepository.channelData.findUnique(channelId);
		if (!channel) {
			await polls.deleteExpiry(channelId, messageId, expiresAt);
			return 'gone';
		}
		let state = await polls.getFinalState(channelId, messageId);
		if (state.finalized && !(await polls.hasExpiry(channelId, messageId, expiresAt))) return 'already_final';
		let outcome: PollFinalizeOutcome = 'already_final';
		if (!state.finalized) {
			const counts = await polls.countAnswers(channelId, messageId, answerIds(poll));
			if (!counts) return 'counts_pending';
			const resultMessageId = createMessageID(await this.deps.snowflakeService.generateForChannel(channelId));
			await polls.finalize(channelId, messageId, counts, resultMessageId);
			state = await polls.getFinalState(channelId, messageId);
			outcome = 'finalized';
			await dispatchMessageUpdateBroadcast({gatewayService: this.deps.gatewayService, channel, message});
		}
		if (state.resultMessageId) {
			const existing = await this.deps.channelRepository.messages.getMessage(channelId, state.resultMessageId);
			if (!existing) {
				await this.deps.sendService.sendSystemMessage({
					channel,
					messageId: state.resultMessageId,
					authorId: message.authorId,
					webhook: message.webhookId
						? {id: message.webhookId, name: message.webhookName, avatarHash: message.webhookAvatarHash}
						: undefined,
					type: MessageTypes.POLL_RESULT,
					content: null,
					embeds: [pollResultEmbed(poll, state.finalCounts)],
					messageReference: {
						channel_id: channelId,
						message_id: messageId,
						guild_id: channel.guildId,
						type: MessageReferenceTypes.DEFAULT,
					},
					mentionUserIds: message.authorId ? [message.authorId] : [],
				});
			}
		}
		if (purgesVotesAtEnd(poll)) await polls.deleteVoterRecords(channelId, messageId);
		await polls.deleteExpiry(channelId, messageId, expiresAt);
		if (outcome === 'finalized') {
			Logger.debug({channelId: channelId.toString(), messageId: messageId.toString()}, 'Poll finalized');
		}
		return outcome;
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {CountedSetManager} from '@app/features/messaging/state/CountedSetManager';
import type {MessagePollResponse} from '@fluxer/schema/src/domains/message/PollSchemas';

type PollResults = NonNullable<MessagePollResponse['results']>;
export type PollAnswerCount = NonNullable<PollResults['answer_counts']>[number];

const UNKNOWN_ANSWER_ID = 0;

export type PollVoteChange = 'add' | 'remove';

export interface PollStatus {
	expiresAt: number;
	finalized: boolean;
}

interface PollMessage {
	id: string;
	poll?: MessagePollResponse | null;
}

interface ExpectedOwnVotes {
	add: number;
	remove: number;
}

class MessagePollVotesManager extends CountedSetManager<number, PollAnswerCount> {
	private readonly pendingOwnVotes = new Map<string, number>();
	private readonly deferredOwnVotes = new Map<string, ReadonlyArray<number>>();
	private readonly countsHidden = new Set<string>();
	private readonly expectedOwnVotes = new Map<string, ExpectedOwnVotes>();
	private readonly statuses = new Map<string, PollStatus>();
	private readonly hydrated = new Set<string>();

	constructor() {
		super({
			keyOf: (answerId) => String(answerId),
			same: (left, right) => left === right,
			entryKey: (messageId, answerId) => `poll:${messageId}:${answerId}`,
			toWire: (record) => ({id: record.item, count: record.count, me_voted: record.me}),
		});
	}

	handlePollMessage(message: PollMessage): void {
		if (!message.poll) return;
		this.notePoll(message.id, message.poll);
		this.hydrateResults(message.id, message.poll.results);
	}

	seedResults(messageId: string, results: MessagePollResponse['results'] | null | undefined): void {
		if (this.hydrated.has(messageId)) return;
		this.hydrateResults(messageId, results);
	}

	notePoll(messageId: string, poll: MessagePollResponse): void {
		const current = this.statuses.get(messageId);
		const expiresAt = Date.parse(poll.expiry);
		const finalized = poll.results?.is_finalized === true;
		this.writeStatus(messageId, {
			expiresAt: current ? Math.min(current.expiresAt, expiresAt) : expiresAt,
			finalized: current?.finalized === true || finalized,
		});
	}

	expire(messageId: string, now: number): void {
		const current = this.statuses.get(messageId);
		if (!current) return;
		this.writeStatus(messageId, {expiresAt: Math.min(current.expiresAt, now), finalized: current.finalized});
	}

	getStatus(messageId: string): PollStatus | undefined {
		return this.statuses.get(messageId);
	}

	isOpen(messageId: string, now: number): boolean {
		const status = this.statuses.get(messageId);
		return status !== undefined && !status.finalized && status.expiresAt > now;
	}

	private writeStatus(messageId: string, next: PollStatus): void {
		const current = this.statuses.get(messageId);
		if (current && current.expiresAt === next.expiresAt && current.finalized === next.finalized) return;
		this.statuses.set(messageId, Object.freeze(next));
		this.queueMessageNotify(messageId);
	}

	private hydrateResults(messageId: string, results: MessagePollResponse['results'] | null | undefined): void {
		if (!results) return;
		this.hydrated.add(messageId);
		if (results.answer_counts) {
			this.countsHidden.delete(messageId);
			this.hydrate(
				messageId,
				results.answer_counts.map((answer) => ({item: answer.id, count: answer.count, me: answer.me_voted})),
			);
			return;
		}
		const viewerResponse = results.me_answer_ids !== undefined;
		if (!viewerResponse && this.hasVisibleCounts(messageId)) return;
		const mine = results.me_answer_ids ?? this.getVotedAnswerIds(messageId);
		this.countsHidden.add(messageId);
		this.batch(() => {
			this.hydrate(messageId, [{item: UNKNOWN_ANSWER_ID, count: results.total_votes}]);
			this.setMine(messageId, mine);
		});
	}

	areCountsHidden(messageId: string): boolean {
		return this.countsHidden.has(messageId);
	}

	toResults(messageId: string): PollResults {
		const isFinalized = this.statuses.get(messageId)?.finalized === true;
		const items = this.getItems(messageId);
		const totalVotes = items.reduce((sum, answer) => sum + answer.count, 0);
		if (this.countsHidden.has(messageId)) {
			return {
				is_finalized: isFinalized,
				total_votes: totalVotes,
				me_answer_ids: [...this.getVotedAnswerIds(messageId)],
			};
		}
		return {is_finalized: isFinalized, total_votes: totalVotes, answer_counts: [...items]};
	}

	private hasVisibleCounts(messageId: string): boolean {
		return !this.countsHidden.has(messageId) && this.getItems(messageId).some((answer) => answer.count > 0);
	}

	beginOwnVote(messageId: string): void {
		this.pendingOwnVotes.set(messageId, (this.pendingOwnVotes.get(messageId) ?? 0) + 1);
	}

	endOwnVote(messageId: string): void {
		const pending = (this.pendingOwnVotes.get(messageId) ?? 0) - 1;
		if (pending > 0) {
			this.pendingOwnVotes.set(messageId, pending);
			return;
		}
		this.pendingOwnVotes.delete(messageId);
		const deferred = this.deferredOwnVotes.get(messageId);
		if (deferred === undefined) return;
		this.deferredOwnVotes.delete(messageId);
		this.setMine(messageId, deferred);
	}

	handleOwnVotesUpdate(messageId: string, answerIds: ReadonlyArray<number>): void {
		if (this.pendingOwnVotes.has(messageId)) {
			this.deferredOwnVotes.set(messageId, answerIds);
			return;
		}
		this.setMine(messageId, answerIds);
	}

	expectOwnAnswerlessVotes(messageId: string, add: number, remove: number): void {
		const current = this.expectedOwnVotes.get(messageId) ?? {add: 0, remove: 0};
		const next = {add: Math.max(0, current.add + add), remove: Math.max(0, current.remove + remove)};
		if (next.add === 0 && next.remove === 0) this.expectedOwnVotes.delete(messageId);
		else this.expectedOwnVotes.set(messageId, next);
	}

	handleAnswerlessVote(messageId: string, change: PollVoteChange): void {
		const expected = this.expectedOwnVotes.get(messageId);
		if (expected && expected[change] > 0) {
			this.expectOwnAnswerlessVotes(messageId, change === 'add' ? -1 : 0, change === 'remove' ? -1 : 0);
			return;
		}
		if (change === 'add') this.handleAdd(messageId, null, UNKNOWN_ANSWER_ID);
		else this.handleRemove(messageId, null, UNKNOWN_ANSWER_ID);
	}

	override handleGatewayReady(): void {
		this.deferredOwnVotes.clear();
		this.countsHidden.clear();
		this.expectedOwnVotes.clear();
		this.hydrated.clear();
		super.handleGatewayReady();
	}

	reset(): void {
		this.statuses.clear();
		this.handleGatewayReady();
	}

	override handleMessageDelete(messageId: string): void {
		this.countsHidden.delete(messageId);
		this.expectedOwnVotes.delete(messageId);
		this.hydrated.delete(messageId);
		if (this.statuses.delete(messageId)) this.queueMessageNotify(messageId);
		super.handleMessageDelete(messageId);
	}

	getVotedAnswerIds(messageId: string): ReadonlyArray<number> {
		return this.getItems(messageId)
			.filter((answer) => answer.me_voted)
			.map((answer) => answer.id);
	}
}

const messagePollVotes = new MessagePollVotesManager();
ResettableStates.register(messagePollVotes, () => messagePollVotes.reset());
export default messagePollVotes;

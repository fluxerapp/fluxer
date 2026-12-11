// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {CountedSetManager} from '@app/features/messaging/state/CountedSetManager';
import type {MessagePollResponse} from '@fluxer/schema/src/domains/message/PollSchemas';

export type PollAnswerCount = NonNullable<MessagePollResponse['results']>['answer_counts'][number];

class MessagePollVotesManager extends CountedSetManager<number, PollAnswerCount> {
	private readonly pendingOwnVotes = new Map<string, number>();
	private readonly deferredOwnVotes = new Map<string, ReadonlyArray<number>>();

	constructor() {
		super({
			keyOf: (answerId) => String(answerId),
			same: (left, right) => left === right,
			entryKey: (messageId, answerId) => `poll:${messageId}:${answerId}`,
			toWire: (record) => ({id: record.item, count: record.count, me_voted: record.me}),
		});
	}

	hydrateResults(messageId: string, results: MessagePollResponse['results'] | null | undefined): void {
		if (!results) return;
		this.hydrate(
			messageId,
			results.answer_counts.map((answer) => ({item: answer.id, count: answer.count, me: answer.me_voted})),
		);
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

	override handleGatewayReady(): void {
		this.deferredOwnVotes.clear();
		super.handleGatewayReady();
	}

	getVotedAnswerIds(messageId: string): ReadonlyArray<number> {
		return this.getItems(messageId)
			.filter((answer) => answer.me_voted)
			.map((answer) => answer.id);
	}
}

const messagePollVotes = new MessagePollVotesManager();
ResettableStates.register(messagePollVotes, () => messagePollVotes.handleGatewayReady());
export default messagePollVotes;

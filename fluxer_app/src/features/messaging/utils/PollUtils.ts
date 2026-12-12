// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import Guilds from '@app/features/guild/state/Guilds';
import {HIDDEN_SPOILER_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import type {MessagePoll} from '@app/features/messaging/models/MessagingMessage';
import type {PollAnswerCount} from '@app/features/messaging/state/MessagePollVotes';
import {parseMarkdownContent} from '@app/features/messaging/utils/markdown/MarkdownParseCache';
import {renderAstToPlaintext} from '@app/features/messaging/utils/markdown/Plaintext';
import type {ReactionEmoji} from '@app/features/messaging/utils/ReactionUtils';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {POLL_RESULT_EMBED_TYPE} from '@fluxer/constants/src/PollConstants';
import {THREAD_CHANNEL_TYPES} from '@fluxer/constants/src/ThreadConstants';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const MINUTE_MS = 60_000;
const HOUR_MS = 60 * MINUTE_MS;
const DAY_MS = 24 * HOUR_MS;
const MAX_TIMER_MS = 2_147_483_647;

export const POLL_VOTE_COUNT_DESCRIPTOR = msg({
	message: '{count, plural, one {# vote} other {# votes}}',
	comment: 'Number of votes on a poll or on one answer of a poll.',
});
export const POLL_NO_VOTES_YET_DESCRIPTOR = msg({
	message: 'No votes yet',
	comment: 'Empty state in the list of people who voted for a poll answer.',
});
export const POLL_ANSWER_FILTER_DESCRIPTOR = msg({
	message: '{answer}, {votes}',
	comment:
		'Accessible label of a poll answer in the votes list. {answer} is the answer text, {votes} is how many votes it has.',
});
const POLL_SUMMARY_DESCRIPTOR = msg({
	message: 'Poll: {question}',
	comment:
		'One-line summary of a message that is a poll, in notifications, reply previews and the direct message list. {question} is the poll question.',
});
const LESS_THAN_A_MINUTE_LEFT_DESCRIPTOR = msg({
	message: 'Less than a minute left',
	comment: 'Time left before a poll closes, when it closes within a minute.',
});
const MINUTES_LEFT_DESCRIPTOR = msg({
	message: '{count, plural, one {# minute left} other {# minutes left}}',
	comment: 'Time left before a poll closes.',
});
const HOURS_LEFT_DESCRIPTOR = msg({
	message: '{count, plural, one {# hour left} other {# hours left}}',
	comment: 'Time left before a poll closes.',
});
const DAYS_LEFT_DESCRIPTOR = msg({
	message: '{count, plural, one {# day left} other {# days left}}',
	comment: 'Time left before a poll closes.',
});

export const POLL_TEXT_MARKDOWN_CONTEXT = MarkdownContext.RESTRICTED_INLINE_REPLY;

const SUBTEXT_MARKER = /^-#\s+/;

export function splitPollSubtext(text: string): {text: string; subtext: boolean} {
	const marker = SUBTEXT_MARKER.exec(text);
	return marker ? {text: text.slice(marker[0].length), subtext: true} : {text, subtext: false};
}

export function pollTextToPlaintext(i18n: I18n, text: string, channelId?: string): string {
	try {
		const {nodes} = parseMarkdownContent({content: splitPollSubtext(text).text, context: POLL_TEXT_MARKDOWN_CONTEXT});
		return renderAstToPlaintext(nodes, {
			channelId,
			preserveMarkdown: false,
			hideSpoilers: true,
			hiddenSpoilerText: i18n._(HIDDEN_SPOILER_DESCRIPTOR),
			includeEmojiNames: true,
			i18n,
		})
			.replace(/\s+/g, ' ')
			.trim();
	} catch {
		return text;
	}
}

export function getPollSummary(i18n: I18n, poll: {question: {text: string}}, channelId?: string): string {
	return i18n._(POLL_SUMMARY_DESCRIPTOR, {question: pollTextToPlaintext(i18n, poll.question.text, channelId)});
}

const SMALL_GROUP_MAX_MEMBERS = 25;

export function channelLetsModeratorsSeeVotes(channelId: string): boolean {
	const channel = Channels.getChannel(channelId);
	if (!channel) return false;
	if (THREAD_CHANNEL_TYPES.has(channel.type)) {
		return channel.parentId ? Channels.getChannel(channel.parentId)?.moderatorsSeeAnonymousVotes === true : false;
	}
	return channel.moderatorsSeeAnonymousVotes;
}

export function isGroupDmChannel(channelId: string): boolean {
	return Channels.getChannel(channelId)?.type === ChannelTypes.GROUP_DM;
}

export function isSmallGroupChannel(channelId: string): boolean {
	const channel = Channels.getChannel(channelId);
	if (!channel) return false;
	if (channel.type === ChannelTypes.GROUP_DM) return true;
	const guild = channel.guildId ? Guilds.getGuild(channel.guildId) : undefined;
	return guild !== undefined && guild.memberCount <= SMALL_GROUP_MAX_MEMBERS;
}

export interface PollAnswerState {
	answerId: number;
	text: string;
	emoji: ReactionEmoji | null;
	count: number;
	me: boolean;
	percent: number;
	winner: boolean;
}

export interface PollState {
	answers: ReadonlyArray<PollAnswerState>;
	total: number;
	hasVoted: boolean;
}

export function getPollState(poll: MessagePoll, counts: ReadonlyArray<PollAnswerCount>, closed: boolean): PollState {
	const byId = new Map(counts.map((entry) => [entry.id, entry]));
	const total = counts.reduce((sum, entry) => sum + entry.count, 0);
	let answered = 0;
	let top = 0;
	for (const answer of poll.answers) {
		const count = byId.get(answer.answer_id)?.count ?? 0;
		answered += count;
		top = Math.max(top, count);
	}
	const answers = poll.answers.map((answer): PollAnswerState => {
		const entry = byId.get(answer.answer_id);
		const count = entry?.count ?? 0;
		return {
			answerId: answer.answer_id,
			text: answer.poll_media.text,
			emoji: answer.poll_media.emoji ?? null,
			count,
			me: entry?.me_voted === true,
			percent: answered > 0 ? (count / answered) * 100 : 0,
			winner: closed && top > 0 && count === top,
		};
	});
	return {answers, total, hasVoted: answers.some((answer) => answer.me)};
}

export function getPollRemainingMs(poll: MessagePoll, now: number): number {
	return Date.parse(poll.expiry) - now;
}

export function formatPollTimeLeft(i18n: I18n, remainingMs: number): string {
	if (remainingMs < MINUTE_MS) return i18n._(LESS_THAN_A_MINUTE_LEFT_DESCRIPTOR);
	if (remainingMs < HOUR_MS) return i18n._(MINUTES_LEFT_DESCRIPTOR, {count: Math.floor(remainingMs / MINUTE_MS)});
	if (remainingMs < DAY_MS) return i18n._(HOURS_LEFT_DESCRIPTOR, {count: Math.floor(remainingMs / HOUR_MS)});
	return i18n._(DAYS_LEFT_DESCRIPTOR, {count: Math.floor(remainingMs / DAY_MS)});
}

export function getPollTimerDelay(remainingMs: number): number {
	if (remainingMs <= MINUTE_MS) return Math.max(remainingMs, 0) + 1;
	let unit = DAY_MS;
	if (remainingMs < HOUR_MS) unit = MINUTE_MS;
	else if (remainingMs < DAY_MS) unit = HOUR_MS;
	return Math.min((remainingMs % unit) + 1, MAX_TIMER_MS);
}

interface EmbedWithFields {
	type?: string | null;
	fields?: ReadonlyArray<{name: string; value: string}> | null;
}

export interface PollResultSummary {
	question: string;
	total: number;
	victorVotes: number;
	victor: {answerId: number; text: string; emoji: ReactionEmoji | null} | null;
}

export function readPollResult(embeds: ReadonlyArray<EmbedWithFields> | null | undefined): PollResultSummary | null {
	const embed = embeds?.find((candidate) => candidate.type === POLL_RESULT_EMBED_TYPE);
	if (!embed?.fields) return null;
	const fields = new Map(embed.fields.map((field) => [field.name, field.value]));
	const victorId = fields.get('victor_answer_id');
	const emojiId = fields.get('victor_answer_emoji_id') ?? null;
	const emojiName = fields.get('victor_answer_emoji_name');
	return {
		question: fields.get('poll_question_text') ?? '',
		total: Number(fields.get('total_votes') ?? 0) || 0,
		victorVotes: Number(fields.get('victor_answer_votes') ?? 0) || 0,
		victor:
			victorId === undefined
				? null
				: {
						answerId: Number(victorId),
						text: fields.get('victor_answer_text') ?? '',
						emoji: emojiName
							? {id: emojiId, name: emojiName, animated: fields.get('victor_answer_emoji_animated') === 'true'}
							: null,
					},
	};
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {createEmojiID, type UserID, type WebhookID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {resolveExpressionEmoji} from '@app/api/channel/services/interaction/ExpressionEmojiValidation';
import type {MessagePoll, MessagePollEmoji} from '@app/api/database/types/MessageTypes';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {resolveLimitSafe} from '@app/api/limits/LimitConfigUtils';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import type {Channel} from '@app/api/models/Channel';
import type {User} from '@app/api/models/User';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {sanitizeCustomEmojis} from '@app/api/utils/EmojiUtils';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import type {LimitKey} from '@fluxer/constants/src/LimitConfigMetadata';
import {
	MAX_POLL_ANSWER_LENGTH,
	MAX_POLL_ANSWERS,
	MAX_POLL_DURATION_HOURS,
	MAX_POLL_QUESTION_LENGTH,
} from '@fluxer/constants/src/LimitConstants';
import {POLL_CHANNEL_TYPES, PollResultsVisibility} from '@fluxer/constants/src/PollConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {CannotSendPollInChannelError} from '@fluxer/errors/src/domains/channel/CannotSendPollInChannelError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import type {PollCreateRequest, PollEmojiRequest} from '@fluxer/schema/src/domains/message/PollSchemas';

const HOUR_MS = 3_600_000;

export class MessagePollBuilder {
	constructor(
		private readonly channelRepository: ChannelRepository,
		private readonly userRepository: UserRepository,
		private readonly guildRepository: GuildRepository,
		private readonly limitConfigService: LimitConfigService,
	) {}

	async build({
		poll,
		channel,
		guildFeatures,
		author,
		webhookId = null,
		hasPermission,
		createdAt,
	}: {
		poll: PollCreateRequest;
		channel: Channel;
		guildFeatures: Iterable<string> | null;
		author: User | null;
		webhookId?: WebhookID | null;
		hasPermission?: (permission: bigint) => Promise<boolean>;
		createdAt: Date;
	}): Promise<MessagePoll> {
		if (!POLL_CHANNEL_TYPES.has(channel.type)) {
			throw new CannotSendPollInChannelError();
		}
		const context = createLimitMatchContext({user: author, guildFeatures});
		const snapshot = this.limitConfigService.getConfigSnapshot();
		const limit = (key: LimitKey, fallback: number) =>
			Math.floor(resolveLimitSafe(snapshot, context, key, fallback, guildFeatures ? 'guild' : 'user'));
		const maxQuestionLength = limit('max_poll_question_length', MAX_POLL_QUESTION_LENGTH);
		const maxAnswers = limit('max_poll_answers', MAX_POLL_ANSWERS);
		const maxAnswerLength = limit('max_poll_answer_length', MAX_POLL_ANSWER_LENGTH);
		const maxDurationHours = limit('max_poll_duration_hours', MAX_POLL_DURATION_HOURS);
		if (poll.question.text.length > maxQuestionLength) {
			throw InputValidationError.fromCode('poll.question.text', ValidationErrorCodes.POLL_QUESTION_TOO_LONG, {
				maxLength: maxQuestionLength,
			});
		}
		if (poll.answers.length > maxAnswers) {
			throw InputValidationError.fromCode('poll.answers', ValidationErrorCodes.TOO_MANY_POLL_ANSWERS, {
				max: maxAnswers,
			});
		}
		if (poll.duration < 1 || poll.duration > maxDurationHours) {
			throw InputValidationError.fromCode('poll.duration', ValidationErrorCodes.POLL_DURATION_OUT_OF_RANGE, {
				maxHours: maxDurationHours,
			});
		}
		if (poll.anonymous_voting && channel.type === ChannelTypes.DM) {
			throw InputValidationError.fromCode(
				'poll.anonymous_voting',
				ValidationErrorCodes.ANONYMOUS_POLL_IN_DM_NOT_ALLOWED,
			);
		}
		const sanitize = (content: string) =>
			sanitizeCustomEmojis({
				content,
				userId: author?.id ?? null,
				webhookId,
				guildId: channel.guildId,
				userRepository: this.userRepository,
				guildRepository: this.guildRepository,
				limitConfigService: this.limitConfigService,
				hasPermission: channel.guildId ? hasPermission : undefined,
			});
		const answers = await Promise.all(
			poll.answers.map(async (answer, index) => {
				if (answer.poll_media.text.length > maxAnswerLength) {
					throw InputValidationError.fromCode(
						`poll.answers.${index}.poll_media.text`,
						ValidationErrorCodes.POLL_ANSWER_TOO_LONG,
						{maxLength: maxAnswerLength},
					);
				}
				return {
					answer_id: index + 1,
					poll_media: {
						text: await sanitize(answer.poll_media.text),
						emoji: await this.resolveEmoji({
							emoji: answer.poll_media.emoji ?? null,
							field: `poll.answers.${index}.poll_media.emoji`,
							channel,
							authorId: author?.id,
							hasPermission,
						}),
					},
				};
			}),
		);
		return {
			question: {text: await sanitize(poll.question.text), emoji: null},
			answers,
			expiry: new Date(createdAt.getTime() + poll.duration * HOUR_MS),
			allow_multiselect: poll.allow_multiselect,
			anonymous_voting: poll.anonymous_voting,
			moderators_see_votes: await this.moderatorsSeeVotes(channel, poll.anonymous_voting),
			results_visibility:
				poll.results_visibility ??
				(poll.anonymous_voting ? PollResultsVisibility.AFTER_END : PollResultsVisibility.ALWAYS),
			layout_type: poll.layout_type,
		};
	}

	private async moderatorsSeeVotes(channel: Channel, anonymous: boolean): Promise<boolean> {
		if (!anonymous || channel.guildId === null) return false;
		if (!channel.isThread() || channel.parentId === null) return channel.moderatorsSeeAnonymousVotes;
		const parent = await this.channelRepository.channelData.findUnique(channel.parentId);
		return parent?.moderatorsSeeAnonymousVotes ?? false;
	}

	private async resolveEmoji({
		emoji,
		field,
		channel,
		authorId,
		hasPermission,
	}: {
		emoji: PollEmojiRequest | null;
		field: string;
		channel: Channel;
		authorId?: UserID;
		hasPermission?: (permission: bigint) => Promise<boolean>;
	}): Promise<MessagePollEmoji | null> {
		if (!emoji || (emoji.id == null && !emoji.name)) return null;
		const resolved = await resolveExpressionEmoji({
			emojiKey: emoji.id != null ? {id: createEmojiID(emoji.id)} : {name: emoji.name!},
			guildId: channel.guildId?.toString(),
			userId: authorId,
			hasPermission: channel.guildId ? hasPermission : undefined,
			field,
			userRepository: this.userRepository,
			guildRepository: this.guildRepository,
			limitConfigService: this.limitConfigService,
		});
		return {
			id: resolved.id ? createEmojiID(BigInt(resolved.id)) : null,
			name: resolved.name,
			animated: resolved.id ? (resolved.animated ?? false) : null,
		};
	}
}

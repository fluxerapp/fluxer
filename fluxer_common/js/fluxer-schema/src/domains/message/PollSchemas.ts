// SPDX-License-Identifier: AGPL-3.0-or-later

import {MAX_POLL_DURATION_HOURS} from '@fluxer/constants/src/LimitConstants';
import {POLL_DEFAULT_DURATION_HOURS, PollLayoutTypes, PollResultsVisibility} from '@fluxer/constants/src/PollConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {
	coerceNumberFromString,
	createInt32EnumType,
	createStringType,
	Int32Type,
	SnowflakeStringType,
	SnowflakeType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {withSchemaMetadata} from '@fluxer/schema/src/SchemaMetadata';
import {z} from 'zod';

const POLL_TEXT_HARD_MAX_LENGTH = 1024;
const POLL_ANSWERS_HARD_MAX = 100;

const PollLayoutType = withSchemaMetadata(
	z.literal(PollLayoutTypes.DEFAULT, ValidationErrorCodes.POLL_LAYOUT_TYPE_INVALID),
	{enumEntries: [{name: 'DEFAULT', value: PollLayoutTypes.DEFAULT, description: 'The default poll layout'}]},
);

const PollResultsVisibilityType = createInt32EnumType(
	[
		[PollResultsVisibility.ALWAYS, 'ALWAYS', 'Everyone sees the vote counts at any time'],
		[
			PollResultsVisibility.AFTER_VOTING,
			'AFTER_VOTING',
			'A user sees the vote counts once they have voted or the poll has ended',
		],
		[PollResultsVisibility.AFTER_END, 'AFTER_END', 'Everyone sees the vote counts once the poll has ended'],
	],
	'When the vote counts of a poll are shown',
	'PollResultsVisibility',
);

const PollEmojiRequest = z.object({
	id: SnowflakeType.nullish().describe('The ID of a custom emoji'),
	name: z.string().max(64).nullish().describe('The Unicode emoji, or the name of the custom emoji'),
	animated: z.boolean().nullish().describe('Ignored. The server reads this from the custom emoji'),
});

export type PollEmojiRequest = z.infer<typeof PollEmojiRequest>;

const PollQuestionRequest = z.object({
	text: createStringType(1, POLL_TEXT_HARD_MAX_LENGTH).describe('The question'),
	emoji: z.null().optional().describe('Not supported. A question takes text only'),
});

const PollAnswerRequest = z.object({
	answer_id: z.unknown().optional().describe('Ignored. The server assigns answer IDs from 1 in order'),
	poll_media: z.object({
		text: createStringType(1, POLL_TEXT_HARD_MAX_LENGTH).describe('The answer text'),
		emoji: PollEmojiRequest.nullish().describe('An emoji shown next to the answer'),
	}),
});

export const PollCreateRequest = z.object({
	question: PollQuestionRequest.describe('The question of the poll'),
	answers: z
		.array(PollAnswerRequest)
		.min(1, ValidationErrorCodes.POLL_ANSWERS_REQUIRED)
		.max(POLL_ANSWERS_HARD_MAX, ValidationErrorCodes.TOO_MANY_POLL_ANSWERS)
		.describe('The answers to choose from'),
	duration: Int32Type.default(POLL_DEFAULT_DURATION_HOURS).describe(
		`How many hours the poll stays open, from 1 to ${MAX_POLL_DURATION_HOURS} with ${POLL_DEFAULT_DURATION_HOURS} by default`,
	),
	allow_multiselect: z.boolean().default(false).describe('Whether a voter can pick more than one answer'),
	anonymous_voting: z
		.boolean()
		.default(false)
		.describe(
			'Whether the votes are anonymous on this poll. Members never see who voted, the author of the poll included. If the channel has moderators_see_anonymous_votes on when the poll is posted, members with SEE_VOTES_ON_ANONYMOUS_POLLS can see who voted. Otherwise members and moderators cannot see who voted, and when the poll ends the records of who voted for what are deleted and only the counts stay',
		),
	results_visibility: PollResultsVisibilityType.optional().describe(
		'When the vote counts are shown. Defaults to AFTER_END on an anonymous poll and ALWAYS otherwise',
	),
	layout_type: PollLayoutType.default(PollLayoutTypes.DEFAULT).describe('The layout of the poll'),
});

export type PollCreateRequest = z.infer<typeof PollCreateRequest>;
export type MessageCreatePoll = z.input<typeof PollCreateRequest>;

export const PollVoteRequest = z.object({
	answer_ids: z
		.array(coerceNumberFromString(Int32Type.min(1)))
		.max(POLL_ANSWERS_HARD_MAX)
		.describe('The answers to vote for. An empty list removes your votes'),
});

export type PollVoteRequest = z.infer<typeof PollVoteRequest>;

const PollEmojiResponse = z.object({
	id: SnowflakeStringType.nullable().describe('The ID of the custom emoji, or null for a Unicode emoji'),
	name: z.string().describe('The Unicode emoji, or the name of the custom emoji'),
	animated: z.boolean().optional().describe('Whether the custom emoji is animated'),
});

const PollMediaResponse = z.object({
	text: z.string().describe('The text'),
	emoji: PollEmojiResponse.optional().describe('The emoji shown next to the text'),
});

const PollAnswerResponse = z.object({
	answer_id: Int32Type.describe('The ID of the answer, from 1 in order'),
	poll_media: PollMediaResponse.describe('The text and emoji of the answer'),
});

const PollAnswerCountResponse = z.object({
	id: Int32Type.describe('The ID of the answer'),
	count: Int32Type.describe('The number of votes for the answer'),
	me_voted: z
		.boolean()
		.optional()
		.describe('Whether the current user voted for the answer. Left out of events sent to everyone'),
});

const PollResultsResponse = z.object({
	is_finalized: z.boolean().describe('Whether the counts are final because the poll has ended'),
	total_votes: Int32Type.describe('The number of votes on all answers together'),
	answer_counts: z
		.array(PollAnswerCountResponse)
		.optional()
		.describe(
			'The counts of the answers that have votes. Answers without votes are left out. The whole list is left out while results_visibility hides the counts from you',
		),
	me_answer_ids: z
		.array(Int32Type)
		.optional()
		.describe('The answers you voted for. Sent only to you, and only while answer_counts is left out'),
});

export const MessagePollResponse = z.object({
	question: z.object({text: z.string().describe('The question')}).describe('The question of the poll'),
	answers: z.array(PollAnswerResponse).describe('The answers to choose from'),
	expiry: z.iso.datetime().describe('When the poll ends'),
	allow_multiselect: z.boolean().describe('Whether a voter can pick more than one answer'),
	anonymous_voting: z.boolean().describe('Whether the votes are anonymous on this poll'),
	moderators_see_votes: z
		.boolean()
		.describe(
			'Whether members with SEE_VOTES_ON_ANONYMOUS_POLLS can see who voted on this anonymous poll. Copied from the channel when the poll is posted',
		),
	results_visibility: PollResultsVisibilityType.describe('When the vote counts are shown'),
	layout_type: Int32Type.describe('The layout of the poll'),
	results: PollResultsResponse.optional().describe('The vote counts of the poll'),
});

export type MessagePollResponse = z.infer<typeof MessagePollResponse>;

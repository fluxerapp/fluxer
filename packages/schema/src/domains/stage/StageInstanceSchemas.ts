// SPDX-License-Identifier: AGPL-3.0-or-later

import {STAGE_LIMITS, StageInstancePrivacyLevel} from '@fluxer/constants/src/StageConstants';
import {QueryBooleanType} from '@fluxer/schema/src/primitives/QueryValidators';
import {
	createInt32EnumType,
	createStringType,
	Int32Type,
	SnowflakeStringType,
	SnowflakeType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

export const StageInstancePrivacyLevelSchema = createInt32EnumType(
	[
		[StageInstancePrivacyLevel.PUBLIC, 'PUBLIC', 'Deprecated. The stage is visible publicly. Not supported'],
		[StageInstancePrivacyLevel.GUILD_ONLY, 'GUILD_ONLY', 'The stage is visible to members of the guild only'],
	],
	'Who can see the stage',
	'StageInstancePrivacyLevel',
);

const StageTopicType = createStringType(STAGE_LIMITS.TOPIC_MIN, STAGE_LIMITS.TOPIC_MAX);

export const StageInstanceResponse = z.object({
	id: SnowflakeStringType.describe('The ID of the stage instance'),
	guild_id: SnowflakeStringType.describe('The ID of the guild the stage belongs to'),
	channel_id: SnowflakeStringType.describe('The ID of the stage channel'),
	topic: z.string().describe(`The topic of the stage (${STAGE_LIMITS.TOPIC_MIN}-${STAGE_LIMITS.TOPIC_MAX} characters)`),
	privacy_level: StageInstancePrivacyLevelSchema,
	discoverable_disabled: z.boolean().describe('Deprecated. Always true'),
	guild_scheduled_event_id: SnowflakeStringType.nullable().describe(
		'The ID of the scheduled event for this stage. Always null',
	),
});

export type StageInstanceResponse = z.infer<typeof StageInstanceResponse>;

export const StageInstanceCreateRequest = z.object({
	channel_id: SnowflakeType.describe('The ID of the stage channel'),
	topic: StageTopicType.describe(
		`The topic of the stage (${STAGE_LIMITS.TOPIC_MIN}-${STAGE_LIMITS.TOPIC_MAX} characters)`,
	),
	privacy_level: StageInstancePrivacyLevelSchema.optional().describe(
		'Who can see the stage. Only GUILD_ONLY (2) is supported',
	),
	send_start_notification: z
		.boolean()
		.optional()
		.describe('Whether @everyone is notified that the stage started. Needs MENTION_EVERYONE'),
	guild_scheduled_event_id: SnowflakeType.nullish().describe(
		'The ID of the scheduled event for this stage. Must be null or left out',
	),
});

export type StageInstanceCreateRequest = z.infer<typeof StageInstanceCreateRequest>;

export const StageInstanceUpdateRequest = z.object({
	topic: StageTopicType.optional().describe(
		`The topic of the stage (${STAGE_LIMITS.TOPIC_MIN}-${STAGE_LIMITS.TOPIC_MAX} characters)`,
	),
	privacy_level: StageInstancePrivacyLevelSchema.optional().describe(
		'Who can see the stage. Only GUILD_ONLY (2) is supported',
	),
});

export type StageInstanceUpdateRequest = z.infer<typeof StageInstanceUpdateRequest>;

export const StageInstanceDeleteQuery = z.object({
	disconnect_all: QueryBooleanType.describe(
		'Fluxer extension. Also disconnects everyone in the stage. Needs MOVE_MEMBERS',
	),
});

export type StageInstanceDeleteQuery = z.infer<typeof StageInstanceDeleteQuery>;

export const StageCountsResponse = z.object({
	channel_id: SnowflakeStringType.describe('The ID of the stage channel'),
	listener_count: Int32Type.describe('Listeners in the stage, rounded'),
	speaker_count: Int32Type.describe('Speakers in the stage'),
	request_count: Int32Type.describe('Raised hands in the stage, rounded'),
});

export type StageCountsResponse = z.infer<typeof StageCountsResponse>;

// SPDX-License-Identifier: AGPL-3.0-or-later

import {STAGE_LIMITS} from '@fluxer/constants/src/StageConstants';
import {z} from 'zod';

const stageChannelsConfigFields = {
	enabled: z.boolean().describe('Whether stage channels can be created, started and joined on this instance'),
	everyone: z
		.boolean()
		.describe(
			'Whether every guild without STAGE_CHANNELS_DISABLED has stage channels, used once stages are on for everyone',
		),
	shards_enabled: z
		.boolean()
		.describe('Whether stage listeners above the origin room capacity are placed in shard rooms behind the relay'),
	max_participants: z
		.number()
		.int()
		.min(1)
		.max(STAGE_LIMITS.MAX_PARTICIPANTS)
		.describe('Most participants one stage can have, used when the channel user limit is 0'),
	guild_audience_max: z.number().int().min(1).max(1_000_000).describe('Most listeners across all stages of one guild'),
	max_speakers: z
		.number()
		.int()
		.min(1)
		.max(STAGE_LIMITS.MAX_SPEAKERS)
		.describe('Most speakers one stage can have, open invites included'),
	request_queue_max: z.number().int().min(1).max(100_000).describe('Most raised hands one stage can have'),
	origin_audience: z
		.number()
		.int()
		.min(0)
		.max(STAGE_LIMITS.MAX_USER_LIMIT)
		.describe('Listeners placed in the origin room before shard rooms are used'),
	shard_size: z.number().int().min(50).max(STAGE_LIMITS.MAX_USER_LIMIT).describe('Listeners per shard room'),
	join_rate: z.number().int().min(1).max(100_000).describe('Listener joins admitted per second per stage'),
	join_hold_ms: z
		.number()
		.int()
		.min(0)
		.max(4000)
		.describe('Longest time a listener join waits on the server before the client is told to try again'),
	shard_join_rate: z.number().int().min(1).max(100_000).describe('Listener joins admitted per second per shard room'),
	token_batch_ms: z.number().int().min(1).max(1000).describe('Longest wait before a listener token batch is sent'),
	token_batch_size: z.number().int().min(1).max(1000).describe('Most listener joins in one token batch'),
	persist_flush_ms: z
		.number()
		.int()
		.min(100)
		.max(60_000)
		.describe('Interval between listener voice state persistence flushes'),
	confirm_flush_ms: z
		.number()
		.int()
		.min(10)
		.max(10_000)
		.describe('Interval between listener join and leave confirmation flushes'),
	counts_ms: z.number().int().min(250).max(60_000).describe('Interval between stage count updates in small guilds'),
	counts_large_ms: z
		.number()
		.int()
		.min(250)
		.max(120_000)
		.describe('Interval between stage count updates in large guilds'),
	audience_list_ms: z
		.number()
		.int()
		.min(100)
		.max(60_000)
		.describe('Interval between audience list updates to one subscriber'),
	moderator_coalesce_ms: z
		.number()
		.int()
		.min(0)
		.max(10_000)
		.describe('Window that coalesces raised hand and invite updates sent to moderators'),
	auto_close_ms: z
		.number()
		.int()
		.min(10_000)
		.max(24 * 60 * 60 * 1000)
		.describe('Time without speakers or moderators after which a stage ends on its own'),
	moderator_grace_ms: z
		.number()
		.int()
		.min(5000)
		.max(60 * 60 * 1000)
		.describe('Time after the last moderator leaves a live stage before it ends on its own'),
	watch_coalesce_ms: z
		.number()
		.int()
		.min(50)
		.max(10_000)
		.describe('Window that coalesces speaker voice state updates to stage watchers in large guilds'),
};

export const StageChannelsConfigSchema = z.object({
	enabled: stageChannelsConfigFields.enabled.default(false),
	everyone: stageChannelsConfigFields.everyone.default(false),
	shards_enabled: stageChannelsConfigFields.shards_enabled.default(false),
	max_participants: stageChannelsConfigFields.max_participants.default(STAGE_LIMITS.DEFAULT_MAX_PARTICIPANTS),
	guild_audience_max: stageChannelsConfigFields.guild_audience_max.default(100_000),
	max_speakers: stageChannelsConfigFields.max_speakers.default(STAGE_LIMITS.MAX_SPEAKERS),
	request_queue_max: stageChannelsConfigFields.request_queue_max.default(1000),
	origin_audience: stageChannelsConfigFields.origin_audience.default(500),
	shard_size: stageChannelsConfigFields.shard_size.default(1000),
	join_rate: stageChannelsConfigFields.join_rate.default(1000),
	join_hold_ms: stageChannelsConfigFields.join_hold_ms.default(3000),
	shard_join_rate: stageChannelsConfigFields.shard_join_rate.default(250),
	token_batch_ms: stageChannelsConfigFields.token_batch_ms.default(25),
	token_batch_size: stageChannelsConfigFields.token_batch_size.default(200),
	persist_flush_ms: stageChannelsConfigFields.persist_flush_ms.default(1000),
	confirm_flush_ms: stageChannelsConfigFields.confirm_flush_ms.default(250),
	counts_ms: stageChannelsConfigFields.counts_ms.default(2000),
	counts_large_ms: stageChannelsConfigFields.counts_large_ms.default(10_000),
	audience_list_ms: stageChannelsConfigFields.audience_list_ms.default(1000),
	moderator_coalesce_ms: stageChannelsConfigFields.moderator_coalesce_ms.default(500),
	auto_close_ms: stageChannelsConfigFields.auto_close_ms.default(300_000),
	moderator_grace_ms: stageChannelsConfigFields.moderator_grace_ms.default(60_000),
	watch_coalesce_ms: stageChannelsConfigFields.watch_coalesce_ms.default(1000),
});

export type StageChannelsConfig = z.infer<typeof StageChannelsConfigSchema>;

export const DEFAULT_STAGE_CHANNELS_CONFIG: StageChannelsConfig = StageChannelsConfigSchema.parse({});

export const StageChannelsConfigResponse = StageChannelsConfigSchema;

export const StageChannelsConfigUpdateRequest = z.object(stageChannelsConfigFields).partial();

export type StageChannelsConfigUpdateRequest = z.infer<typeof StageChannelsConfigUpdateRequest>;

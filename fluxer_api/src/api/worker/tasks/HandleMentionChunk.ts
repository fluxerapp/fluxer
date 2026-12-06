// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type ChannelID,
	createChannelID,
	createGuildID,
	createMessageID,
	createUserID,
	type GuildID,
	type MessageID,
	type UserID,
} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import type {ReadStateMarker} from '@app/api/read_state/ReadStateRepository';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {
	mentionFanoutBudget,
	newWindowHealth,
	readCost,
	timed,
	writeCost,
} from '@app/api/worker/tasks/MentionFanoutBudget';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {ReadStateFlags} from '@fluxer/constants/src/ThreadConstants';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import type {WorkerTaskHandler, WorkerTaskHelpers} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const MENTION_WRITE_CONCURRENCY = 16;
const MAX_MEMBER_RETRIES = 5;
const droppedMembers = registerCounter(
	'fluxer_api_mention_fanout_members_dropped_total',
	'Members whose mention writes still failed after every retry',
);
const THREAD_READ_STATE_FLAGS = ReadStateFlags.IS_GUILD_CHANNEL | ReadStateFlags.IS_THREAD;

function threadReadStateMarker(guildId: GuildID): ReadStateMarker | null {
	return {flags: THREAD_READ_STATE_FLAGS, guildId};
}
const MentionChunkEntrySchema = z.object({
	userId: z.string(),
	direct: z.boolean().optional(),
	role: z.boolean().optional(),
	everyone: z.boolean().optional(),
});
const PayloadSchema = z.object({
	channelId: z.string(),
	messageId: z.string(),
	guildId: z.string().optional(),
	chunkIndex: z.number().int().nonnegative().optional(),
	chunkCount: z.number().int().positive().optional(),
	thread: z.boolean().optional(),
	retry: z.number().int().nonnegative().optional(),
	mentions: z.array(MentionChunkEntrySchema),
});

function mergeMentionEntries(entries: Array<z.infer<typeof MentionChunkEntrySchema>>): Array<MentionChunkTarget> {
	const merged = new Map<string, MentionChunkTarget>();
	for (const entry of entries) {
		const existing = merged.get(entry.userId);
		if (existing) {
			existing.direct ||= entry.direct === true;
			existing.role ||= entry.role === true;
			existing.everyone ||= entry.everyone === true;
			continue;
		}
		merged.set(entry.userId, {
			userId: createUserID(BigInt(entry.userId)),
			direct: entry.direct === true,
			role: entry.role === true,
			everyone: entry.everyone === true,
		});
	}
	return Array.from(merged.values());
}

export interface MentionChunkTarget {
	userId: UserID;
	direct: boolean;
	role: boolean;
	everyone: boolean;
}

export interface MentionChunkOutcome {
	counted: number;
	suppressed: number;
	failed: Array<MentionChunkTarget>;
}

export function mentionChunkCost(mentions: ReadonlyArray<MentionChunkTarget>, inGuild: boolean): number {
	const settingsReads = inGuild ? mentions.filter((mention) => mention.everyone || mention.role).length : 0;
	return readCost(settingsReads + mentions.length) + writeCost(mentions.length * (inGuild ? 2 : 1));
}

export async function writeMentionChunk({
	channelId,
	messageId,
	guildId,
	marker,
	mentions,
}: {
	channelId: ChannelID;
	messageId: MessageID;
	guildId: GuildID | null;
	marker: ReadStateMarker | null;
	mentions: ReadonlyArray<MentionChunkTarget>;
}): Promise<MentionChunkOutcome> {
	const {userRepository, readStateService, kvClient} = getWorkerDependencies();
	const outcome: MentionChunkOutcome = {counted: 0, suppressed: 0, failed: []};
	const health = newWindowHealth();
	await mapWithConcurrency(mentions, MENTION_WRITE_CONCURRENCY, async (mention) => {
		try {
			let isEveryone = mention.everyone;
			let isRole = mention.role;
			if (guildId != null && (mention.everyone || mention.role)) {
				const settings = await timed(health, () => userRepository.findGuildSettings(mention.userId, guildId));
				isEveryone &&= !settings?.suppressEveryone;
				isRole &&= !settings?.suppressRoles;
			}
			if (!mention.direct && !isEveryone && !isRole) {
				outcome.suppressed++;
				return;
			}
			if (guildId != null) {
				await timed(health, () =>
					userRepository.createRecentMentions([
						{
							user_id: mention.userId,
							channel_id: channelId,
							message_id: messageId,
							guild_id: guildId,
							is_everyone: isEveryone,
							is_role: isRole,
						},
					]),
				);
			}
			await timed(health, () =>
				readStateService.bulkIncrementMentionCounts([{userId: mention.userId, channelId, messageId, marker}]),
			);
			outcome.counted++;
		} catch (error) {
			Logger.warn(
				{error, userId: mention.userId.toString(), messageId: messageId.toString()},
				'Mention write failed for one member, it is retried alone',
			);
			outcome.failed.push(mention);
		}
	});
	await mentionFanoutBudget(kvClient).report(health);
	return outcome;
}

export async function retryFailedMentions(
	addJob: WorkerTaskHelpers['addJob'],
	{
		channelId,
		messageId,
		guildId,
		thread,
		failed,
		retry,
	}: {
		channelId: ChannelID;
		messageId: MessageID;
		guildId: GuildID | null;
		thread: boolean;
		failed: ReadonlyArray<MentionChunkTarget>;
		retry: number;
	},
): Promise<void> {
	if (failed.length === 0) return;
	if (retry >= MAX_MEMBER_RETRIES) {
		droppedMembers.inc('', failed.length);
		Logger.error(
			{channelId: channelId.toString(), messageId: messageId.toString(), members: failed.length},
			'Gave up on mention writes for some members',
		);
		return;
	}
	try {
		await addJob(
			'handleMentionChunk',
			{
				channelId: channelId.toString(),
				messageId: messageId.toString(),
				...(guildId !== null && {guildId: guildId.toString()}),
				...(thread && {thread: true}),
				retry: retry + 1,
				mentions: failed.map((mention) => ({
					userId: mention.userId.toString(),
					direct: mention.direct,
					role: mention.role,
					everyone: mention.everyone,
				})),
			},
			{skipLedger: true},
		);
	} catch (error) {
		droppedMembers.inc('', failed.length);
		Logger.error(
			{error, channelId: channelId.toString(), messageId: messageId.toString(), members: failed.length},
			'Could not queue the retry of failed mention writes',
		);
	}
}

const handleMentionChunk: WorkerTaskHandler = async (payload, helpers) => {
	const validated = PayloadSchema.parse(payload);
	helpers.logger.debug({payload: validated}, 'Processing handleMentionChunk task');
	const channelId = createChannelID(BigInt(validated.channelId));
	const messageId = createMessageID(BigInt(validated.messageId));
	const guildId = validated.guildId ? createGuildID(BigInt(validated.guildId)) : null;
	const thread = validated.thread === true;
	const marker = thread && guildId !== null ? threadReadStateMarker(guildId) : null;
	if (thread && marker === null) {
		Logger.debug({channelId, messageId}, 'Thread mention chunk outside the experiment, skipping');
		return;
	}
	const mentions = mergeMentionEntries(validated.mentions);
	if (mentions.length === 0) {
		Logger.debug({channelId, messageId}, 'Mention chunk empty, skipping');
		return;
	}
	const {kvClient} = getWorkerDependencies();
	await mentionFanoutBudget(kvClient).take(mentionChunkCost(mentions, guildId !== null), 'bulk');
	const {counted, suppressed, failed} = await writeMentionChunk({channelId, messageId, guildId, marker, mentions});
	await retryFailedMentions(helpers.addJob, {
		channelId,
		messageId,
		guildId,
		thread,
		failed,
		retry: validated.retry ?? 0,
	});
	Logger.debug(
		{
			channelId,
			messageId,
			guildId,
			chunkIndex: validated.chunkIndex,
			chunkCount: validated.chunkCount,
			totalMentioned: counted,
			suppressedMentionCount: suppressed,
			failed: failed.length,
		},
		counted === 0 ? 'Mention chunk fully suppressed by notification settings' : 'Handled mention chunk',
	);
};

export default handleMentionChunk;

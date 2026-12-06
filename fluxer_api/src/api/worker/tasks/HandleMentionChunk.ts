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
import {paceMentionFanout} from '@app/api/worker/tasks/MentionFanoutPace';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {ReadStateFlags} from '@fluxer/constants/src/ThreadConstants';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const MENTION_SETTINGS_FETCH_CONCURRENCY = 16;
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
}): Promise<{counted: number; suppressed: number}> {
	const {userRepository, readStateService} = getWorkerDependencies();
	const settingsByUserId = new Map<
		string,
		{
			suppressEveryone: boolean;
			suppressRoles: boolean;
		}
	>();
	if (guildId != null) {
		const mentionsNeedingSettings = mentions.filter((mention) => mention.everyone || mention.role);
		const resolvedSettings = await mapWithConcurrency(
			mentionsNeedingSettings,
			MENTION_SETTINGS_FETCH_CONCURRENCY,
			async (mention) => ({
				userId: mention.userId,
				settings: await userRepository.findGuildSettings(mention.userId, guildId),
			}),
		);
		for (const {userId, settings: userSettings} of resolvedSettings) {
			settingsByUserId.set(userId.toString(), {
				suppressEveryone: userSettings?.suppressEveryone ?? false,
				suppressRoles: userSettings?.suppressRoles ?? false,
			});
		}
	}
	const countedMentions = mentions.filter((mention) => {
		if (mention.direct) {
			return true;
		}
		const settings = settingsByUserId.get(mention.userId.toString());
		if (mention.everyone && !settings?.suppressEveryone) {
			return true;
		}
		if (mention.role && !settings?.suppressRoles) {
			return true;
		}
		return false;
	});
	if (countedMentions.length === 0) {
		return {counted: 0, suppressed: mentions.length};
	}
	await readStateService.bulkIncrementMentionCounts(
		countedMentions.map((mention) => ({userId: mention.userId, channelId, messageId, marker})),
	);
	if (guildId != null) {
		await userRepository.createRecentMentions(
			countedMentions.map((mention) => {
				const settings = settingsByUserId.get(mention.userId.toString());
				return {
					user_id: mention.userId,
					channel_id: channelId,
					message_id: messageId,
					guild_id: guildId,
					is_everyone: mention.everyone && !settings?.suppressEveryone,
					is_role: mention.role && !settings?.suppressRoles,
				};
			}),
		);
	}
	return {counted: countedMentions.length, suppressed: mentions.length - countedMentions.length};
}

const handleMentionChunk: WorkerTaskHandler = async (payload, helpers) => {
	const validated = PayloadSchema.parse(payload);
	helpers.logger.debug({payload: validated}, 'Processing handleMentionChunk task');
	const channelId = createChannelID(BigInt(validated.channelId));
	const messageId = createMessageID(BigInt(validated.messageId));
	const guildId = validated.guildId ? createGuildID(BigInt(validated.guildId)) : null;
	const marker = validated.thread && guildId !== null ? threadReadStateMarker(guildId) : null;
	if (validated.thread && marker === null) {
		Logger.debug({channelId, messageId}, 'Thread mention chunk outside the experiment, skipping');
		return;
	}
	const mentions = mergeMentionEntries(validated.mentions);
	if (mentions.length === 0) {
		Logger.debug({channelId, messageId}, 'Mention chunk empty, skipping');
		return;
	}
	await paceMentionFanout(mentions.length);
	const {counted, suppressed} = await writeMentionChunk({channelId, messageId, guildId, marker, mentions});
	Logger.debug(
		{
			channelId,
			messageId,
			guildId,
			chunkIndex: validated.chunkIndex,
			chunkCount: validated.chunkCount,
			totalMentioned: counted,
			suppressedMentionCount: suppressed,
		},
		counted === 0 ? 'Mention chunk fully suppressed by notification settings' : 'Handled mention chunk',
	);
};

export default handleMentionChunk;

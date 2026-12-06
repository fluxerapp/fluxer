// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {
	type ChannelID,
	createChannelID,
	createGuildID,
	createMessageID,
	createRoleID,
	createUserID,
	type GuildID,
	type MessageID,
	type RoleID,
	type UserID,
} from '@app/api/BrandedTypes';
import type {GatewayMentionSourceEntry, IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import {mentionChunkCost, retryFailedMentions, writeMentionChunk} from '@app/api/worker/tasks/HandleMentionChunk';
import {mentionFanoutBudget} from '@app/api/worker/tasks/MentionFanoutBudget';
import {mentionFanoutModeFor} from '@app/api/worker/tasks/MentionFanoutControl';
import {MENTION_FANOUT_REGISTER_MAX_AGE_MS, MentionFanoutRegistry} from '@app/api/worker/tasks/MentionFanoutRegistry';
import {enqueueMentionFanoutSnapshot} from '@app/api/worker/tasks/MentionFanoutSnapshot';
import {ThreadMentionScope} from '@app/api/worker/tasks/ThreadMentionScope';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {WorkerQueueOverflowError} from '@app/api/worker/WorkerQueueOverflowError';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {WorkerTaskHandler, WorkerTaskHelpers} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const MENTION_CHUNK_SIZE = 250;
const MENTION_CHUNK_KEY_DIGEST_LENGTH = 32;
const MENTION_CHUNK_ENQUEUE_CONCURRENCY = 16;
const MENTION_SOURCE_PAGE_SIZE = 5000;
const MENTION_DIRECT_MAX = 1000;
const DIRECT_BUDGET_WAIT_MS = 2000;
const mentionFanoutEvents = registerCounter(
	'fluxer_api_mention_fanout_events_total',
	'Guild mentions routed by the root job, by lane',
);
const PayloadSchema = z.object({
	channelId: z.string(),
	messageId: z.string(),
	authorId: z.string(),
	guildId: z.string().optional(),
	mentionHere: z.boolean().optional(),
	mentionEveryone: z.boolean().optional(),
	mentionUserIds: z.array(z.string()).optional(),
	mentionRoleIds: z.array(z.string()).optional(),
});

interface MentionSources {
	direct: Map<string, UserID>;
	role: Map<string, UserID>;
	everyone: Map<string, UserID>;
}

interface MentionChunkEntry {
	userId: string;
	direct: boolean;
	role: boolean;
	everyone: boolean;
}

function createMentionSources(): MentionSources {
	return {
		direct: new Map(),
		role: new Map(),
		everyone: new Map(),
	};
}

function addMentionSource(target: Map<string, UserID>, userIds: Array<UserID>): void {
	for (const userId of userIds) {
		target.set(userId.toString(), userId);
	}
}

function getMentionChunkEntries(sources: MentionSources): Array<MentionChunkEntry> {
	const entries = new Map<string, MentionChunkEntry>();
	for (const [sourceName, source] of [
		['direct', sources.direct],
		['role', sources.role],
		['everyone', sources.everyone],
	] as const) {
		for (const [key] of source) {
			let entry = entries.get(key);
			if (!entry) {
				entry = {
					userId: key,
					direct: false,
					role: false,
					everyone: false,
				};
				entries.set(key, entry);
			}
			entry[sourceName] = true;
		}
	}
	return Array.from(entries.values());
}

function chunkEntries(entries: Array<MentionChunkEntry>, chunkSize: number): Array<Array<MentionChunkEntry>> {
	const chunks: Array<Array<MentionChunkEntry>> = [];
	for (let index = 0; index < entries.length; index += chunkSize) {
		chunks.push(entries.slice(index, index + chunkSize));
	}
	return chunks;
}

function toMentionChunkEntry(entry: GatewayMentionSourceEntry): MentionChunkEntry {
	return {
		userId: entry.userId.toString(),
		direct: entry.direct,
		role: entry.role,
		everyone: entry.everyone,
	};
}

function mentionChunkJobKey(messageId: string, chunk: Array<MentionChunkEntry>): string {
	const digest = createHash('sha256');
	for (const entry of chunk) {
		digest.update(`${entry.userId}:${entry.direct ? 1 : 0}:${entry.role ? 1 : 0}:${entry.everyone ? 1 : 0}\n`);
	}
	return `mention-chunk:${messageId}:${digest.digest('hex').slice(0, MENTION_CHUNK_KEY_DIGEST_LENGTH)}`;
}

async function enqueueMentionChunks({
	chunks,
	channelId,
	messageId,
	guildId,
	addJob,
	firstChunkIndex = 0,
	chunkCount,
	thread = false,
}: {
	chunks: Array<Array<MentionChunkEntry>>;
	channelId: string;
	messageId: string;
	guildId?: string;
	addJob: WorkerTaskHelpers['addJob'];
	firstChunkIndex?: number;
	chunkCount?: number;
	thread?: boolean;
}): Promise<number> {
	for (let offset = 0; offset < chunks.length; offset += MENTION_CHUNK_ENQUEUE_CONCURRENCY) {
		const chunkSlice = chunks.slice(offset, offset + MENTION_CHUNK_ENQUEUE_CONCURRENCY);
		await Promise.all(
			chunkSlice.map((chunk, localIndex) => {
				const index = firstChunkIndex + offset + localIndex;
				return addJob(
					'handleMentionChunk',
					{
						channelId,
						messageId,
						guildId,
						chunkIndex: index,
						...(chunkCount !== undefined && {chunkCount}),
						...(thread && {thread: true}),
						mentions: chunk,
					},
					{
						jobKey: mentionChunkJobKey(messageId, chunk),
						skipLedger: true,
					},
				);
			}),
		);
	}
	return firstChunkIndex + chunks.length;
}

async function enqueueGuildMentionSourcePages({
	gatewayService,
	guildId,
	channelId,
	authorId,
	messageId,
	mentionEveryone,
	mentionHere,
	roleIds,
	userIds,
	addJob,
	threadScope,
}: {
	gatewayService: IGatewayService;
	guildId: GuildID;
	channelId: ChannelID;
	authorId: UserID;
	messageId: MessageID;
	mentionEveryone: boolean;
	mentionHere: boolean;
	roleIds: Array<RoleID>;
	userIds: Array<UserID>;
	addJob: WorkerTaskHelpers['addJob'];
	threadScope: ThreadMentionScope | null;
}): Promise<{totalMentioned: number; chunkCount: number; pageCount: number}> {
	let cursor: string | undefined;
	let chunkIndex = 0;
	let pageCount = 0;
	let totalMentioned = 0;
	do {
		const page = await gatewayService.resolveMentionSourcesPage({
			guildId,
			channelId,
			authorId,
			mentionEveryone,
			mentionHere,
			roleIds,
			userIds,
			limit: MENTION_SOURCE_PAGE_SIZE,
			...(cursor !== undefined && {cursor}),
		});
		pageCount++;
		const mentions = threadScope ? await threadScope.filter(page.mentions) : page.mentions;
		totalMentioned += mentions.length;
		const chunks = chunkEntries(mentions.map(toMentionChunkEntry), MENTION_CHUNK_SIZE);
		chunkIndex = await enqueueMentionChunks({
			chunks,
			channelId: channelId.toString(),
			messageId: messageId.toString(),
			guildId: guildId.toString(),
			addJob,
			firstChunkIndex: chunkIndex,
			thread: threadScope !== null,
		});
		const nextCursor = page.nextCursor ?? undefined;
		if (nextCursor !== undefined && nextCursor === cursor) {
			throw new Error('Gateway mention source page cursor did not advance');
		}
		cursor = nextCursor;
	} while (cursor !== undefined);
	return {
		totalMentioned,
		chunkCount: chunkIndex,
		pageCount,
	};
}

interface AudienceProbe {
	entries: Array<GatewayMentionSourceEntry>;
	complete: boolean;
}

async function probeAudience(
	gatewayService: IGatewayService,
	params: Omit<Parameters<IGatewayService['resolveMentionSourcesPage']>[0], 'limit' | 'cursor'>,
): Promise<AudienceProbe> {
	const entries: Array<GatewayMentionSourceEntry> = [];
	let cursor: string | undefined;
	do {
		const page = await gatewayService.resolveMentionSourcesPage({
			...params,
			limit: MENTION_DIRECT_MAX + 1 - entries.length,
			...(cursor !== undefined && {cursor}),
		});
		entries.push(...page.mentions);
		if (page.nextCursor === null) return {entries, complete: true};
		cursor = page.nextCursor;
	} while (entries.length <= MENTION_DIRECT_MAX);
	return {entries, complete: false};
}

async function routeGuildMentions({
	mode,
	gatewayService,
	kvClient,
	addJob,
	guildId,
	channelId,
	authorId,
	messageId,
	mentionEveryone,
	mentionHere,
	roleIds,
	userIds,
}: {
	mode: 'on' | 'shadow';
	gatewayService: IGatewayService;
	kvClient: IKVProvider;
	addJob: WorkerTaskHelpers['addJob'];
	guildId: GuildID;
	channelId: ChannelID;
	authorId: UserID;
	messageId: MessageID;
	mentionEveryone: boolean;
	mentionHere: boolean;
	roleIds: Array<RoleID>;
	userIds: Array<UserID>;
}): Promise<boolean> {
	if (Date.now() - snowflakeToDate(messageId).getTime() > MENTION_FANOUT_REGISTER_MAX_AGE_MS) return false;
	const probe = await probeAudience(gatewayService, {
		guildId,
		channelId,
		authorId,
		mentionEveryone,
		mentionHere,
		roleIds,
		userIds,
		maxJoinedAtMs: snowflakeToDate(messageId).getTime(),
	});
	if (probe.complete) {
		if (mode === 'shadow') return false;
		if (probe.entries.length === 0) {
			mentionFanoutEvents.inc('lane="direct"');
			return true;
		}
		const granted = await mentionFanoutBudget(kvClient).tryTake(
			mentionChunkCost(probe.entries, true),
			'direct',
			DIRECT_BUDGET_WAIT_MS,
		);
		if (granted) {
			mentionFanoutEvents.inc('lane="direct"');
			const {failed} = await writeMentionChunk({channelId, messageId, guildId, marker: null, mentions: probe.entries});
			await retryFailedMentions(addJob, {channelId, messageId, guildId, thread: false, failed, retry: 0});
			return true;
		}
	}
	const registry = new MentionFanoutRegistry();
	const registered = await registry.register({
		guildId,
		messageId,
		channelId,
		authorId,
		mentionEveryone,
		mentionHere,
		roleIds,
		userIds,
		shadow: mode === 'shadow',
	});
	mentionFanoutEvents.inc(`lane="${mode === 'shadow' ? 'shadow' : 'bulk'}"`);
	if (registered) {
		try {
			await enqueueMentionFanoutSnapshot(addJob, {guildId, messageId});
		} catch (error) {
			if (!(error instanceof WorkerQueueOverflowError)) throw error;
			Logger.warn({guildId, messageId}, 'Bulk mention snapshot not queued, the reaper picks it up');
		}
	}
	return mode === 'on';
}

const handleMentions: WorkerTaskHandler = async (payload, helpers) => {
	const validated = PayloadSchema.parse(payload);
	helpers.logger.debug({payload: validated}, 'Processing handleMentions task');
	const {channelRepository, gatewayService, kvClient} = getWorkerDependencies();
	const authorId = createUserID(BigInt(validated.authorId));
	const channelId = createChannelID(BigInt(validated.channelId));
	const messageId = createMessageID(BigInt(validated.messageId));
	const payloadGuildId = validated.guildId ? createGuildID(BigInt(validated.guildId)) : null;
	const mentionHere = validated.mentionHere ?? false;
	const message = await channelRepository.messages.getMessage(channelId, messageId);
	if (!message) {
		Logger.debug({messageId}, 'handleMentions: Message not found, skipping');
		return;
	}
	const channel = await channelRepository.channelData.findUnique(channelId);
	if (!channel) {
		Logger.debug({channelId}, 'handleMentions: Channel not found, skipping');
		return;
	}
	const mentionEveryone = validated.mentionEveryone ?? (message.mentionEveryone && !mentionHere);
	const roleIds =
		validated.mentionRoleIds?.map((roleId) => createRoleID(BigInt(roleId))) ?? Array.from(message.mentionedRoleIds);
	const userIds =
		validated.mentionUserIds?.map((userId) => createUserID(BigInt(userId))) ?? Array.from(message.mentionedUserIds);
	if (channel.guildId) {
		const threadScope = await ThreadMentionScope.load({channelRepository, gatewayService}, channel, messageId);
		const mode = threadScope ? 'off' : await mentionFanoutModeFor(kvClient, channel.guildId);
		if (mode === 'on' || mode === 'shadow') {
			const routed = await routeGuildMentions({
				mode,
				gatewayService,
				kvClient,
				addJob: helpers.addJob,
				guildId: channel.guildId,
				channelId,
				authorId,
				messageId,
				mentionEveryone,
				mentionHere,
				roleIds,
				userIds,
			});
			if (routed) return;
		}
		const result = await enqueueGuildMentionSourcePages({
			gatewayService,
			guildId: channel.guildId,
			channelId,
			authorId,
			mentionEveryone,
			mentionHere,
			roleIds,
			userIds,
			messageId,
			addJob: helpers.addJob,
			threadScope,
		});
		await threadScope?.finish();
		if (result.totalMentioned === 0) {
			Logger.debug({channelId, guildId: channel.guildId}, 'No users to mention, skipping read state updates');
			return;
		}
		Logger.debug(
			{
				channelId,
				guildId: channel.guildId,
				totalMentioned: result.totalMentioned,
				chunkCount: result.chunkCount,
				pageCount: result.pageCount,
				everyoneMention: mentionEveryone,
				hereMention: mentionHere,
				roleCount: roleIds.length,
				userCount: userIds.length,
			},
			'Enqueued paged mention source chunks',
		);
		return;
	}
	const sources = createMentionSources();
	const dmMentionedUserIds = userIds.filter((userId) => userId !== authorId);
	addMentionSource(sources.direct, dmMentionedUserIds);
	Logger.debug({channelId, userMentionCount: dmMentionedUserIds.length}, 'Handled DM user mentions');
	const mentionEntries = getMentionChunkEntries(sources);
	if (mentionEntries.length === 0) {
		Logger.debug(
			{channelId, guildId: channel.guildId ?? payloadGuildId},
			'No users to mention, skipping read state updates',
		);
		return;
	}
	const effectiveGuildId = channel.guildId ?? payloadGuildId;
	const chunks = chunkEntries(mentionEntries, MENTION_CHUNK_SIZE);
	await enqueueMentionChunks({
		chunks,
		channelId: channelId.toString(),
		messageId: messageId.toString(),
		guildId: effectiveGuildId?.toString(),
		addJob: helpers.addJob,
		chunkCount: chunks.length,
	});
	Logger.debug(
		{
			channelId,
			guildId: effectiveGuildId,
			totalMentioned: mentionEntries.length,
			chunkCount: chunks.length,
			everyoneMentions: mentionEveryone ? 1 : 0,
			roleMentions: roleIds.length,
			userMentions: userIds.length,
		},
		'Enqueued mention chunks',
	);
};

export default handleMentions;

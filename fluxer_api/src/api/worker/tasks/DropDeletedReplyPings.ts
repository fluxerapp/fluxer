// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID, createMessageID, createUserID, type MessageID, type UserID} from '@app/api/BrandedTypes';
import {dispatchMessageUpdateBroadcast} from '@app/api/channel/services/message/MessageGatewayDispatch';
import {createMessageResponseDataService} from '@app/api/channel/services/message/MessageResponseDataService';
import {MessageSearchService} from '@app/api/channel/services/message/MessageSearchService';
import {MessageWriteLock} from '@app/api/channel/services/message/MessageWriteLock';
import type {Channel} from '@app/api/models/Channel';
import type {Message} from '@app/api/models/Message';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {ChannelTypes, MessageReferenceTypes, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const REPLY_PAGE_SIZE = 100;
const REPLIES_PER_RUN = 500;
const REPLY_CONCURRENCY = 8;

const Snowflake = z.string().regex(/^\d{1,20}$/);
const PayloadSchema = z.object({
	channelId: Snowflake,
	targets: z
		.array(z.object({messageId: Snowflake, authorId: Snowflake}))
		.min(1)
		.max(100),
	afterReplyId: Snowflake.optional(),
});

interface DeletedTarget {
	messageId: MessageID;
	authorId: UserID;
}

function repliesTo(reply: Message, target: DeletedTarget): boolean {
	return (
		reply.type === MessageTypes.REPLY &&
		reply.reference?.type === MessageReferenceTypes.DEFAULT &&
		reply.reference.messageId === target.messageId
	);
}

async function explicitlyMentions(contents: Array<string>, authorId: UserID): Promise<Array<boolean>> {
	const extracted = await createMessageResponseDataService().extractMentions(contents);
	if (extracted.length !== contents.length) {
		throw new Error(`Mention extraction returned ${extracted.length} results for ${contents.length} contents`);
	}
	const author = authorId.toString();
	return extracted.map((mentions) => mentions.users.includes(author));
}

async function explicitMentionsByContent(
	replies: ReadonlyArray<Message | null>,
	target: DeletedTarget,
): Promise<Map<string, boolean>> {
	const contents = [
		...new Set(
			replies
				.filter((reply): reply is Message => reply != null && repliesTo(reply, target))
				.filter((reply) => reply.mentionedUserIds.has(target.authorId))
				.map((reply) => reply.content ?? ''),
		),
	];
	if (contents.length === 0) return new Map();
	const explicit = await explicitlyMentions(contents, target.authorId);
	return new Map(contents.map((content, index) => [content, explicit[index]!]));
}

async function isExplicitlyMentioned(
	reply: Message,
	target: DeletedTarget,
	explicitByContent: ReadonlyMap<string, boolean>,
): Promise<boolean> {
	const content = reply.content ?? '';
	const known = explicitByContent.get(content);
	if (known !== undefined) return known;
	const [explicit] = await explicitlyMentions([content], target.authorId);
	return explicit!;
}

async function dropInboxMention(channel: Channel, reply: Message, target: DeletedTarget): Promise<void> {
	if (channel.guildId == null) return;
	const {userRepository, readStateService} = getWorkerDependencies();
	const mention = await userRepository.getRecentMention(target.authorId, reply.id);
	if (!mention || mention.isEveryone || mention.isRole) return;
	await userRepository.deleteRecentMention(mention);
	await readStateService.dropMention({userId: target.authorId, channelId: channel.id, messageId: reply.id});
}

async function dropReplyPing(
	channel: Channel,
	target: DeletedTarget,
	replyId: MessageID,
	explicitByContent: ReadonlyMap<string, boolean>,
): Promise<void> {
	const {channelRepository, cacheService, gatewayService, userRepository, workerService} = getWorkerDependencies();
	const lock = new MessageWriteLock(cacheService, channelRepository.messages);
	const result = await lock.withFreshMessage(channel.id, replyId, async (fresh) => {
		if (!fresh || !repliesTo(fresh, target)) return null;
		if (
			!fresh.mentionedUserIds.has(target.authorId) ||
			(await isExplicitlyMentioned(fresh, target, explicitByContent))
		) {
			return {reply: fresh, changed: false};
		}
		const mentionUsers = new Set(fresh.mentionedUserIds);
		mentionUsers.delete(target.authorId);
		const reply = await channelRepository.messages.upsertMessage(
			{...fresh.toRow(), mention_users: mentionUsers.size > 0 ? mentionUsers : null},
			fresh.toRow(),
		);
		return {reply, changed: true};
	});
	if (!result || result.reply.mentionedUserIds.has(target.authorId)) return;
	if (result.changed) {
		await dispatchMessageUpdateBroadcast({gatewayService, channel, message: result.reply});
		if (channel.indexedAt != null) {
			new MessageSearchService(userRepository, workerService).updateMessageIndex(result.reply);
		}
	}
	await dropInboxMention(channel, result.reply, target);
}

function canPingRepliedUser(channel: Channel): boolean {
	return channel.type !== ChannelTypes.DM && channel.type !== ChannelTypes.DM_PERSONAL_NOTES;
}

const dropDeletedReplyPings: WorkerTaskHandler = async (payload, helpers) => {
	const validated = PayloadSchema.parse(payload);
	const channelId = createChannelID(BigInt(validated.channelId));
	const targets: Array<DeletedTarget> = validated.targets.map((target) => ({
		messageId: createMessageID(BigInt(target.messageId)),
		authorId: createUserID(BigInt(target.authorId)),
	}));
	const {channelRepository} = getWorkerDependencies();
	const messages = channelRepository.messages;
	const channel = await channelRepository.channelData.findUnique(channelId);
	let budget = REPLIES_PER_RUN;
	let afterReplyId = validated.afterReplyId ? createMessageID(BigInt(validated.afterReplyId)) : undefined;
	for (const [index, target] of targets.entries()) {
		if (channel && canPingRepliedUser(channel)) {
			if (await messages.getMessage(channelId, target.messageId)) {
				afterReplyId = undefined;
				continue;
			}
			while (true) {
				if (budget <= 0) {
					await helpers.addJob(
						'dropDeletedReplyPings',
						{
							channelId: validated.channelId,
							targets: validated.targets.slice(index),
							...(afterReplyId !== undefined && {afterReplyId: afterReplyId.toString()}),
						},
						{skipLedger: true},
					);
					return;
				}
				const replyIds = await messages.listReplyIds(channelId, target.messageId, afterReplyId, REPLY_PAGE_SIZE);
				const replies = await mapWithConcurrency(replyIds, REPLY_CONCURRENCY, (replyId) =>
					messages.getMessage(channelId, replyId),
				);
				const explicitByContent = await explicitMentionsByContent(replies, target);
				await mapWithConcurrency(replyIds, REPLY_CONCURRENCY, (replyId) =>
					dropReplyPing(channel, target, replyId, explicitByContent),
				);
				budget -= replyIds.length;
				if (replyIds.length < REPLY_PAGE_SIZE) break;
				afterReplyId = replyIds[replyIds.length - 1];
			}
		}
		await messages.deleteReplyIndex(channelId, target.messageId);
		afterReplyId = undefined;
	}
};

export default dropDeletedReplyPings;

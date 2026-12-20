// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import {HIDDEN_SPOILER_DESCRIPTOR, MESSAGE_COUNT_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import Messages from '@app/features/messaging/state/MessagingMessages';
import {renderAstToPlaintext} from '@app/features/messaging/utils/markdown/Plaintext';
import type {Node as MarkdownNode} from '@app/features/messaging/utils/markdown/parser/Nodes';
import {getEmojiName} from '@app/features/messaging/utils/ReactionUtils';
import {SystemMessageUtils} from '@app/features/messaging/utils/SystemMessageUtils';
import ChannelThreads from '@app/features/threads/state/ChannelThreads';
import * as DateUtils from '@app/features/user/utils/DateFormatting';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const REPLYING_TO_DESCRIPTOR = msg({
	message: 'replying to {authorName}',
	comment:
		'Screen reader fragment in the spoken summary of a message that replies to another message. Lowercase because it appears inside a longer sentence. authorName is who wrote the message being replied to.',
});
const EDITED_DESCRIPTOR = msg({
	message: 'edited',
	comment:
		'Screen reader fragment for a message that has been edited. Lowercase because it appears inside a longer sentence.',
});
const PINNED_DESCRIPTOR = msg({
	message: 'pinned',
	context: 'pinned message',
	comment: 'Screen reader fragment for a pinned message. Lowercase because it appears inside a longer sentence.',
});
const ATTACHMENTS_DESCRIPTOR = msg({
	message: '{count, plural, one {# attachment} other {# attachments}}: {fileNames}',
	comment:
		'Screen reader fragment listing the files attached to a message. count is the number of files, fileNames is a comma separated list of their names or descriptions.',
});
const STICKERS_DESCRIPTOR = msg({
	message: '{count, plural, one {# sticker} other {# stickers}}: {stickerNames}',
	comment:
		'Screen reader fragment listing the stickers on a message. count is the number of stickers, stickerNames is a comma separated list of their names.',
});
const EMBED_WITH_TITLE_DESCRIPTOR = msg({
	message: 'link preview: {title}',
	comment:
		'Screen reader fragment for a link preview (embed) on a message. title is the title of the linked page or post.',
});
const EMBEDS_DESCRIPTOR = msg({
	message: '{count, plural, one {# link preview} other {# link previews}}',
	comment: 'Screen reader fragment for link previews (embeds) without a title on a message. count is the number.',
});
const REACTION_DESCRIPTOR = msg({
	message: '{emojiName}, {count, plural, one {# reaction} other {# reactions}}',
	comment:
		'Screen reader fragment for one reaction on a message, such as "thumbsup, 2 reactions". emojiName is the emoji name, count is how many people reacted with it.',
});
const THREAD_DESCRIPTOR = msg({
	message: 'thread {threadName}, {messageCount}',
	comment:
		'Screen reader fragment for a thread started from a message. threadName is the thread name, messageCount is text such as "4 messages".',
});
const NO_TEXT_CONTENT_DESCRIPTOR = msg({
	message: 'no text content',
	comment:
		'Screen reader fragment indicating the message has no text body. Lowercase because it appears inside a longer sentence.',
});

const MAX_SPOKEN_CONTENT_LENGTH = 1000;

const normalizeSpokenText = (text: string): string => text.replace(/\s+/g, ' ').trim();

const truncateSpokenText = (text: string): string => {
	const normalized = normalizeSpokenText(text);
	if (normalized.length <= MAX_SPOKEN_CONTENT_LENGTH) return normalized;
	return `${normalized.slice(0, MAX_SPOKEN_CONTENT_LENGTH - 3).trimEnd()}...`;
};

const describeReplyContext = (message: Message, channel: Channel, i18n: I18n): string | null => {
	const reference = message.messageReference;
	if (!reference?.message_id || message.isCrosspostCopy) return null;
	const referenced = Messages.getMessage(reference.channel_id ?? message.channelId, reference.message_id);
	if (!referenced) return null;
	const authorName = NicknameUtils.getNickname(referenced.author, channel.guildId, channel.id);
	return i18n._(REPLYING_TO_DESCRIPTOR, {authorName});
};

const describeAccessories = (message: Message, i18n: I18n): Array<string> => {
	const parts: Array<string> = [];
	if (message.attachments.length > 0) {
		const fileNames = message.attachments
			.map((attachment) => normalizeSpokenText(attachment.description || attachment.filename))
			.join(', ');
		parts.push(i18n._(ATTACHMENTS_DESCRIPTOR, {count: message.attachments.length, fileNames}));
	}
	if (message.stickerItems.length > 0) {
		const stickerNames = message.stickerItems.map((sticker) => sticker.name).join(', ');
		parts.push(i18n._(STICKERS_DESCRIPTOR, {count: message.stickerItems.length, stickerNames}));
	}
	let untitledEmbeds = 0;
	for (const embed of message.embeds) {
		const title = embed.title || embed.author?.name || embed.provider?.name;
		if (title) {
			parts.push(i18n._(EMBED_WITH_TITLE_DESCRIPTOR, {title: normalizeSpokenText(title)}));
		} else {
			untitledEmbeds++;
		}
	}
	if (untitledEmbeds > 0) {
		parts.push(i18n._(EMBEDS_DESCRIPTOR, {count: untitledEmbeds}));
	}
	return parts;
};

const describeReactions = (message: Message, i18n: I18n): Array<string> =>
	message.reactions
		.filter((reaction) => reaction.count > 0)
		.map((reaction) => i18n._(REACTION_DESCRIPTOR, {emojiName: getEmojiName(reaction.emoji), count: reaction.count}));

const describeThread = (message: Message, i18n: I18n): string | null => {
	const thread = ChannelThreads.getThread(message.id);
	if (!thread || thread.parentId !== message.channelId) return null;
	return i18n._(THREAD_DESCRIPTOR, {
		threadName: thread.name ?? '',
		messageCount: i18n._(MESSAGE_COUNT_DESCRIPTOR, {count: thread.messageCount}),
	});
};

interface MessageAccessibleNameInput {
	message: Message;
	channel: Channel;
	authorName: string;
	astNodes: ReadonlyArray<MarkdownNode>;
	i18n: I18n;
}

export function buildMessageAccessibleName({
	message,
	channel,
	authorName,
	astNodes,
	i18n,
}: MessageAccessibleNameInput): string {
	const timeLabel = DateUtils.getRelativeDateString(message.timestamp, i18n);
	if (message.isSystemMessage()) {
		const systemText = SystemMessageUtils.stringify(message, i18n);
		if (systemText) return `${normalizeSpokenText(systemText)}, ${timeLabel}`;
	}
	const header = [authorName, describeReplyContext(message, channel, i18n)].filter(Boolean).join(', ');
	const content = truncateSpokenText(
		renderAstToPlaintext(astNodes as Array<MarkdownNode>, {
			channelId: channel.id,
			preserveMarkdown: false,
			hideSpoilers: true,
			hiddenSpoilerText: i18n._(HIDDEN_SPOILER_DESCRIPTOR),
			includeEmojiNames: true,
			i18n,
		}),
	);
	const accessories = describeAccessories(message, i18n);
	const body = content || (accessories.length === 0 ? i18n._(NO_TEXT_CONTENT_DESCRIPTOR) : '');
	const details = [
		message.editedTimestamp != null ? i18n._(EDITED_DESCRIPTOR) : null,
		...accessories,
		...describeReactions(message, i18n),
		describeThread(message, i18n),
		message.pinned ? i18n._(PINNED_DESCRIPTOR) : null,
	].filter((part): part is string => Boolean(part));
	const spokenBody = [body, ...details].filter(Boolean).join(', ');
	return `${header}, ${timeLabel}: ${spokenBody}`;
}

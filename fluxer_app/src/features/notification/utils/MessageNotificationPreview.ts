// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	HIDDEN_SPOILER_DESCRIPTOR,
	STICKER_DESCRIPTOR,
	STICKERS_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {formatList} from '@app/features/i18n/utils/IntlCache';
import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import {parseMarkdownContent} from '@app/features/messaging/utils/markdown/MarkdownParseCache';
import {type PlaintextRenderOptions, renderAstToPlaintext} from '@app/features/messaging/utils/markdown/Plaintext';
import type {Node, TableCellNode, TableRowNode} from '@app/features/messaging/utils/markdown/parser/Nodes';
import {readPollResult} from '@app/features/messaging/utils/PollUtils';
import {SystemMessageUtils} from '@app/features/messaging/utils/SystemMessageUtils';
import {formatNameForStreamerMode} from '@app/features/user/utils/NicknameUtils';
import {MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import {mentionedUserNames} from '@fluxer/desktop_ipc/src/AccountEngineContract';
import type {MessageEmbed} from '@fluxer/schema/src/domains/message/EmbedSchemas';
import type {
	ChannelMention,
	MessageAttachment,
	MessageSnapshot,
	MessageStickerItem,
	Message as WireMessage,
} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const ATTACHMENT_DESCRIPTOR = msg({
	message: 'Attachment: {filename}',
	comment: 'Notification body shown when a message has no text but includes an attachment. filename is the file name.',
});
const FORWARDED_MESSAGE_DESCRIPTOR = msg({
	message: 'Forwarded a message',
	comment: 'Notification body shown when a forwarded message has no other previewable content.',
});
const STICKER_NOTIFICATION_BODY_DESCRIPTOR = msg({
	message: 'Sticker: {stickerName}',
	comment:
		'Notification body shown when a message has no text but includes one sticker. stickerName is the sticker name.',
});
const STICKERS_NOTIFICATION_BODY_DESCRIPTOR = msg({
	message: 'Stickers: {stickerNames}',
	comment:
		'Notification body shown when a message has no text but includes multiple stickers. stickerNames is a localized list of sticker names.',
});

const POLL_NOTIFICATION_BODY_DESCRIPTOR = msg({
	message: 'Poll: {question}',
	comment: 'Notification body shown for a message that is a poll. {question} is the poll question.',
});
const POLL_CLOSED_NOTIFICATION_BODY_DESCRIPTOR = msg({
	message: 'Poll closed: {question}',
	comment: 'Notification body shown when a poll ends. {question} is the poll question.',
});

interface MarkdownPreviewOptions {
	channelId: string;
	mentionChannels?: ReadonlyArray<ChannelMention>;
	resolveFromStores?: boolean;
	userNames?: Readonly<Record<string, string>>;
	spoken?: boolean;
	i18n: I18n;
}

interface MessagePreviewContent {
	attachments?: ReadonlyArray<MessageAttachment> | null;
	embeds?: ReadonlyArray<MessageEmbed> | null;
	stickers?: ReadonlyArray<MessageStickerItem> | null;
	poll?: {question: {text: string}} | null;
}

function isUserMessageType(type: number): boolean {
	return type === MessageTypes.DEFAULT || type === MessageTypes.REPLY || type === MessageTypes.CLIENT_SYSTEM;
}

function withUserNames(node: Node, userNames: Readonly<Record<string, string>>): Node {
	switch (node.type) {
		case 'Mention': {
			const name = node.kind.kind === 'User' ? userNames[node.kind.id] : undefined;
			return name === undefined ? node : {type: 'Text', content: `@${name}`};
		}
		case 'List':
			return {
				...node,
				items: node.items.map((item) => ({
					...item,
					children: item.children.map((child) => withUserNames(child, userNames)),
				})),
			};
		case 'Table':
			return {
				...node,
				header: withUserNames(node.header, userNames) as TableRowNode,
				rows: node.rows.map((row) => withUserNames(row, userNames) as TableRowNode),
			};
		case 'TableRow':
			return {...node, cells: node.cells.map((cell) => withUserNames(cell, userNames) as TableCellNode)};
		case 'Link':
			return node.text ? {...node, text: withUserNames(node.text, userNames)} : node;
		default:
			return 'children' in node
				? ({...node, children: node.children.map((child) => withUserNames(child, userNames))} as Node)
				: node;
	}
}

export function renderPlaintextWithUserNames(
	content: string,
	context: MarkdownContext,
	userNames: Readonly<Record<string, string>> | undefined,
	options: PlaintextRenderOptions,
): string {
	try {
		const {nodes} = parseMarkdownContent({content, context});
		return renderAstToPlaintext(userNames ? nodes.map((node) => withUserNames(node, userNames)) : nodes, options);
	} catch {
		return content;
	}
}

function renderMarkdownPreview(content: string | null | undefined, options: MarkdownPreviewOptions): string {
	if (!content) return '';
	return renderPlaintextWithUserNames(content, MarkdownContext.STANDARD_WITHOUT_JUMBO, options.userNames, {
		channelId: options.channelId,
		preserveMarkdown: !options.spoken,
		hideSpoilers: true,
		hiddenSpoilerText: options.spoken ? options.i18n._(HIDDEN_SPOILER_DESCRIPTOR) : undefined,
		includeEmojiNames: true,
		mentionChannels: options.mentionChannels,
		resolveFromStores: options.resolveFromStores,
		i18n: options.i18n,
	});
}

function buildAttachmentNotificationPreview(
	attachments: ReadonlyArray<MessageAttachment> | null | undefined,
	i18n: I18n,
): string {
	if (!attachments?.length) return '';
	return i18n._(ATTACHMENT_DESCRIPTOR, {filename: attachments[0].filename});
}

function buildEmbedNotificationPreview(embeds: ReadonlyArray<MessageEmbed> | null | undefined): string {
	if (!embeds?.length) return '';
	const embed = embeds[0];
	if (embed.description) {
		return embed.title ? `${embed.title}: ${embed.description}` : embed.description;
	}
	if (embed.title) {
		return embed.title;
	}
	if (embed.fields?.length) {
		const field = embed.fields[0];
		return [field.name, field.value].filter(Boolean).join(': ');
	}
	return '';
}

function buildStickerNotificationPreview(
	stickers: ReadonlyArray<MessageStickerItem> | null | undefined,
	i18n: I18n,
): string {
	if (!stickers?.length) return '';
	const stickerNames = stickers.map((sticker) => sticker.name.trim()).filter(Boolean);
	if (stickerNames.length === 0) {
		return i18n._(stickers.length === 1 ? STICKER_DESCRIPTOR : STICKERS_DESCRIPTOR);
	}
	if (stickers.length === 1) {
		return i18n._(STICKER_NOTIFICATION_BODY_DESCRIPTOR, {stickerName: stickerNames[0]});
	}
	const formattedStickerNames = formatList(stickerNames, {
		locale: i18n.locale,
		style: 'long',
		type: 'conjunction',
	});
	return i18n._(STICKERS_NOTIFICATION_BODY_DESCRIPTOR, {stickerNames: formattedStickerNames});
}

function buildPollNotificationPreview(content: MessagePreviewContent, i18n: I18n): string {
	if (content.poll) return i18n._(POLL_NOTIFICATION_BODY_DESCRIPTOR, {question: content.poll.question.text});
	const result = readPollResult(content.embeds);
	return result ? i18n._(POLL_CLOSED_NOTIFICATION_BODY_DESCRIPTOR, {question: result.question}) : '';
}

function buildMessageContentFallbackPreview(content: MessagePreviewContent, i18n: I18n): string {
	return (
		buildPollNotificationPreview(content, i18n) ||
		buildStickerNotificationPreview(content.stickers, i18n) ||
		buildAttachmentNotificationPreview(content.attachments, i18n) ||
		buildEmbedNotificationPreview(content.embeds)
	);
}

function buildSnapshotNotificationPreview(snapshot: MessageSnapshot, options: MarkdownPreviewOptions): string {
	return (
		renderMarkdownPreview(snapshot.content, {
			...options,
			mentionChannels: snapshot.mention_channels ?? options.mentionChannels,
		}) ||
		buildMessageContentFallbackPreview(
			{
				attachments: snapshot.attachments,
				embeds: snapshot.embeds,
				stickers: snapshot.stickers,
			},
			options.i18n,
		) ||
		options.i18n._(FORWARDED_MESSAGE_DESCRIPTOR)
	);
}

export function buildMessageNotificationBody(message: Message, i18n: I18n, spoken = false): string {
	const markdownOptions: MarkdownPreviewOptions = {
		channelId: message.channelId,
		mentionChannels: message.mentionChannels,
		spoken,
		i18n,
	};
	if (!isUserMessageType(message.type)) {
		const systemBody = SystemMessageUtils.stringify(message, i18n);
		if (systemBody) return systemBody;
	} else {
		const userBody = renderMarkdownPreview(message.content, markdownOptions);
		if (userBody) return userBody;
	}
	const contentFallback = buildMessageContentFallbackPreview(
		{
			attachments: message.attachments,
			embeds: message.embeds,
			stickers: message.stickerItems,
			poll: message.poll,
		},
		i18n,
	);
	if (contentFallback) return contentFallback;
	const snapshot = message.messageSnapshots?.[0];
	if (snapshot) {
		return buildSnapshotNotificationPreview(snapshot, markdownOptions);
	}
	return '';
}

export function buildWireMessageNotificationBody(message: WireMessage, i18n: I18n): string {
	const userNames = mentionedUserNames(message.mentions);
	for (const [id, name] of Object.entries(userNames)) {
		userNames[id] = formatNameForStreamerMode(name);
	}
	const markdownOptions: MarkdownPreviewOptions = {
		channelId: message.channel_id,
		mentionChannels: message.mention_channels,
		resolveFromStores: false,
		userNames,
		i18n,
	};
	const userBody = renderMarkdownPreview(message.content, markdownOptions);
	if (userBody) return userBody;
	const contentFallback = buildMessageContentFallbackPreview(
		{
			attachments: message.attachments,
			embeds: message.embeds,
			stickers: message.stickers,
			poll: message.poll,
		},
		i18n,
	);
	if (contentFallback) return contentFallback;
	const snapshot = message.message_snapshots?.[0];
	if (snapshot) {
		return buildSnapshotNotificationPreview(snapshot, markdownOptions);
	}
	return '';
}

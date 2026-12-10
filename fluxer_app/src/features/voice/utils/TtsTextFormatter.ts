// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import UnicodeEmojis from '@app/features/expressions/utils/UnicodeEmojis';
import Guilds from '@app/features/guild/state/Guilds';
import {HIDDEN_SPOILER_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import {formatTimestamp} from '@app/features/messaging/utils/markdown/DateFormatter';
import {parseMarkdownContent} from '@app/features/messaging/utils/markdown/MarkdownParseCache';
import {markdownChildNodes} from '@app/features/messaging/utils/markdown/MarkdownRefs';
import type {EmojiNode, LinkNode, MentionNode, Node} from '@app/features/messaging/utils/markdown/parser/Nodes';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const UNKNOWN_USER_DESCRIPTOR = msg({
	message: 'unknown user',
	comment:
		'TTS substitution token spoken in place of a mention when the user cannot be resolved. Lowercase, mid-sentence.',
});
const UNKNOWN_ROLE_DESCRIPTOR = msg({
	message: 'unknown role',
	comment:
		'TTS substitution token spoken in place of a role mention when the role cannot be resolved. Lowercase, mid-sentence.',
});
const UNKNOWN_CHANNEL_DESCRIPTOR = msg({
	message: 'unknown channel',
	comment:
		'TTS substitution token spoken in place of a channel mention when the channel cannot be resolved. Lowercase, mid-sentence.',
});
const CODE_BLOCK_DESCRIPTOR = msg({
	message: 'code block',
	comment: 'TTS substitution token spoken in place of a fenced code block. Lowercase, mid-sentence.',
});
const EMOJI_DESCRIPTOR = msg({
	message: 'emoji {emojiName}',
	comment:
		'TTS substitution token spoken in place of a custom emoji. {emojiName} is the emoji shortcode without colons. Lowercase, mid-sentence.',
});
const SLASH_DESCRIPTOR = msg({
	message: 'slash {commandName}',
	comment:
		'TTS substitution token spoken in place of a slash-command invocation. {commandName} is the command name without the slash.',
});
const REPLYING_TO_SAID_DESCRIPTOR = msg({
	message: 'Replying to {replyAuthorName}, {authorName} said: {formatted}',
	comment:
		'TTS sentence spoken for a reply message. {replyAuthorName} is the original author, {authorName} is the replier, {formatted} is the speakable message body.',
});
const SAID_DESCRIPTOR = msg({
	message: '{authorName} said: {formatted}',
	comment:
		'TTS sentence spoken for a normal message. {authorName} is the author display name, {formatted} is the speakable message body.',
});
function formatUserMention(userId: string, guildId: string | null, i18n: I18n): string {
	const user = Users.getUser(userId);
	if (!user) {
		return i18n._(UNKNOWN_USER_DESCRIPTOR);
	}
	return NicknameUtils.getNickname(user, guildId ?? null);
}

function formatRoleMention(roleId: string, guildId: string | null, i18n: I18n): string {
	if (!guildId) {
		return i18n._(UNKNOWN_ROLE_DESCRIPTOR);
	}
	const guild = Guilds.getGuild(guildId);
	if (!guild) {
		return i18n._(UNKNOWN_ROLE_DESCRIPTOR);
	}
	const role = guild.roles[roleId];
	return role?.name ?? i18n._(UNKNOWN_ROLE_DESCRIPTOR);
}

function formatChannelMention(channelId: string, i18n: I18n): string {
	const channel = Channels.getChannel(channelId);
	return channel?.name ?? i18n._(UNKNOWN_CHANNEL_DESCRIPTOR);
}

function formatEmojiForTts(node: EmojiNode, i18n: I18n): string {
	if (node.kind.kind === 'Custom') {
		return ` ${i18n._(EMOJI_DESCRIPTOR, {emojiName: node.kind.name})} `;
	}
	const [baseName] = (UnicodeEmojis.getSurrogateName(node.kind.raw) ?? node.kind.name).split('::');
	return ` ${baseName.replaceAll('_', ' ')} `;
}

function formatLinkForTts(node: LinkNode, guildId: string | null, i18n: I18n): string {
	if (node.text) {
		return formatNodeForTts(node.text, guildId, i18n);
	}
	try {
		const url = new URL(node.url);
		return url.protocol === 'http:' || url.protocol === 'https:' ? url.host : node.url;
	} catch {
		return node.url;
	}
}

function formatMentionForTts(node: MentionNode, guildId: string | null, i18n: I18n): string {
	const {kind} = node;
	switch (kind.kind) {
		case 'User':
			return formatUserMention(kind.id, guildId, i18n);
		case 'Role':
			return formatRoleMention(kind.id, guildId, i18n);
		case 'Channel':
			return formatChannelMention(kind.id, i18n);
		case 'Command': {
			const commandName = [kind.name, kind.subcommandGroup, kind.subcommand].filter(Boolean).join(' ');
			return i18n._(SLASH_DESCRIPTOR, {commandName});
		}
		case 'Everyone':
			return '@everyone';
		case 'Here':
			return '@here';
		default:
			return '';
	}
}

function formatNodesForTts(nodes: ReadonlyArray<Node>, guildId: string | null, i18n: I18n): string {
	return nodes.map((node) => formatNodeForTts(node, guildId, i18n)).join('');
}

function formatNodeForTts(node: Node, guildId: string | null, i18n: I18n): string {
	switch (node.type) {
		case 'Text':
			return node.content;
		case 'InlineCode':
			return node.content;
		case 'CodeBlock':
			return ` ${i18n._(CODE_BLOCK_DESCRIPTOR)} `;
		case 'Spoiler':
			return ` ${i18n._(HIDDEN_SPOILER_DESCRIPTOR)} `;
		case 'Mention':
			return formatMentionForTts(node, guildId, i18n);
		case 'Emoji':
			return formatEmojiForTts(node, i18n);
		case 'Timestamp':
			return formatTimestamp(node.timestamp, node.style, i18n);
		case 'Link':
			return formatLinkForTts(node, guildId, i18n);
		case 'List':
			return ` ${node.items.map((item) => formatNodesForTts(item.children, guildId, i18n)).join(' ')} `;
		case 'Table':
		case 'TableRow':
			return ` ${markdownChildNodes(node)
				.map((child) => formatNodeForTts(child, guildId, i18n))
				.join(' ')} `;
		case 'Blockquote':
		case 'Heading':
		case 'Subtext':
		case 'Alert':
			return ` ${formatNodesForTts(node.children, guildId, i18n)} `;
		default:
			return formatNodesForTts(markdownChildNodes(node), guildId, i18n);
	}
}

export function formatContentForTts(content: string, guildId: string | null, i18n: I18n): string {
	const {nodes} = parseMarkdownContent({content, context: MarkdownContext.STANDARD_WITH_JUMBO});
	return formatNodesForTts(nodes, guildId, i18n).replace(/\s+/g, ' ').trim();
}

export function formatMessageForTts(
	content: string,
	authorName: string,
	guildId: string | null,
	i18n: I18n,
	replyAuthorName?: string | null,
): string {
	const formatted = formatContentForTts(content, guildId, i18n);
	if (replyAuthorName) {
		return i18n._(REPLYING_TO_SAID_DESCRIPTOR, {replyAuthorName, authorName, formatted});
	}
	return i18n._(SAID_DESCRIPTOR, {authorName, formatted});
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import Emoji from '@app/features/emoji/state/Emoji';
import Guilds from '@app/features/guild/state/Guilds';
import {analyzeComposerMarkdown, type MarkdownToken} from '@app/features/lexical/composer/markdownSpans';
import type {MentionSegment, TextareaSegmentManager} from '@app/features/messaging/utils/TextareaSegmentManager';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';

interface SegmentConversionResult {
	displayText: string;
	segments: Array<{
		start: number;
		displayText: string;
		actualText: string;
		type: MentionSegment['type'];
		id: string;
	}>;
}

function segmentForToken(
	token: MarkdownToken,
	guildId: string | null | undefined,
): {displayText: string; type: MentionSegment['type']; id: string} | null {
	const {node} = token;
	if (node.type === 'Emoji') {
		if (node.kind.kind !== 'Custom') {
			return null;
		}
		const emoji = Emoji.getEmojiById(node.kind.id);
		return emoji ? {displayText: `:${emoji.name}:`, type: 'emoji', id: node.kind.id} : null;
	}
	if (node.type !== 'Mention') {
		return null;
	}
	switch (node.kind.kind) {
		case 'User': {
			const user = Users.getUser(node.kind.id);
			return user
				? {displayText: `@${NicknameUtils.formatUserTagForStreamerMode(user)}`, type: 'user', id: node.kind.id}
				: null;
		}
		case 'Channel': {
			const channel = Channels.getChannel(node.kind.id);
			return channel?.name ? {displayText: `#${channel.name}`, type: 'channel', id: node.kind.id} : null;
		}
		case 'Role': {
			const role = guildId ? Guilds.getGuildRole(guildId, node.kind.id) : undefined;
			return role ? {displayText: `@${role.name}`, type: 'role', id: node.kind.id} : null;
		}
		default:
			return null;
	}
}

export function convertMarkdownToSegments(
	markdown: string,
	guildId?: string | null,
	parserFlags?: number,
): SegmentConversionResult {
	let displayText = '';
	let cursor = 0;
	const segments: SegmentConversionResult['segments'] = [];
	for (const token of analyzeComposerMarkdown(markdown, parserFlags).tokens) {
		const segment = segmentForToken(token, guildId);
		if (segment == null || token.start < cursor) {
			continue;
		}
		displayText += markdown.slice(cursor, token.start);
		segments.push({
			start: displayText.length,
			displayText: segment.displayText,
			actualText: markdown.slice(token.start, token.end),
			type: segment.type,
			id: segment.id,
		});
		displayText += segment.displayText;
		cursor = token.end;
	}
	displayText += markdown.slice(cursor);
	return {displayText, segments};
}

export function applyMarkdownSegments(
	markdown: string,
	guildId: string | null | undefined,
	segmentManager: TextareaSegmentManager,
): string {
	const {displayText, segments} = convertMarkdownToSegments(markdown, guildId);
	for (const segment of segments) {
		segmentManager.insertSegment(
			displayText.slice(0, segment.start + segment.displayText.length),
			segment.start,
			segment.displayText,
			segment.actualText,
			segment.type,
			segment.id,
		);
	}
	return displayText;
}

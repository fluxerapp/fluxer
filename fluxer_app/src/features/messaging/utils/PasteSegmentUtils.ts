// SPDX-License-Identifier: AGPL-3.0-or-later

import {analyzeComposerMarkdown, type MarkdownToken} from '@app/features/lexical/composer/markdownSpans';
import type {MentionSegment} from '@app/features/messaging/utils/TextareaSegmentManager';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';

interface PastedSegmentInfo {
	displayText: string;
	actualText: string;
	type: MentionSegment['type'];
	id: string;
	start: number;
	end: number;
}

export interface LookupFunctions {
	userById: (id: string) => {
		id: string;
		tag: string;
	} | null;
	channelById: (id: string) => {
		id: string;
		name: string;
	} | null;
	roleById: (id: string) => {
		id: string;
		name: string;
	} | null;
	emojiById: (id: string) => {
		id: string;
		name: string;
		uniqueName: string;
	} | null;
}

function segmentForPastedToken(
	node: MarkdownToken['node'],
	lookups: LookupFunctions,
): {displayText: string; type: MentionSegment['type']; id: string} | null {
	if (node.type === 'Emoji') {
		if (node.kind.kind !== 'Custom') {
			return null;
		}
		const emoji = lookups.emojiById(node.kind.id);
		return emoji ? {displayText: `:${emoji.name}:`, type: 'emoji', id: emoji.id} : null;
	}
	if (node.type !== 'Mention') {
		return null;
	}
	switch (node.kind.kind) {
		case 'User': {
			const user = lookups.userById(node.kind.id);
			return user
				? {displayText: `@${NicknameUtils.formatTagForStreamerMode(user.tag)}`, type: 'user', id: node.kind.id}
				: null;
		}
		case 'Channel': {
			const channel = lookups.channelById(node.kind.id);
			return channel ? {displayText: `#${channel.name}`, type: 'channel', id: node.kind.id} : null;
		}
		case 'Role': {
			const role = lookups.roleById(node.kind.id);
			return role ? {displayText: `@${role.name}`, type: 'role', id: node.kind.id} : null;
		}
		default:
			return null;
	}
}

export function detectPastedSegments(
	pastedText: string,
	pastePosition: number,
	lookups: LookupFunctions,
): Array<PastedSegmentInfo> {
	const segments: Array<PastedSegmentInfo> = [];
	for (const token of analyzeComposerMarkdown(pastedText).tokens) {
		const segment = segmentForPastedToken(token.node, lookups);
		if (segment != null) {
			segments.push({
				...segment,
				actualText: pastedText.slice(token.start, token.end),
				start: pastePosition + token.start,
				end: pastePosition + token.end,
			});
		}
	}
	return segments;
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import {parseMarkdownContent} from '@app/features/messaging/utils/markdown/MarkdownParseCache';
import type {EmojiNode, MentionNode, Node} from '@app/features/messaging/utils/markdown/parser/Nodes';

export interface MarkdownLinkRef {
	url: string;
	escaped: boolean;
	inSpoiler: boolean;
}

interface MarkdownRefs {
	links: Array<MarkdownLinkRef>;
	emojis: Array<EmojiNode['kind']>;
	mentions: Array<MentionNode['kind']>;
}

export function markdownChildNodes(node: Node): ReadonlyArray<Node> {
	switch (node.type) {
		case 'List':
			return node.items.flatMap((item) => item.children);
		case 'Table':
			return [node.header, ...node.rows];
		case 'TableRow':
			return node.cells;
		case 'Link':
			return node.text ? [node.text] : [];
		default:
			return 'children' in node ? node.children : [];
	}
}

function collectRefs(nodes: ReadonlyArray<Node>, inSpoiler: boolean, refs: MarkdownRefs): void {
	for (const node of nodes) {
		if (node.type === 'Link') {
			refs.links.push({url: node.url, escaped: node.escaped, inSpoiler});
		} else if (node.type === 'Emoji') {
			refs.emojis.push(node.kind);
		} else if (node.type === 'Mention') {
			refs.mentions.push(node.kind);
		}
		collectRefs(markdownChildNodes(node), inSpoiler || node.type === 'Spoiler', refs);
	}
}

function collectMarkdownRefs(nodes: ReadonlyArray<Node>): MarkdownRefs {
	const refs: MarkdownRefs = {links: [], emojis: [], mentions: []};
	collectRefs(nodes, false, refs);
	return refs;
}

export function parseMessageMarkdownRefs(content: string | null | undefined): MarkdownRefs {
	if (!content) return {links: [], emojis: [], mentions: []};
	return collectMarkdownRefs(parseMarkdownContent({content, context: MarkdownContext.STANDARD_WITH_JUMBO}).nodes);
}

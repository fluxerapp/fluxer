// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import type {ComposerInsertPayload} from '@app/features/lexical/composer/composerOffsets';
import {analyzeComposerMarkdown, isInsideMarkdownCode} from '@app/features/lexical/composer/markdownSpans';
import {isAutocompleteTriggerAllowed, type TriggerType} from '@app/features/messaging/utils/AutocompleteTriggerPolicy';
import type {Node} from '@app/features/messaging/utils/markdown/parser/Nodes';

type SpecialMentionKind = '@everyone' | '@here';

interface TypedSpecialMention {
	start: number;
	end: number;
	kind: SpecialMentionKind;
}

export function isSpecialMentionKind(value: string): value is SpecialMentionKind {
	return value === '@everyone' || value === '@here';
}

export function createSpecialMentionPayload(kind: SpecialMentionKind): ComposerInsertPayload {
	return {kind: 'mention', mentionType: 'special', id: kind, display: kind, wire: kind};
}

export function areSpecialMentionsAllowed(
	channel: Pick<Channel, 'guildId' | 'isGroupDM'> | null,
	allowSpecialMentions: boolean | undefined,
	allowedTriggers: ReadonlyArray<TriggerType> | undefined,
	canMentionEveryone: boolean,
): boolean {
	if (channel == null || allowSpecialMentions === false || !isAutocompleteTriggerAllowed('mention', allowedTriggers)) {
		return false;
	}
	return channel.guildId == null ? channel.isGroupDM() : canMentionEveryone;
}

export function hasOpenCodeBefore(text: string, index: number): boolean {
	return isInsideMarkdownCode(text.slice(0, index), index, index);
}

function specialMentionKind(node: Node): SpecialMentionKind | null {
	if (node.type !== 'Mention') {
		return null;
	}
	if (node.kind.kind === 'Everyone') {
		return '@everyone';
	}
	return node.kind.kind === 'Here' ? '@here' : null;
}

export function findTypedSpecialMentions(text: string, caret: number | null): Array<TypedSpecialMention> {
	if (!text.includes('@')) {
		return [];
	}
	const mentions: Array<TypedSpecialMention> = [];
	for (const token of analyzeComposerMarkdown(text).tokens) {
		const kind = specialMentionKind(token.node);
		if (
			kind != null &&
			token.end !== caret &&
			text.slice(token.start, token.end) === kind &&
			!isInsideMarkdownCode(text, token.start, token.end)
		) {
			mentions.push({start: token.start, end: token.end, kind});
		}
	}
	return mentions;
}

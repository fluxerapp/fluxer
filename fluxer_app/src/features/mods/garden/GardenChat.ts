// SPDX-License-Identifier: AGPL-3.0-or-later

import i18n from '@app/app/I18n';
import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import {getParserFlagsForContext} from '@app/features/messaging/utils/markdown/MarkdownParserFlags';
import {parseAndRenderToPlaintext} from '@app/features/messaging/utils/markdown/Plaintext';
import CallGarden from '@app/features/mods/garden/CallGarden';
import Relationships from '@app/features/relationship/state/Relationships';
import {MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import type {Message} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';

const MAX_SPOKEN_CHARS = 220;
const SPOKEN_PARSER_FLAGS = getParserFlagsForContext(MarkdownContext.STANDARD_WITH_JUMBO);

type ChatListener = (userId: string, text: string) => void;

const listeners = new Set<ChatListener>();

/** The words of a message as someone would say them, without markup or anything hidden. */
export function toSpokenText(content: string, channelId: string): string {
	const plain = parseAndRenderToPlaintext(content, SPOKEN_PARSER_FLAGS, {
		channelId,
		hideSpoilers: true,
		hiddenSpoilerText: '(spoiler)',
		includeEmojiNames: true,
		i18n,
	});
	const spoken = plain.replace(/\s+/g, ' ').trim();
	const letters = Array.from(spoken);
	return letters.length > MAX_SPOKEN_CHARS ? `${letters.slice(0, MAX_SPOKEN_CHARS).join('').trimEnd()}…` : spoken;
}

export function onGardenChat(listener: ChatListener): () => void {
	listeners.add(listener);
	return () => listeners.delete(listener);
}

/** Lets the gardeners say what is written in the chat of the call. */
export function hearMessage(message: Message): void {
	if (listeners.size === 0 || CallGarden.garden?.channelId !== message.channel_id) return;
	if (message.type !== MessageTypes.DEFAULT && message.type !== MessageTypes.REPLY) return;
	if (Relationships.isBlocked(message.author.id)) return;
	const text = toSpokenText(message.content, message.channel_id);
	if (text) for (const listener of listeners) listener(message.author.id, text);
}

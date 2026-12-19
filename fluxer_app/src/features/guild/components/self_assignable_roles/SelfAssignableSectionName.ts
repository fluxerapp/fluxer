// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import type {Guild} from '@app/features/guild/models/Guild';
import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import {getParserFlagsForContext} from '@app/features/messaging/utils/markdown/MarkdownParserFlags';
import {parseAndRenderToPlaintext} from '@app/features/messaging/utils/markdown/Plaintext';
import {isMarkdownParserReady} from '@app/features/messaging/utils/markdown/parser/MarkdownParserWasm';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const SECTION_HEADING_DESCRIPTOR = msg({
	message: 'Section {sectionNumber}',
	comment:
		'Heading of a self-assignable role section in the editor, and title of its menu, when the section has no text. {sectionNumber} is the 1-based position of the section.',
});
const SECTION_HEADING_NAMED_DESCRIPTOR = msg({
	message: 'Section {sectionNumber}: {sectionName}',
	comment:
		'Heading of a self-assignable role section in the editor, and title of its menu. {sectionNumber} is the 1-based position of the section. {sectionName} is the first line of the section text, shortened, for example "What do you make?".',
});
const SECTION_REFERENCE_DESCRIPTOR = msg({
	message: 'section {sectionNumber}',
	comment:
		'Name of a self-assignable role section without text, used inside other sentences such as "Add roles to section 2". {sectionNumber} is the 1-based position of the section.',
});
const SECTION_REFERENCE_NAMED_DESCRIPTOR = msg({
	message: 'section {sectionNumber} ({sectionName})',
	comment:
		'Name of a self-assignable role section, used inside other sentences such as "Add roles to section 2 (What do you make?)". {sectionNumber} is the 1-based position of the section. {sectionName} is the first line of the section text, shortened.',
});

const MAX_SECTION_NAME_LENGTH = 40;
const MIN_WORD_CUT_LENGTH = 20;
const TRAILING_PUNCTUATION = /[\s.:;,\u2026]+$/u;
const SECTION_TEXT_PARSER_FLAGS = getParserFlagsForContext(MarkdownContext.STANDARD_WITHOUT_JUMBO);

export function getSectionName(i18n: I18n, guild: Guild, content: string): string | null {
	if (content.trim().length === 0 || !isMarkdownParserReady()) return null;
	const text = parseAndRenderToPlaintext(content, SECTION_TEXT_PARSER_FLAGS, {
		channelId: Channels.getGuildChannels(guild.id)[0]?.id,
		preserveMarkdown: false,
		includeEmojiNames: true,
		i18n,
	});
	for (const line of text.split('\n')) {
		const name = shortenSectionName(stripTrailingPunctuation(line.replace(/\s+/g, ' ').trim()));
		if (name.length > 0) return name;
	}
	return null;
}

function stripTrailingPunctuation(text: string): string {
	return text.replace(TRAILING_PUNCTUATION, '').trimEnd();
}

function shortenSectionName(text: string): string {
	const chars = Array.from(text);
	if (chars.length <= MAX_SECTION_NAME_LENGTH) return text;
	const cut = chars.slice(0, MAX_SECTION_NAME_LENGTH - 1).join('');
	const wordEnd = /\s\S*$/.exec(cut);
	const shortened = stripTrailingPunctuation(
		wordEnd != null && wordEnd.index >= MIN_WORD_CUT_LENGTH && !/^\s/.test(chars[MAX_SECTION_NAME_LENGTH - 1])
			? cut.slice(0, wordEnd.index)
			: cut,
	);
	return `${shortened.replace(/[?!]+$/, '').trimEnd()}…`;
}

export function formatSectionHeading(i18n: I18n, sectionNumber: number, sectionName: string | null): string {
	return sectionName == null
		? i18n._(SECTION_HEADING_DESCRIPTOR, {sectionNumber})
		: i18n._(SECTION_HEADING_NAMED_DESCRIPTOR, {sectionNumber, sectionName});
}

export function formatSectionReference(i18n: I18n, sectionNumber: number, sectionName: string | null): string {
	return sectionName == null
		? i18n._(SECTION_REFERENCE_DESCRIPTOR, {sectionNumber})
		: i18n._(SECTION_REFERENCE_NAMED_DESCRIPTOR, {sectionNumber, sectionName});
}

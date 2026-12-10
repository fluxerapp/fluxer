// SPDX-License-Identifier: AGPL-3.0-or-later

import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import {getParserFlagsForContext} from '@app/features/messaging/utils/markdown/MarkdownParserFlags';
import {analyzeMarkdown} from '@app/features/messaging/utils/markdown/parser/MarkdownParserWasm';
import {sanitizeTrackingURL} from '@app/features/messaging/utils/TrackingUrlSanitizer';
import UserSettings from '@app/features/user/state/UserSettings';

const OUTGOING_MESSAGE_PARSER_FLAGS = getParserFlagsForContext(MarkdownContext.STANDARD_WITH_JUMBO);

function sanitizeURLsInContent(content: string): string {
	const edits: Array<{start: number; end: number; source: string}> = [];
	for (const link of analyzeMarkdown(content, OUTGOING_MESSAGE_PARSER_FLAGS).links) {
		if (link.span == null) continue;
		const [start, end] = link.span;
		const source = content.slice(start, end);
		if (!source.includes(link.raw_url)) continue;
		const sanitized = sanitizeTrackingURL(link.raw_url);
		if (sanitized === link.raw_url) continue;
		edits.push({start, end, source: source.split(link.raw_url).join(sanitized)});
	}
	const outermost: typeof edits = [];
	for (const edit of edits.sort((a, b) => a.start - b.start || b.end - a.end)) {
		const previous = outermost[outermost.length - 1];
		if (previous === undefined || edit.start >= previous.end) outermost.push(edit);
	}
	let result = content;
	for (const {start, end, source} of outermost.reverse()) {
		result = result.slice(0, start) + source + result.slice(end);
	}
	return result;
}

export function maybeSanitizeOutgoingMessage(content: string | null | undefined): string {
	if (content == null) return '';
	if (content.length === 0) return content;
	if (!UserSettings.getSanitizeUrls()) return content;
	return sanitizeURLsInContent(content);
}

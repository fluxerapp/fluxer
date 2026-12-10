// SPDX-License-Identifier: AGPL-3.0-or-later

import {type MarkdownLinkRef, parseMessageMarkdownRefs} from '@app/features/messaging/utils/markdown/MarkdownRefs';

export function extractEmbeddableCodeLinkContent(content: string | null): ReadonlyArray<MarkdownLinkRef> {
	return parseMessageMarkdownRefs(content).links.filter((link) => !link.escaped);
}

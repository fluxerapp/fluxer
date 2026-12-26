// SPDX-License-Identifier: AGPL-3.0-or-later

import type {MessageDescriptor} from '@lingui/core';

/**
 * Labels for this fork's own pages. They are English only and stay out of the translation catalogs, so updates from
 * upstream never conflict with them. Lingui treats an array as an already compiled message.
 */
export function plainLabel(text: string): MessageDescriptor {
	return {id: text, message: [text] as unknown as string};
}

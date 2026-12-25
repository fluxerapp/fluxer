// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import type {HelpCenterArticleAnchor, HelpCenterArticleSlug} from '@app/features/app/config/HelpCenterConstants';

export function getURL(slug: HelpCenterArticleSlug, anchor?: HelpCenterArticleAnchor): string | null {
	const url = Routes.helpArticle(slug);
	if (url === null || anchor === undefined) return url;
	return `${url}#${anchor}`;
}

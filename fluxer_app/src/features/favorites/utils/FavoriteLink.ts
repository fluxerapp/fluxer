// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {isApiAttachmentUrl} from '@app/features/messaging/utils/ApiAttachmentUrl';
import {isAttachmentCdnUrl} from '@app/features/messaging/utils/AttachmentCdnUrl';

const FAVORITE_LINK_FRAGMENT = '#favourite';

function isAttachmentUrl(url: string): boolean {
	return isApiAttachmentUrl(url) || isAttachmentCdnUrl(url, RuntimeConfig.getSnapshotOrNull()?.mediaEndpoint ?? '');
}

export function markFavoriteLink(url: string): string {
	return !url.includes('#') && isAttachmentUrl(url) ? `${url}${FAVORITE_LINK_FRAGMENT}` : url;
}

export function favoriteLinkFilename(url: string): string | null {
	if (!url.endsWith(FAVORITE_LINK_FRAGMENT) || !isAttachmentUrl(url)) return null;
	const {pathname, hash} = new URL(url);
	if (hash !== FAVORITE_LINK_FRAGMENT) return null;
	const segment = pathname.slice(pathname.lastIndexOf('/') + 1);
	try {
		return decodeURIComponent(segment);
	} catch {
		return segment;
	}
}

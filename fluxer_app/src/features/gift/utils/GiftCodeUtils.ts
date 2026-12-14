// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import * as CodeLinkUtils from '@app/features/messaging/utils/CodeLinkUtils';
import type {MarkdownLinkRef} from '@app/features/messaging/utils/markdown/MarkdownRefs';
import {OFFICIAL_LINK_ALIASES} from '@fluxer/instance_bootstrap/src/OfficialInstance';

const GIFT_CONFIG: CodeLinkUtils.CodeLinkConfig = {
	path: 'gift',
	get urlBases() {
		if (RuntimeConfig.isSelfHosted()) {
			return [RuntimeConfig.giftUrlBase, ...RuntimeConfig.movedWebAppHosts.map((host) => `${host}/gift`)];
		}
		return [RuntimeConfig.giftUrlBase, ...OFFICIAL_LINK_ALIASES.gift];
	},
};

export function giftLinkBases(): ReadonlyArray<string> {
	return CodeLinkUtils.codeLinkBases(GIFT_CONFIG);
}

export function findGifts(links: ReadonlyArray<MarkdownLinkRef>): Array<string> {
	return CodeLinkUtils.findCodes(links, GIFT_CONFIG);
}

export function findSpoileredGifts(links: ReadonlyArray<MarkdownLinkRef>): Array<CodeLinkUtils.CodeLinkMatch> {
	return CodeLinkUtils.findSpoileredCodeMatches(links, GIFT_CONFIG);
}

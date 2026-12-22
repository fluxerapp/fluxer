// SPDX-License-Identifier: AGPL-3.0-or-later

import {OFFICIAL_HOSTED_MEDIA_BASE_URL} from '@fluxer/instance_bootstrap/src/OfficialInstance';

export function hostedImageUrl(name: string): string {
	return `${OFFICIAL_HOSTED_MEDIA_BASE_URL}/${name}`;
}

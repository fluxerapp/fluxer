// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {seconds} from 'itty-time';

export const SUPPORT_RESOURCES_SENT_TTL_SECONDS = seconds('1 day');

export function supportResourcesSentKey(userId: UserID): string {
	return `support_resources:last_sent:${userId}`;
}

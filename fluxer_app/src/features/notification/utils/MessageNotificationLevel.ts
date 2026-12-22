// SPDX-License-Identifier: AGPL-3.0-or-later

import {MessageNotifications} from '@fluxer/constants/src/NotificationConstants';

interface MessageNotificationLevelInput {
	readonly level: number;
	readonly muted: boolean;
	readonly mentioned: boolean;
}

export function shouldNotifyAtLevel({level, muted, mentioned}: MessageNotificationLevelInput): boolean {
	if (level === MessageNotifications.NO_MESSAGES) return false;
	if (level === MessageNotifications.ALL_MESSAGES && !muted) return true;
	return mentioned;
}

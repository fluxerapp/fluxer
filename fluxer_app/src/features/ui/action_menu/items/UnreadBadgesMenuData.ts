// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	NOTIFICATION_LEVEL_ALL_MESSAGES_DESCRIPTOR,
	NOTIFICATION_LEVEL_NOTHING_DESCRIPTOR,
	NOTIFICATION_LEVEL_ONLY_MENTIONS_DESCRIPTOR,
	UNREAD_BADGES_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import type {MenuSubmenuItemType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {MessageNotifications} from '@fluxer/constants/src/NotificationConstants';
import type {I18n} from '@lingui/core';

export function unreadBadgesSubmenu(
	i18n: I18n,
	currentLevel: number,
	defaultLabel: string,
	onSelect: (level: number | null) => void,
): MenuSubmenuItemType {
	const option = (level: number, label: string) => ({
		label,
		selected: currentLevel === level,
		onSelect: () => onSelect(level === MessageNotifications.INHERIT ? null : level),
	});
	return {
		label: i18n._(UNREAD_BADGES_DESCRIPTOR),
		items: [
			option(MessageNotifications.INHERIT, defaultLabel),
			option(MessageNotifications.ALL_MESSAGES, i18n._(NOTIFICATION_LEVEL_ALL_MESSAGES_DESCRIPTOR)),
			option(MessageNotifications.ONLY_MENTIONS, i18n._(NOTIFICATION_LEVEL_ONLY_MENTIONS_DESCRIPTOR)),
			option(MessageNotifications.NO_MESSAGES, i18n._(NOTIFICATION_LEVEL_NOTHING_DESCRIPTOR)),
		],
	};
}

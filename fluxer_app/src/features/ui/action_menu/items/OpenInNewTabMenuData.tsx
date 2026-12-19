// SPDX-License-Identifier: AGPL-3.0-or-later

import {openInLocationTab} from '@app/features/desktop_tabs/utils/OpenInLocationTab';
import {OpenInNewTabIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import type {MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const OPEN_IN_NEW_TAB_DESCRIPTOR = msg({
	message: 'Open in new tab',
	comment: 'Context menu action that opens the selected channel, DM, person or community in a new desktop tab.',
});

export function openInNewTabMenuGroup(i18n: I18n, route: string | null, onClose: () => void): MenuGroupType | null {
	if (route === null) return null;
	return {
		items: [
			{
				icon: <OpenInNewTabIcon size={20} data-flx="ui.action-menu.items.open-in-new-tab-menu-data.icon" />,
				label: i18n._(OPEN_IN_NEW_TAB_DESCRIPTOR),
				onClick: () => {
					onClose();
					openInLocationTab(route);
				},
			},
		],
	};
}

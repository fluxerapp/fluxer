// SPDX-License-Identifier: AGPL-3.0-or-later

import {refreshAttachmentUrlsInText} from '@app/features/messaging/utils/MessageCopyTextUtils';
import {isApplePlatform as isMacPlatform} from '@app/features/platform/utils/PlatformHelpers';
import {CopyTextIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {SelectedIdAdminPanelMenuItems} from '@app/features/ui/action_menu/items/AdminPanelMenuItems';
import {WebSearchMenuItems} from '@app/features/ui/action_menu/items/WebSearchMenuItems';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import {CTRL_DESCRIPTOR} from '@app/features/ui/keybind_hint/KeybindHint';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback} from 'react';

const COPY_DESCRIPTOR = msg({
	message: 'Copy',
	comment: 'Action label that copies the selected content to the clipboard.',
});

interface SelectedTextMenuItemsProps {
	selectionText: string;
	onClose: () => void;
}

export const SelectedTextMenuItems: React.FC<SelectedTextMenuItemsProps> = observer(({selectionText, onClose}) => {
	const {i18n} = useLingui();
	const copyShortcut = isMacPlatform() ? '⌘C' : `${i18n._(CTRL_DESCRIPTOR)}+C`;
	const handleCopySelection = useCallback(async () => {
		await TextCopyCommands.copy(i18n, await refreshAttachmentUrlsInText(selectionText), true);
		onClose();
	}, [selectionText, onClose, i18n]);
	return (
		<>
			<MenuGroup data-flx="ui.action-menu.items.selected-text-menu-items.menu-group">
				<MenuItem
					icon={<CopyTextIcon size={20} data-flx="ui.action-menu.items.selected-text-menu-items.copy-text-icon" />}
					onClick={handleCopySelection}
					shortcut={copyShortcut}
					data-flx="ui.action-menu.items.selected-text-menu-items.menu-item.copy-selection"
				>
					{i18n._(COPY_DESCRIPTOR)}
				</MenuItem>
			</MenuGroup>
			<WebSearchMenuItems
				selectionText={selectionText}
				onClose={onClose}
				data-flx="ui.action-menu.items.selected-text-menu-items.web-search-menu-items"
			/>
			<SelectedIdAdminPanelMenuItems
				selectionText={selectionText}
				onClose={onClose}
				data-flx="ui.action-menu.items.selected-text-menu-items.selected-id-admin-panel-menu-items"
			/>
		</>
	);
});

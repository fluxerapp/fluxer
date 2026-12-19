// SPDX-License-Identifier: AGPL-3.0-or-later

import {COPY_LINK_DESCRIPTOR, OPEN_LINK_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import AttachmentUrlRefresher from '@app/features/messaging/state/AttachmentUrlRefresher';
import {CopyLinkIcon, OpenLinkIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import {openExternalUrl} from '@app/features/ui/utils/NativeUtils';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback} from 'react';

interface LinkMenuItemsProps {
	url: string;
	onClose: () => void;
	children?: React.ReactNode;
}

export const LinkMenuItems: React.FC<LinkMenuItemsProps> = observer(({url, onClose, children}) => {
	const {i18n} = useLingui();
	const handleOpenLink = useCallback(() => {
		void openExternalUrl(url);
		onClose();
	}, [url, onClose]);
	const handleCopyLink = useCallback(async () => {
		await TextCopyCommands.copy(i18n, await AttachmentUrlRefresher.refresh(url), true);
		onClose();
	}, [url, onClose, i18n]);
	return (
		<MenuGroup data-flx="ui.action-menu.items.link-menu-items.menu-group">
			{children}
			<MenuItem
				icon={<OpenLinkIcon size={20} data-flx="ui.action-menu.items.link-menu-items.open-link-icon" />}
				onClick={handleOpenLink}
				data-flx="ui.action-menu.items.link-menu-items.menu-item.open-link"
			>
				{i18n._(OPEN_LINK_DESCRIPTOR)}
			</MenuItem>
			<MenuItem
				icon={<CopyLinkIcon size={20} data-flx="ui.action-menu.items.link-menu-items.copy-link-icon" />}
				onClick={handleCopyLink}
				data-flx="ui.action-menu.items.link-menu-items.menu-item.copy-link"
			>
				{i18n._(COPY_LINK_DESCRIPTOR)}
			</MenuItem>
		</MenuGroup>
	);
});

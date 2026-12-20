// SPDX-License-Identifier: AGPL-3.0-or-later

import {TabGroupEditModal} from '@app/features/desktop_tabs/components/TabGroupEditModal';
import type {TabGroup} from '@app/features/desktop_tabs/model/TabStripModel';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {CollapseIcon, EditSimpleIcon, ExpandIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {XIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

const EDIT_GROUP_DESCRIPTOR = msg({
	message: 'Edit group',
	comment: 'Desktop tabs. Tab group menu item that opens the dialog to rename the group and change its colour.',
});
const COLLAPSE_GROUP_DESCRIPTOR = msg({
	message: 'Collapse group',
	comment: 'Desktop tabs. Tab group menu item that folds the group so only its name shows.',
});
const EXPAND_GROUP_DESCRIPTOR = msg({
	message: 'Expand group',
	comment: 'Desktop tabs. Tab group menu item that unfolds a collapsed group to show its tabs.',
});
const UNGROUP_DESCRIPTOR = msg({
	message: 'Ungroup',
	comment: 'Desktop tabs. Tab group menu item that removes the group and keeps its tabs open.',
});
const CLOSE_GROUP_DESCRIPTOR = msg({
	message: 'Close group',
	comment: 'Desktop tabs. Tab group menu item that closes every tab in the group.',
});

export function openTabGroupEditor(groupId: string, onClose: () => void): void {
	ModalCommands.pushAfterBottomSheetClose(
		onClose,
		modal(() => <TabGroupEditModal groupId={groupId} data-flx="desktop-tabs.tab-group-context-menu.edit-modal" />),
	);
}

interface TabGroupContextMenuProps {
	readonly group: TabGroup;
	readonly onClose: () => void;
}

export const TabGroupContextMenu = observer(function TabGroupContextMenu({group, onClose}: TabGroupContextMenuProps) {
	const {i18n} = useLingui();
	const run = (action: () => void) => () => {
		action();
		onClose();
	};
	return (
		<>
			<MenuGroup data-flx="desktop-tabs.tab-group-context-menu.group">
				<MenuItem
					icon={<EditSimpleIcon data-flx="desktop-tabs.tab-group-context-menu.edit-icon" />}
					onClick={() => openTabGroupEditor(group.id, onClose)}
					data-flx="desktop-tabs.tab-group-context-menu.edit"
				>
					{i18n._(EDIT_GROUP_DESCRIPTOR)}
				</MenuItem>
				<MenuItem
					icon={
						group.collapsed ? (
							<ExpandIcon data-flx="desktop-tabs.tab-group-context-menu.expand-icon" />
						) : (
							<CollapseIcon data-flx="desktop-tabs.tab-group-context-menu.collapse-icon" />
						)
					}
					onClick={run(() => LocationTabs.toggleGroupCollapsed(group.id))}
					data-flx="desktop-tabs.tab-group-context-menu.toggle-collapse"
				>
					{i18n._(group.collapsed ? EXPAND_GROUP_DESCRIPTOR : COLLAPSE_GROUP_DESCRIPTOR)}
				</MenuItem>
			</MenuGroup>
			<MenuGroup data-flx="desktop-tabs.tab-group-context-menu.group--2">
				<MenuItem
					onClick={run(() => LocationTabs.ungroup(group.id))}
					data-flx="desktop-tabs.tab-group-context-menu.ungroup"
				>
					{i18n._(UNGROUP_DESCRIPTOR)}
				</MenuItem>
				<MenuItem
					icon={<XIcon weight="bold" data-flx="desktop-tabs.tab-group-context-menu.close-icon" />}
					disabled={!LocationTabs.canCloseGroup(group.id)}
					onClick={run(() => LocationTabs.closeGroup(group.id))}
					data-flx="desktop-tabs.tab-group-context-menu.close"
				>
					{i18n._(CLOSE_GROUP_DESCRIPTOR)}
				</MenuItem>
			</MenuGroup>
		</>
	);
});

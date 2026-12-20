// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/desktop_tabs/components/LocationTabStrip.module.css';
import {SplitViewMenu} from '@app/features/desktop_tabs/components/SplitViewMenu';
import colorStyles from '@app/features/desktop_tabs/components/TabGroupColors.module.css';
import {openTabGroupEditor} from '@app/features/desktop_tabs/components/TabGroupContextMenu';
import {UNNAMED_GROUP_DESCRIPTOR} from '@app/features/desktop_tabs/components/TabGroupMessages';
import type {LocationTab} from '@app/features/desktop_tabs/model/TabStripModel';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {SubMenu} from '@app/features/ui/action_menu/ContextMenu';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {
	FolderSimpleMinusIcon,
	FolderSimplePlusIcon,
	PushPinIcon,
	PushPinSlashIcon,
	SquareSplitHorizontalIcon,
	XIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';

const PIN_TAB_DESCRIPTOR = msg({
	message: 'Pin tab',
	comment: 'Desktop tabs. Tab menu item that pins the tab so navigating away opens a new tab instead.',
});
const UNPIN_TAB_DESCRIPTOR = msg({
	message: 'Unpin tab',
	comment: 'Desktop tabs. Tab menu item that unpins a pinned tab.',
});
const CLOSE_TAB_DESCRIPTOR = msg({
	message: 'Close tab',
	comment: 'Desktop tabs. Tab menu item that closes the tab.',
});
const CLOSE_OTHER_TABS_DESCRIPTOR = msg({
	message: 'Close other tabs',
	comment: 'Desktop tabs. Tab menu item that closes every other tab except pinned tabs.',
});
const CLOSE_TABS_TO_THE_RIGHT_DESCRIPTOR = msg({
	message: 'Close tabs to the right',
	comment: 'Desktop tabs. Tab menu item that closes the tabs after this one except pinned tabs.',
});

const OPEN_IN_SPLIT_VIEW_DESCRIPTOR = msg({
	message: 'Open in split view',
	comment:
		'Desktop tabs. Tab menu item that shows this conversation next to the current tab, with the current tab on the left and this one on the right.',
});

const ADD_TO_NEW_GROUP_DESCRIPTOR = msg({
	message: 'Add to new group',
	comment: 'Desktop tabs. Tab menu item that puts the tab in a new tab group.',
});
const ADD_TO_GROUP_DESCRIPTOR = msg({
	message: 'Add to group',
	comment: 'Desktop tabs. Tab menu item that opens a list of existing tab groups to move the tab into.',
});
const REMOVE_FROM_GROUP_DESCRIPTOR = msg({
	message: 'Remove from group',
	comment: 'Desktop tabs. Tab menu item that takes the tab out of its tab group.',
});

interface LocationTabContextMenuProps {
	readonly tab: LocationTab;
	readonly onClose: () => void;
}

export const LocationTabContextMenu = observer(function LocationTabContextMenu({
	tab,
	onClose,
}: LocationTabContextMenuProps) {
	const {i18n} = useLingui();
	const index = LocationTabs.tabs.findIndex((candidate) => candidate.id === tab.id);
	const hasOthers = LocationTabs.tabs.some((candidate) => candidate.id !== tab.id && !candidate.pinned);
	const hasRight = LocationTabs.tabs.some((candidate, candidateIndex) => candidateIndex > index && !candidate.pinned);
	const otherGroups = LocationTabs.groups.filter((group) => group.id !== tab.groupId);
	const activeId = LocationTabs.activeId;
	const split = LocationTabs.pairedSplit;
	const inSplit = split !== null && [split.leftId, split.rightId].includes(tab.id);
	const canOpenInSplit =
		activeId !== null && LocationTabs.shownSplit?.rightId !== tab.id && LocationTabs.canPair(activeId, tab.id);
	const run = (action: () => void) => () => {
		action();
		onClose();
	};
	const addToNewGroup = () => {
		const groupId = LocationTabs.createGroup(tab.id);
		if (groupId === null) onClose();
		else openTabGroupEditor(groupId, onClose);
	};
	return (
		<>
			{canOpenInSplit && (
				<MenuGroup data-flx="desktop-tabs.location-tab-context-menu.split">
					<MenuItem
						icon={
							<SquareSplitHorizontalIcon weight="fill" data-flx="desktop-tabs.location-tab-context-menu.split-icon" />
						}
						onClick={run(() => LocationTabs.openSplit(activeId, tab.id))}
						data-flx="desktop-tabs.location-tab-context-menu.open-in-split"
					>
						{i18n._(OPEN_IN_SPLIT_VIEW_DESCRIPTOR)}
					</MenuItem>
				</MenuGroup>
			)}
			{inSplit && (
				<SplitViewMenu
					tabId={tab.id}
					withClose={false}
					onClose={onClose}
					data-flx="desktop-tabs.location-tab-context-menu.split-view"
				/>
			)}
			<MenuGroup data-flx="desktop-tabs.location-tab-context-menu.groups">
				<MenuItem
					icon={<FolderSimplePlusIcon weight="fill" data-flx="desktop-tabs.location-tab-context-menu.new-group-icon" />}
					onClick={addToNewGroup}
					data-flx="desktop-tabs.location-tab-context-menu.new-group"
				>
					{i18n._(ADD_TO_NEW_GROUP_DESCRIPTOR)}
				</MenuItem>
				{otherGroups.length > 0 && (
					<SubMenu
						label={i18n._(ADD_TO_GROUP_DESCRIPTOR)}
						render={() => (
							<MenuGroup data-flx="desktop-tabs.location-tab-context-menu.add-to-group.list">
								{otherGroups.map((group) => (
									<MenuItem
										key={group.id}
										icon={
											<span
												className={clsx(styles.menuGroupDot, colorStyles.color)}
												data-group-color={group.color}
												data-flx="desktop-tabs.location-tab-context-menu.add-to-group.dot"
											/>
										}
										onClick={run(() => LocationTabs.addToGroup(tab.id, group.id))}
										data-flx="desktop-tabs.location-tab-context-menu.add-to-group.item"
									>
										{group.name === '' ? i18n._(UNNAMED_GROUP_DESCRIPTOR) : group.name}
									</MenuItem>
								))}
							</MenuGroup>
						)}
						data-flx="desktop-tabs.location-tab-context-menu.add-to-group"
					/>
				)}
				{tab.groupId !== null && (
					<MenuItem
						icon={
							<FolderSimpleMinusIcon
								weight="fill"
								data-flx="desktop-tabs.location-tab-context-menu.remove-group-icon"
							/>
						}
						onClick={run(() => LocationTabs.removeFromGroup(tab.id))}
						data-flx="desktop-tabs.location-tab-context-menu.remove-group"
					>
						{i18n._(REMOVE_FROM_GROUP_DESCRIPTOR)}
					</MenuItem>
				)}
			</MenuGroup>
			<MenuGroup data-flx="desktop-tabs.location-tab-context-menu.group">
				<MenuItem
					icon={
						tab.pinned ? (
							<PushPinSlashIcon weight="fill" data-flx="desktop-tabs.location-tab-context-menu.unpin-icon" />
						) : (
							<PushPinIcon weight="fill" data-flx="desktop-tabs.location-tab-context-menu.pin-icon" />
						)
					}
					onClick={run(() => LocationTabs.togglePin(tab.id))}
					data-flx="desktop-tabs.location-tab-context-menu.toggle-pin"
				>
					{i18n._(tab.pinned ? UNPIN_TAB_DESCRIPTOR : PIN_TAB_DESCRIPTOR)}
				</MenuItem>
				<MenuItem
					icon={<XIcon weight="bold" data-flx="desktop-tabs.location-tab-context-menu.close-icon" />}
					disabled={!LocationTabs.canClose(tab.id, {evenIfPinned: true})}
					onClick={run(() => LocationTabs.close(tab.id, {evenIfPinned: true}))}
					data-flx="desktop-tabs.location-tab-context-menu.close"
				>
					{i18n._(CLOSE_TAB_DESCRIPTOR)}
				</MenuItem>
				<MenuItem
					disabled={!hasOthers}
					onClick={run(() => LocationTabs.closeOthers(tab.id))}
					data-flx="desktop-tabs.location-tab-context-menu.close-others"
				>
					{i18n._(CLOSE_OTHER_TABS_DESCRIPTOR)}
				</MenuItem>
				<MenuItem
					disabled={!hasRight}
					onClick={run(() => LocationTabs.closeToRight(tab.id))}
					data-flx="desktop-tabs.location-tab-context-menu.close-right"
				>
					{i18n._(CLOSE_TABS_TO_THE_RIGHT_DESCRIPTOR)}
				</MenuItem>
			</MenuGroup>
		</>
	);
});

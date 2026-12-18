// SPDX-License-Identifier: AGPL-3.0-or-later

import LocationTabs, {type LocationTab} from '@app/features/desktop_tabs/state/LocationTabs';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {PushPinIcon, PushPinSlashIcon, XIcon} from '@phosphor-icons/react';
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
	const run = (action: () => void) => () => {
		action();
		onClose();
	};
	return (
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
	);
});

// SPDX-License-Identifier: AGPL-3.0-or-later

import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ArrowsLeftRightIcon, SquareSplitHorizontalIcon, XIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

const REVERSE_VIEWS_DESCRIPTOR = msg({
	message: 'Reverse views',
	comment: 'Desktop tabs. Menu item that swaps the left and right panes of split view.',
});
const EXIT_SPLIT_VIEW_DESCRIPTOR = msg({
	message: 'Exit split view',
	comment: 'Desktop tabs. Menu item that ends split view and keeps both tabs open.',
});
const CLOSE_TAB_DESCRIPTOR = msg({
	message: 'Close tab',
	comment: 'Desktop tabs. Menu item in the split view pane menu that closes the tab shown in that pane.',
});

interface SplitViewMenuProps {
	readonly tabId: string;
	readonly withClose: boolean;
	readonly onClose: () => void;
}

export const SplitViewMenu = observer(function SplitViewMenu({tabId, withClose, onClose}: SplitViewMenuProps) {
	const {i18n} = useLingui();
	const run = (action: () => void) => () => {
		action();
		onClose();
	};
	return (
		<MenuGroup data-flx="desktop-tabs.split-view-menu.group">
			{LocationTabs.canReverseSplit() && (
				<MenuItem
					icon={<ArrowsLeftRightIcon weight="bold" data-flx="desktop-tabs.split-view-menu.reverse-icon" />}
					onClick={run(LocationTabs.reverseSplit)}
					data-flx="desktop-tabs.split-view-menu.reverse"
				>
					{i18n._(REVERSE_VIEWS_DESCRIPTOR)}
				</MenuItem>
			)}
			<MenuItem
				icon={<SquareSplitHorizontalIcon weight="fill" data-flx="desktop-tabs.split-view-menu.exit-icon" />}
				onClick={run(LocationTabs.exitSplit)}
				data-flx="desktop-tabs.split-view-menu.exit"
			>
				{i18n._(EXIT_SPLIT_VIEW_DESCRIPTOR)}
			</MenuItem>
			{withClose && (
				<MenuItem
					icon={<XIcon weight="bold" data-flx="desktop-tabs.split-view-menu.close-icon" />}
					disabled={!LocationTabs.canClose(tabId, {evenIfPinned: true})}
					onClick={run(() => LocationTabs.close(tabId, {evenIfPinned: true}))}
					data-flx="desktop-tabs.split-view-menu.close"
				>
					{i18n._(CLOSE_TAB_DESCRIPTOR)}
				</MenuItem>
			)}
		</MenuGroup>
	);
});

// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	EXIT_SPLIT_VIEW_DESCRIPTOR,
	REVERSE_VIEWS_DESCRIPTOR,
} from '@app/features/desktop_tabs/components/TabStripMessages';
import {
	closeSplitPaneTab,
	exitLocationSplit,
	reverseLocationSplit,
} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ArrowsLeftRightIcon, SquareSplitHorizontalIcon, XIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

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
					onClick={run(reverseLocationSplit)}
					data-flx="desktop-tabs.split-view-menu.reverse"
				>
					{i18n._(REVERSE_VIEWS_DESCRIPTOR)}
				</MenuItem>
			)}
			<MenuItem
				icon={<SquareSplitHorizontalIcon weight="fill" data-flx="desktop-tabs.split-view-menu.exit-icon" />}
				onClick={run(exitLocationSplit)}
				data-flx="desktop-tabs.split-view-menu.exit"
			>
				{i18n._(EXIT_SPLIT_VIEW_DESCRIPTOR)}
			</MenuItem>
			{withClose && (
				<MenuItem
					icon={<XIcon weight="bold" data-flx="desktop-tabs.split-view-menu.close-icon" />}
					disabled={!LocationTabs.canClose(tabId, {evenIfPinned: true})}
					onClick={run(() => closeSplitPaneTab(tabId))}
					data-flx="desktop-tabs.split-view-menu.close"
				>
					{i18n._(CLOSE_TAB_DESCRIPTOR)}
				</MenuItem>
			)}
		</MenuGroup>
	);
});

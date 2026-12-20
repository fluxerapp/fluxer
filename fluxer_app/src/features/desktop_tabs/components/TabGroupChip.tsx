// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/desktop_tabs/components/LocationTabStrip.module.css';
import colorStyles from '@app/features/desktop_tabs/components/TabGroupColors.module.css';
import {TabGroupContextMenu} from '@app/features/desktop_tabs/components/TabGroupContextMenu';
import {UNNAMED_GROUP_DESCRIPTOR} from '@app/features/desktop_tabs/components/TabGroupMessages';
import {groupStripItemId, locationTabChannelId, type TabGroup} from '@app/features/desktop_tabs/model/TabStripModel';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import ReadStates from '@app/features/read_state/state/ReadStates';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {appZoomPx} from '@app/features/ui/utils/AppZoomUtils';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CaretDownIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const MAX_MENTION_COUNT = 99;

const GROUP_LABEL_DESCRIPTOR = msg({
	message: '{name}, {count, plural, one {# tab} other {# tabs}}',
	comment:
		'Desktop tabs. Accessible name of a tab group in the tab strip. {name} is the group name, or "Unnamed group". {count} is how many tabs the group holds.',
});
const GROUP_WITH_MENTIONS_DESCRIPTOR = msg({
	message: '{label}, {count, plural, one {# mention} other {# mentions}}',
	comment:
		'Desktop tabs. Accessible name of a collapsed tab group whose hidden tabs have unread mentions. {label} is the group name and tab count.',
});
const GROUP_WITH_UNREAD_DESCRIPTOR = msg({
	message: '{label}, unread messages',
	comment:
		'Desktop tabs. Accessible name of a collapsed tab group whose hidden tabs have unread messages. {label} is the group name and tab count.',
});

interface TabGroupChipProps {
	readonly group: TabGroup;
}

export const TabGroupChip = observer(function TabGroupChip({group}: TabGroupChipProps) {
	const {i18n} = useLingui();
	const tabs = LocationTabs.groupTabs(group.id);
	const hiddenChannelIds = group.collapsed
		? tabs.flatMap((tab) => {
				const channelId = tab.id === LocationTabs.activeId ? null : locationTabChannelId(tab.route);
				return channelId === null ? [] : [channelId];
			})
		: [];
	const mentions = hiddenChannelIds.reduce((total, channelId) => total + ReadStates.getMentionCount(channelId), 0);
	const unread = mentions === 0 && hiddenChannelIds.some((channelId) => ReadStates.hasUnread(channelId));
	const label = i18n._(GROUP_LABEL_DESCRIPTOR, {
		name: group.name === '' ? i18n._(UNNAMED_GROUP_DESCRIPTOR) : group.name,
		count: tabs.length,
	});
	let accessibleName = label;
	if (mentions > 0) accessibleName = i18n._(GROUP_WITH_MENTIONS_DESCRIPTOR, {label, count: mentions});
	else if (unread) accessibleName = i18n._(GROUP_WITH_UNREAD_DESCRIPTOR, {label});
	const renderMenu = ({onClose}: {onClose: () => void}) => (
		<TabGroupContextMenu group={group} onClose={onClose} data-flx="desktop-tabs.tab-group-chip.context-menu" />
	);
	const handleKeyDown = (event: React.KeyboardEvent<HTMLButtonElement>) => {
		if ((event.key === 'F10' && event.shiftKey) || event.key === 'ContextMenu') {
			event.preventDefault();
			const rect = event.currentTarget.getBoundingClientRect();
			ContextMenuCommands.openForElement(event.currentTarget, renderMenu, {
				point: {x: rect.left, y: rect.bottom + appZoomPx(4, event.currentTarget.ownerDocument)},
			});
		}
	};
	return (
		<FocusRing offset={-2} data-flx="desktop-tabs.tab-group-chip.focus-ring">
			<button
				type="button"
				tabIndex={-1}
				className={clsx(styles.groupChip, colorStyles.color, group.name === '' && styles.groupChipUnnamed)}
				aria-expanded={!group.collapsed}
				aria-label={accessibleName}
				onClick={() => LocationTabs.toggleGroupCollapsed(group.id)}
				onContextMenu={(event) => ContextMenuCommands.openFromEvent(event, renderMenu)}
				onKeyDown={handleKeyDown}
				data-group-color={group.color}
				data-strip-item={groupStripItemId(group.id)}
				data-strip-draggable=""
				data-collapsed-group={group.collapsed ? group.id : undefined}
				data-tab-group-chip={group.id}
				data-flx="desktop-tabs.tab-group-chip"
			>
				{group.name === '' ? (
					<span className={styles.groupDot} data-flx="desktop-tabs.tab-group-chip.dot" />
				) : (
					<span className={styles.groupName} dir="auto" data-flx="desktop-tabs.tab-group-chip.name">
						{group.name}
					</span>
				)}
				{mentions > 0 && (
					<span className={styles.mentionCount} aria-hidden dir="ltr" data-flx="desktop-tabs.tab-group-chip.mentions">
						{mentions > MAX_MENTION_COUNT ? `${MAX_MENTION_COUNT}+` : mentions}
					</span>
				)}
				{unread && <span className={styles.unreadDot} data-flx="desktop-tabs.tab-group-chip.unread" />}
				<CaretDownIcon
					size={remFromPx(10)}
					weight="bold"
					className={clsx(styles.groupCaret, group.collapsed && styles.groupCaretCollapsed)}
					data-flx="desktop-tabs.tab-group-chip.caret"
				/>
			</button>
		</FocusRing>
	);
});

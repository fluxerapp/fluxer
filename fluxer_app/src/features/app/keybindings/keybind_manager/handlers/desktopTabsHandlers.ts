// SPDX-License-Identifier: AGPL-3.0-or-later

import type {HandlerHost} from '@app/features/app/keybindings/keybind_manager/handlers/types';
import {closeActiveLocationTab, openNewLocationTab} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import {getDesktopTabsBridge, isLocationTabsActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {type KeybindCommand, TAB_SLOT_ACTIONS} from '@app/features/input/state/input_keybind/KeybindCommands';

function moveTabVisually(direction: 'left' | 'right'): void {
	const step = (direction === 'right') === (document.documentElement.dir !== 'rtl') ? 1 : -1;
	const groupId = document.activeElement?.closest<HTMLElement>('[data-tab-group-chip]')?.dataset.tabGroupChip;
	if (groupId !== undefined) {
		LocationTabs.shiftGroup(groupId, step);
		return;
	}
	const focused = document.activeElement?.closest<HTMLElement>('[data-location-tab-id]');
	const id = focused?.dataset.locationTabId ?? LocationTabs.activeId;
	if (id === null || id === undefined) return;
	LocationTabs.shiftTab(id, step);
}

export function registerDesktopTabsKeybindHandlers(host: HandlerHost): void {
	if (getDesktopTabsBridge() === null) return;
	const bindings: Array<[KeybindCommand, () => void]> = [
		['tabs_new', openNewLocationTab],
		['tabs_close', closeActiveLocationTab],
		['tabs_next', () => LocationTabs.cycle(1)],
		['tabs_prev', () => LocationTabs.cycle(-1)],
		[
			'tabs_toggle_pin',
			() => {
				const active = LocationTabs.activeTab;
				if (active !== null) LocationTabs.togglePin(active.id);
			},
		],
		['tabs_move_left', () => moveTabVisually('left')],
		['tabs_move_right', () => moveTabVisually('right')],
		['tabs_toggle_split', LocationTabs.toggleSplit],
		['tabs_toggle_account_bar', () => getDesktopTabsBridge()?.toggleRail()],
		...TAB_SLOT_ACTIONS.map((action, index): [KeybindCommand, () => void] => [
			action,
			() => LocationTabs.goTo(index + 1),
		]),
	];
	for (const [action, run] of bindings) {
		host.register(action, ({type}) => {
			if (type === 'press' && (action === 'tabs_toggle_account_bar' || isLocationTabsActive())) run();
		});
	}
}

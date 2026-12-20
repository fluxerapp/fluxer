// SPDX-License-Identifier: AGPL-3.0-or-later

import type {HandlerHost} from '@app/features/app/keybindings/keybind_manager/handlers/types';
import {closeActiveLocationTab, openNewLocationTab} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import {
	getDesktopTabsBridge,
	isGlobalStripActive,
	isLocationTabsActive,
} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import {sendGlobalTabCommand} from '@app/features/desktop_tabs/state/GlobalTabsClient';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {type KeybindCommand, TAB_SLOT_ACTIONS} from '@app/features/input/state/input_keybind/KeybindCommands';
import type {DesktopTabCommand} from '@fluxer/desktop_ipc/src/DesktopTabsContract';

const GLOBAL_TAB_COMMANDS: ReadonlyMap<KeybindCommand, DesktopTabCommand> = new Map<KeybindCommand, DesktopTabCommand>([
	['tabs_next', {name: 'tabs_next'}],
	['tabs_prev', {name: 'tabs_prev'}],
	['tabs_toggle_pin', {name: 'tabs_toggle_pin'}],
	['tabs_move_left', {name: 'tabs_move_left'}],
	['tabs_move_right', {name: 'tabs_move_right'}],
	['tabs_toggle_split', {name: 'tabs_toggle_split'}],
	...TAB_SLOT_ACTIONS.map((action, index): [KeybindCommand, DesktopTabCommand] => [
		action,
		{name: 'tabs_slot', slot: index + 1},
	]),
]);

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
			if (type !== 'press' || (action !== 'tabs_toggle_account_bar' && !isLocationTabsActive())) return;
			const command = isGlobalStripActive() ? GLOBAL_TAB_COMMANDS.get(action) : undefined;
			if (command === undefined) run();
			else sendGlobalTabCommand(command);
		});
	}
	host.register('tabs_focus_strip', ({type}) => {
		if (type === 'press' && isGlobalStripActive()) sendGlobalTabCommand({name: 'tabs_focus_strip'});
	});
}

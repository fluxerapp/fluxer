// SPDX-License-Identifier: AGPL-3.0-or-later

import type {HandlerHost} from '@app/features/app/keybindings/keybind_manager/handlers/types';
import {closeActiveLocationTab, openNewLocationTab} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import {getDesktopTabsBridge, isDesktopTabsActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {type KeybindCommand, TAB_SLOT_ACTIONS} from '@app/features/input/state/input_keybind/KeybindCommands';

export function registerDesktopTabsKeybindHandlers(host: HandlerHost): void {
	if (!isDesktopTabsActive()) return;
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
		['tabs_toggle_account_bar', () => getDesktopTabsBridge()?.toggleRail()],
		...TAB_SLOT_ACTIONS.map((action, index): [KeybindCommand, () => void] => [
			action,
			() => LocationTabs.goTo(index + 1),
		]),
	];
	for (const [action, run] of bindings) {
		host.register(action, ({type}) => {
			if (type === 'press') run();
		});
	}
}

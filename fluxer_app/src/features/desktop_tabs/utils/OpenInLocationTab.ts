// SPDX-License-Identifier: AGPL-3.0-or-later

import {openRouteInLocationTab} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import {isLocationTabsActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import type React from 'react';

interface PointerIntent {
	readonly button: number;
	readonly metaKey: boolean;
	readonly ctrlKey: boolean;
}

function wantsLocationTab(event: PointerIntent): boolean {
	return event.button === 1 || (event.button === 0 && (event.metaKey || event.ctrlKey));
}

export function openInLocationTabFromEvent(
	event: React.MouseEvent | MouseEvent,
	route: string | null | undefined,
): boolean {
	if (route == null || !isLocationTabsActive() || !wantsLocationTab(event)) return false;
	event.preventDefault();
	event.stopPropagation();
	openRouteInLocationTab(route, {background: true});
	return true;
}

export function openInLocationTab(route: string): void {
	if (!isLocationTabsActive()) return;
	openRouteInLocationTab(route, {background: true});
}

interface LocationTabLinkProps {
	readonly onClickCapture?: (event: React.MouseEvent) => void;
	readonly onAuxClickCapture?: (event: React.MouseEvent) => void;
	readonly onMouseDownCapture?: (event: React.MouseEvent) => void;
}

export function locationTabLinkProps(route: string | null | undefined): LocationTabLinkProps {
	if (route == null || !isLocationTabsActive()) return {};
	const open = (event: React.MouseEvent) => {
		openInLocationTabFromEvent(event, route);
	};
	return {
		onClickCapture: open,
		onAuxClickCapture: open,
		onMouseDownCapture: (event) => {
			if (event.button === 1) event.preventDefault();
		},
	};
}

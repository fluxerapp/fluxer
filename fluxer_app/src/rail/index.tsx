// SPDX-License-Identifier: AGPL-3.0-or-later

import '@fluxer/fonts/css/fluxer-sans.css';
import '@fluxer/fonts/css/variables.css';
import '@app/app/font-fallback.css';
import '@app/features/ui/focus_ring/FocusRingReset.css';
import {RailApp} from '@app/rail/RailApp';
import type {DesktopRailAPI} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {createRoot} from 'react-dom/client';

const api = (window as unknown as {fluxerRail?: DesktopRailAPI}).fluxerRail;
const mount = document.getElementById('rail-root');

if (api !== undefined && mount !== null) {
	createRoot(mount).render(<RailApp api={api} data-flx="rail.rail-app" />);
}

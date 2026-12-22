// SPDX-License-Identifier: AGPL-3.0-or-later

import '@fluxer/fonts/css/fluxer-sans.css';
import '@fluxer/fonts/css/variables.css';
import '@app/app/font-fallback.css';
import '@app/features/ui/focus_ring/FocusRingReset.css';
import {OverlayApp} from '@app/shell_overlay/OverlayApp';
import type {DesktopOverlayAPI} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {createRoot} from 'react-dom/client';

const api = (window as unknown as {fluxerOverlay?: DesktopOverlayAPI}).fluxerOverlay;
const mount = document.getElementById('overlay-root');

if (api !== undefined && mount !== null) {
	createRoot(mount).render(<OverlayApp api={api} data-flx="shell-overlay.overlay-app" />);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import '@fluxer/fonts/css/fluxer-sans.css';
import '@fluxer/fonts/css/variables.css';
import '@app/app/font-fallback.css';
import '@app/features/ui/focus_ring/FocusRingReset.css';
import {StripApp} from '@app/tabstrip/StripApp';
import {StripStore} from '@app/tabstrip/StripStore';
import type {DesktopStripAPI} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {createRoot} from 'react-dom/client';

const api = (window as unknown as {fluxerStrip?: DesktopStripAPI}).fluxerStrip;
const mount = document.getElementById('strip-root');

if (api !== undefined && mount !== null) {
	const store = new StripStore(api);
	store.start();
	createRoot(mount).render(<StripApp store={store} api={api} data-flx="tabstrip.strip-app" />);
}

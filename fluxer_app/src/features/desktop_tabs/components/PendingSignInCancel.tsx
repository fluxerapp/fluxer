// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/desktop_tabs/components/PendingSignInCancel.module.css';
import {
	desktopTabsLayout,
	getDesktopTabsBridge,
	getDesktopTabsMode,
} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

const CANCEL_SIGN_IN_DESCRIPTOR = msg({
	message: 'Cancel sign-in',
	comment:
		'Desktop tabs. Button in the window title bar while adding another account. Closes the sign-in screen and goes back to the account that was open before.',
});

export function showsPendingSignInCancel(): boolean {
	const mode = getDesktopTabsMode();
	return mode.enabled && mode.binding.state === 'pending' && desktopTabsLayout.hasAccountsMenu;
}

export const PendingSignInCancel = observer(function PendingSignInCancel() {
	const {i18n} = useLingui();
	if (!showsPendingSignInCancel()) return null;
	return (
		<FocusRing offset={-2} data-flx="desktop-tabs.pending-sign-in-cancel.focus-ring">
			<button
				type="button"
				className={styles.button}
				onClick={() => getDesktopTabsBridge()?.cancelSignIn()}
				data-flx="desktop-tabs.pending-sign-in-cancel.button"
			>
				{i18n._(CANCEL_SIGN_IN_DESCRIPTOR)}
			</button>
		</FocusRing>
	);
});

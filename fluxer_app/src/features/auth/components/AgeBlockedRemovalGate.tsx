// SPDX-License-Identifier: AGPL-3.0-or-later

import {AgeBlockedNotice} from '@app/features/auth/components/AgeBlockedNotice';
import {isAgeBlocked, takeAgeBlockedAccountRemoved} from '@app/features/auth/state/AccountEntryStorage';
import {type ReactNode, useState} from 'react';

export function AgeBlockedRemovalGate({children}: {children: ReactNode}) {
	const [accountRemoved, setAccountRemoved] = useState(() => isAgeBlocked() && takeAgeBlockedAccountRemoved());
	if (!accountRemoved) {
		return children;
	}
	return (
		<AgeBlockedNotice
			accountDeleted
			onSignIn={() => setAccountRemoved(false)}
			data-flx="auth.age-blocked-removal-gate.notice"
		/>
	);
}

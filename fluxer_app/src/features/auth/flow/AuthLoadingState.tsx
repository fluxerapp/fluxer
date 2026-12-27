// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import type {JSX} from 'react';

const LOADING_DESCRIPTOR = msg({
	message: 'Loading…',
	comment: 'Accessible label for the animated loader shown while an auth screen loads.',
});

export function AuthLoadingCubes(): JSX.Element {
	const {i18n} = useLingui();
	return (
		<div
			className="fluxer-boot-cubes"
			role="status"
			aria-label={i18n._(LOADING_DESCRIPTOR)}
			data-flx="auth.flow.auth-loading-state.cubes"
		/>
	);
}

export function AuthLoadingState(): JSX.Element {
	return (
		<div className={styles.loadingContainer} aria-busy="true" data-flx="auth.flow.auth-loading-state.loading-container">
			<AuthLoadingCubes data-flx="auth.flow.auth-loading-state.auth-loading-cubes" />
		</div>
	);
}

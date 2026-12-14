// SPDX-License-Identifier: AGPL-3.0-or-later

import {getActiveInstanceProductName} from '@app/features/app/state/ActiveInstanceProductName';
import styles from '@app/features/auth/flow/AuthPageStyles.module.css';
import type {LoadableErrorProps} from '@app/features/platform/components/loadable/LoadableComponent';
import {CrashScreen} from '@app/features/platform/crash_reports/CrashScreen';
import {Button} from '@app/features/ui/button/Button';
import {ph} from '@lingui/core/macro';
import {Trans} from '@lingui/react/macro';
import type React from 'react';

interface AuthRouteLoadErrorProps extends LoadableErrorProps {
	showCrashReport?: boolean;
}

export function AuthRouteLoadError({retry, showCrashReport = false}: AuthRouteLoadErrorProps): React.JSX.Element {
	if (showCrashReport) {
		return (
			<CrashScreen
				inline
				title={<Trans comment="Title shown in place of a sign-in step that crashed.">Sign-in didn't load</Trans>}
				bodyWithReport={
					<Trans comment="Crash screen text when a crash report can be sent.">
						Reloading usually fixes it. Sending a report helps us find the cause.
					</Trans>
				}
				body={
					<Trans comment="Text shown in place of a sign-in step that crashed when no crash report can be sent.">
						Something went wrong while loading this step. Reloading usually fixes it.
					</Trans>
				}
				reloadLabel={<Trans comment="Button on the crash screen that reloads the app.">Reload</Trans>}
				onReload={retry}
				data-flx="auth.flow.auth-route-load-error.crash-screen"
			/>
		);
	}
	return (
		<div className={styles.errorContainer} data-flx="auth.flow.auth-route-load-error.container">
			<div className={styles.errorTitle} data-flx="auth.flow.auth-route-load-error.title">
				<Trans>Could not load this page</Trans>
			</div>
			<div className={styles.errorText} data-flx="auth.flow.auth-route-load-error.text">
				<Trans>
					Try again, or refresh {ph({productName: getActiveInstanceProductName()})} if the problem continues.
				</Trans>
			</div>
			<div className={styles.disabledActions} data-flx="auth.flow.auth-route-load-error.actions">
				<Button onClick={retry} fitContainer data-flx="auth.flow.auth-route-load-error.retry">
					<Trans>Try again</Trans>
				</Button>
			</div>
		</div>
	);
}

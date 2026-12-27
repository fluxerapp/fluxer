// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import {AuthInstanceSelectorControl} from '@app/features/auth/flow/AuthInstanceSelectorControl';
import {AuthStep} from '@app/features/auth/flow/AuthStep';
import styles from '@app/features/auth/flow/auth_login_core/AuthLoginInstanceStep.module.css';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import type {ReactNode} from 'react';

export function shouldRenderInstanceStep(): boolean {
	return hasDesktopAppStore();
}

function hasDesktopAppStore(): boolean {
	return getElectronAPI()?.capabilities?.appStore === true;
}

interface AuthLoginInstanceStepProps {
	readonly showTitle: boolean;
	readonly title: ReactNode;
	readonly initialInstanceUrl: string | null;
	readonly onContinue: (snapshot: RuntimeConfigSnapshot) => void;
	readonly onBackActionChange: ((action: (() => void) | null) => void) | null;
	readonly suppressInlineBackButton: boolean;
}

export function AuthLoginInstanceStep({
	showTitle,
	title,
	initialInstanceUrl,
	onContinue,
	onBackActionChange,
	suppressInlineBackButton,
}: AuthLoginInstanceStepProps) {
	return (
		<AuthStep title={title} showTitle={showTitle} data-flx="auth.flow.auth-login-core.auth-login-instance-step">
			<AuthInstanceSelectorControl
				className={styles.instanceSection}
				initialInstanceUrl={initialInstanceUrl}
				onInstanceDiscovered={onContinue}
				onBackActionChange={onBackActionChange}
				suppressInlineBackButton={suppressInlineBackButton}
				data-flx="auth.flow.auth-login-core.auth-login-instance-step.instance-section"
			/>
		</AuthStep>
	);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import RuntimeConfig, {type InstanceSsoConfig} from '@app/features/app/state/RuntimeConfig';
import {SIGN_IN_WITH_BROWSER_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import styles from '@app/features/auth/components/pages/LoginPage.module.css';
import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import {AuthActions, AuthStep} from '@app/features/auth/flow/AuthStep';
import {AuthLoginBrowserStep} from '@app/features/auth/flow/auth_login_core/AuthLoginBrowserStep';
import {readRegistrationUrlCode} from '@app/features/auth/flow/RegisterFormFields';
import {markSsoAutoStartSpent} from '@app/features/auth/flow/SsoAutoStart';
import {type StepTitleChangeHandler, useReportStepTitle} from '@app/features/auth/flow/useReportStepTitle';
import {getAuthErrorMessage} from '@app/features/auth/hooks/useAuthForm';
import {type LoginSuccessPayload, startSsoLogin} from '@app/features/auth/state/AuthFlow';
import {isolateBidi} from '@app/features/i18n/utils/BidiIsolate';
import {useLocation} from '@app/features/platform/components/router/RouterReact';
import {Button} from '@app/features/ui/button/Button';
import {useTextOverflow} from '@app/features/ui/hooks/useTextOverflow';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {isDesktop, navigateToExternalURL} from '@app/features/ui/utils/NativeUtils';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useCallback, useRef, useState} from 'react';

const ORGANIZATION_SSO_PROVIDER_DESCRIPTOR = msg({
	message: 'Your organization manages sign-in on this server.',
	comment:
		'Text under the heading of the single sign-on step, shown when sign-in goes through the configured SSO provider.',
});
const SIGN_IN_WITH_PROVIDER_DESCRIPTOR = msg({
	message: 'Sign in with {providerName}',
	comment:
		"Heading of the single sign-on step. providerName is the name of the organisation's sign-in provider, shown as typed by the admin, never translated.",
});
const CONTINUE_WITH_SSO_DESCRIPTOR = msg({
	message: 'Continue with SSO',
	comment: 'Button label that starts single sign-on.',
});
const CONTINUE_WITH_PROVIDER_DESCRIPTOR = msg({
	message: 'Continue with {providerName}',
	comment:
		"Button label that starts single sign-on. providerName is the name of the organisation's sign-in provider, shown as typed by the admin, never translated.",
});
const SINGLE_SIGN_ON_TITLE_DESCRIPTOR = msg({
	message: 'Single sign-on',
	comment: 'Heading of the single sign-on panel when the admin has not given the sign-in provider a name.',
});
const SSO_PROVIDER_UNAVAILABLE_DESCRIPTOR = msg({
	message: 'Your sign-in provider is unavailable. Try again later.',
	comment:
		'Explanation shown in place of the single sign-on description when the instance requires single sign-on but cannot connect to its sign-in provider right now.',
});
const SSO_NOT_CONFIGURED_DESCRIPTOR = msg({
	message: 'This server has not finished setting up single sign-on. Ask an administrator to turn it on.',
	comment: 'Explanation shown in place of the single sign-on description when the instance offers no SSO provider.',
});

interface SsoButtonLabelProps {
	readonly ssoConfig: InstanceSsoConfig | null;
	readonly 'data-flx': string;
}

function resolveSsoButtonLabel(ssoConfig: InstanceSsoConfig | null, i18n: I18n): string | null {
	if (ssoConfig?.button_label != null) {
		return ssoConfig.button_label;
	}
	if (ssoConfig?.display_name != null) {
		return i18n._(CONTINUE_WITH_PROVIDER_DESCRIPTOR, {providerName: isolateBidi(ssoConfig.display_name)});
	}
	return null;
}

export function SsoButtonLabel({ssoConfig, 'data-flx': dataFlx}: SsoButtonLabelProps) {
	const {i18n} = useLingui();
	const label = resolveSsoButtonLabel(ssoConfig, i18n);
	const labelRef = useRef<HTMLElement>(null);
	const isLabelOverflowing = useTextOverflow(labelRef, {content: label, checkVertical: true});
	return (
		<Tooltip text={isLabelOverflowing && label ? label : ''} data-flx={`${dataFlx}.tooltip`}>
			<bdi ref={labelRef} className={styles.ssoButtonLabel} data-flx={dataFlx}>
				{label ?? i18n._(CONTINUE_WITH_SSO_DESCRIPTOR)}
			</bdi>
		</Tooltip>
	);
}

export function isInstanceSsoAvailable(ssoConfig: InstanceSsoConfig | null): boolean {
	return ssoConfig?.enabled === true;
}

function resolveSsoSubtitle(ssoConfig: InstanceSsoConfig | null): MessageDescriptor {
	if (isInstanceSsoAvailable(ssoConfig)) return ORGANIZATION_SSO_PROVIDER_DESCRIPTOR;
	return isSsoLoginEnforced(ssoConfig) ? SSO_PROVIDER_UNAVAILABLE_DESCRIPTOR : SSO_NOT_CONFIGURED_DESCRIPTOR;
}

export function resolveAuthPanelSso(runtimeSnapshot: RuntimeConfigSnapshot): InstanceSsoConfig | null {
	return runtimeSnapshot.sso ?? null;
}

interface AuthSsoPanelProps {
	redirectPath?: string;
	runtimeSnapshot?: RuntimeConfigSnapshot;
	showTitle?: boolean;
	dataFlx?: string;
	onStart?: () => void;
	onBrowserLoginSuccess?: (payload: LoginSuccessPayload) => Promise<void> | void;
	onStepTitleChange?: StepTitleChangeHandler | null;
}

export const AuthSsoPanel = observer(function AuthSsoPanel({
	redirectPath,
	runtimeSnapshot,
	showTitle: showTitleProp = true,
	dataFlx = 'auth.flow.auth-sso-panel',
	onStart,
	onBrowserLoginSuccess,
	onStepTitleChange = null,
}: AuthSsoPanelProps) {
	const {i18n} = useLingui();
	const location = useLocation();
	const panelSnapshot = runtimeSnapshot ?? RuntimeConfig.getSnapshot();
	const ssoConfig = resolveAuthPanelSso(panelSnapshot);
	const isAvailable = isInstanceSsoAvailable(ssoConfig);
	const ssoDisplayName =
		ssoConfig?.display_name == null
			? i18n._(SINGLE_SIGN_ON_TITLE_DESCRIPTOR)
			: i18n._(SIGN_IN_WITH_PROVIDER_DESCRIPTOR, {providerName: isolateBidi(ssoConfig.display_name)});
	const [error, setError] = useState<string | null>(null);
	const [isStartingSso, setIsStartingSso] = useState(false);
	const [showBrowserHandoff, setShowBrowserHandoff] = useState(false);
	const showTitle = showTitleProp && onStepTitleChange == null;
	useReportStepTitle(onStepTitleChange, showBrowserHandoff ? i18n._(SIGN_IN_WITH_BROWSER_DESCRIPTOR) : ssoDisplayName);
	const handleStartSso = useCallback(async () => {
		if (!isAvailable) return;
		if (onStart != null) {
			onStart();
			return;
		}
		if (isDesktop()) {
			setError(null);
			setShowBrowserHandoff(true);
			return;
		}
		try {
			setError(null);
			setIsStartingSso(true);
			markSsoAutoStartSpent();
			const {authorizationUrl} = await startSsoLogin({
				redirectTo: redirectPath,
				registrationUrlCode: readRegistrationUrlCode(new URLSearchParams(location.search)),
				runtimeSnapshot: panelSnapshot,
			});
			await navigateToExternalURL(authorizationUrl);
		} catch (err) {
			setError(getAuthErrorMessage(err, i18n));
		} finally {
			setIsStartingSso(false);
		}
	}, [isAvailable, onStart, redirectPath, location.search, panelSnapshot, i18n]);
	const handleBackFromBrowserHandoff = useCallback(() => {
		setShowBrowserHandoff(false);
	}, []);
	const handleBrowserLoginSuccess = useCallback(
		async (payload: LoginSuccessPayload) => {
			if (onBrowserLoginSuccess != null) {
				await onBrowserLoginSuccess(payload);
				return;
			}
			await AuthenticationCommands.completeLogin({...payload, runtimeSnapshot: panelSnapshot}, {redirectPath});
		},
		[onBrowserLoginSuccess, panelSnapshot, redirectPath],
	);
	if (showBrowserHandoff) {
		return (
			<AuthLoginBrowserStep
				showTitle={showTitle}
				title={i18n._(SIGN_IN_WITH_BROWSER_DESCRIPTOR)}
				runtimeSnapshot={panelSnapshot}
				onBack={handleBackFromBrowserHandoff}
				onChangeInstance={null}
				onSuccess={handleBrowserLoginSuccess}
				startSso
				data-flx={`${dataFlx}.browser-step`}
			/>
		);
	}
	return (
		<AuthStep
			title={ssoDisplayName}
			showTitle={showTitle}
			subtitle={i18n._(resolveSsoSubtitle(ssoConfig))}
			data-flx={dataFlx}
		>
			<AuthFormStatus message={error} data-flx={`${dataFlx}.login-notice`} />
			<AuthActions
				primary={
					<Button
						onClick={handleStartSso}
						submitting={isStartingSso}
						type="button"
						disabled={!isAvailable || isStartingSso}
						data-flx={`${dataFlx}.button.start-sso`}
					>
						<SsoButtonLabel ssoConfig={ssoConfig} data-flx={`${dataFlx}.sso-button-label`} />
					</Button>
				}
				data-flx={`${dataFlx}.actions`}
			/>
		</AuthStep>
	);
});

export function isSsoLoginEnforced(ssoConfig: InstanceSsoConfig | null): boolean {
	return ssoConfig?.enforced === true;
}

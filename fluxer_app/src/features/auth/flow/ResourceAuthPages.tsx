// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import {usesUsernameSignIn} from '@app/features/app/utils/AccountIdentityFeatures';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {AuthLoadingState} from '@app/features/auth/flow/AuthLoadingState';
import {AuthLoginLayout} from '@app/features/auth/flow/AuthLoginLayout';
import {AuthLoginStepCarousel} from '@app/features/auth/flow/AuthLoginStepCarousel';
import {AuthRegisterFormCore} from '@app/features/auth/flow/AuthRegisterFormCore';
import {AuthResourceMissingStep} from '@app/features/auth/flow/AuthResourceMissingStep';
import {AuthRouterLink} from '@app/features/auth/flow/AuthRouterLink';
import {AuthRuntimeTargetGate} from '@app/features/auth/flow/AuthRuntimeTargetGate';
import {AuthSsoPanel, isSsoLoginEnforced, resolveAuthPanelSso} from '@app/features/auth/flow/AuthSsoPanel';
import {type AuthStepIdentity, authStepStyles} from '@app/features/auth/flow/AuthStep';
import {isHandoffRequest} from '@app/features/auth/flow/auth_login_core/useDesktopHandoffFlow';
import {linkRegisterFields, readRegistrationUrlCode} from '@app/features/auth/flow/RegisterFormFields';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {useAuthRuntimeTarget} from '@app/features/auth/state/AuthRuntimeTarget';
import {safeRedirectTarget} from '@app/features/auth/utils/SafeRedirect';
import {BACK_TO_SIGN_IN_DESCRIPTOR, REGISTER_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {useLocation} from '@app/features/platform/components/router/RouterReact';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type {ReactNode} from 'react';
import {useCallback, useMemo} from 'react';

export type ResourceAuthMode = 'login' | 'register';
interface ResourceAuthState<T> {
	loading: boolean;
	error: boolean;
	resource: T | null;
}
export interface ResourceAuthPageConfig<T> {
	kind: 'gift' | 'theme';
	dataFlxPrefix: (mode: ResourceAuthMode) => string;
	useResource: (id: string, snapshot: RuntimeConfigSnapshot) => ResourceAuthState<T>;
	identity: (i18n: I18n, resource: T) => AuthStepIdentity;
	renderBlockingState?: (resource: T, identity: AuthStepIdentity, prefix: string) => ReactNode;
	documentTitle: (i18n: I18n) => string;
	errorTitle: (i18n: I18n) => ReactNode;
	errorText: ReactNode;
	registerPath: (id: string) => string;
	loginPath: (id: string, safeRedirect: string | null) => string;
	redirectPath: (id: string, safeRedirect: string | null) => string;
	fallbackRedirectPath: (id: string) => string;
	registerRedirectPath: (id: string, safeRedirect: string | null) => string;
	onComplete: (id: string, i18n: I18n, snapshot: RuntimeConfigSnapshot) => void | Promise<void>;
	submitLabel: ReactNode;
	extraContent?: ReactNode;
}
interface ResourceAuthProps<T> {
	id: string;
	config: ResourceAuthPageConfig<T>;
}
interface ResourceAuthContentProps<T> extends ResourceAuthProps<T> {
	mode: ResourceAuthMode;
	runtimeSnapshot: RuntimeConfigSnapshot;
}

const ResourceAuthContent = observer(function ResourceAuthContent<T>({
	id,
	config,
	mode,
	runtimeSnapshot,
}: ResourceAuthContentProps<T>) {
	const {i18n} = useLingui();
	const runtimeTarget = useAuthRuntimeTarget();
	const location = useLocation();
	const params = useMemo(() => new URLSearchParams(location.search), [location.search]);
	const safeRedirect = safeRedirectTarget(params.get('redirect_to'));
	const state = config.useResource(id, runtimeSnapshot);
	useFluxerDocumentTitle(config.documentTitle(i18n));
	useAuthPresentation({variant: AuthCardVariant.STANDARD, enabled: mode === 'register'});
	const onLoginComplete = useCallback(async () => {
		const completion = config.onComplete(id, i18n, runtimeSnapshot);
		if (completion) await completion;
		runtimeTarget.reset();
	}, [id, config, i18n, runtimeSnapshot, runtimeTarget]);
	const onRegisterComplete = useCallback(
		async (response: AuthenticationCommands.TokenResponse) => {
			const userData = AuthenticationCommands.authResponseUserToUserData(response.user);
			await AuthenticationCommands.completeLogin({
				token: response.token,
				userId: response.user_id,
				runtimeSnapshot,
				...(userData ? {userData} : {}),
			});
			await config.onComplete(id, i18n, runtimeSnapshot);
		},
		[id, config, i18n, runtimeSnapshot],
	);
	const prefix = config.dataFlxPrefix(mode);
	const contentPrefix = mode === 'login' ? `${prefix}.${config.kind}-login-page-container` : prefix;
	if (state.loading) return <AuthLoadingState data-flx={`${contentPrefix}.auth-loading-state`} />;
	if (state.error || !state.resource)
		return (
			<AuthResourceMissingStep
				title={config.errorTitle(i18n)}
				text={config.errorText}
				data-flx={`${contentPrefix}.missing`}
			/>
		);
	const identity = config.identity(i18n, state.resource);
	const blocking = config.renderBlockingState?.(state.resource, identity, contentPrefix);
	if (blocking) return blocking;
	if (mode === 'login')
		return (
			<AuthLoginStepCarousel
				ariaLabel={config.documentTitle(i18n)}
				mfaFallbackRedirectPath={config.fallbackRedirectPath(id)}
				onLoginComplete={onLoginComplete}
				carouselDataFlx={`${prefix}.container-carousel`}
				mfaStepDataFlx={`${contentPrefix}.desktop-handoff-mfa-step`}
				data-flx="auth.flow.resource-auth-pages.resource-auth-content.auth-login-step-carousel"
			>
				<AuthLoginLayout
					redirectPath={config.redirectPath(id, safeRedirect)}
					inviteCode={null}
					desktopHandoff={isHandoffRequest(params)}
					excludeCurrentUser={false}
					identity={identity}
					forgotPasswordAction={null}
					showTitle={false}
					title={null}
					onBackActionChange={null}
					completeLoginRedirectPath={Routes.ME}
					startWithAddAccount={false}
					runtimeTarget={runtimeTarget}
					ssoRedirectPath={null}
					suppressInlineBackButtons={false}
					initialIdentifier={null}
					registerLink={
						<AuthRouterLink
							to={config.registerPath(id)}
							search={safeRedirect == null ? undefined : {redirect_to: safeRedirect}}
							data-flx={`${prefix}.auth-router-link`}
						>
							{i18n._(REGISTER_DESCRIPTOR)}
						</AuthRouterLink>
					}
					onLoginComplete={onLoginComplete}
					data-flx={`${prefix}.auth-login-layout`}
				/>
			</AuthLoginStepCarousel>
		);
	const runtimeSso = resolveAuthPanelSso(runtimeSnapshot);
	if (isSsoLoginEnforced(runtimeSso))
		return (
			<AuthSsoPanel
				redirectPath={config.redirectPath(id, safeRedirect)}
				runtimeSnapshot={runtimeSnapshot}
				dataFlx={`${prefix}.sso-panel`}
				data-flx={`${prefix}.auth-sso-panel`}
			/>
		);
	return (
		<AuthRegisterFormCore
			fields={linkRegisterFields(runtimeSnapshot, readRegistrationUrlCode(params))}
			submitLabel={config.submitLabel}
			redirectPath={config.registerRedirectPath(id, safeRedirect)}
			offerRecoveryKit={usesUsernameSignIn(runtimeSnapshot.features)}
			onRegister={onRegisterComplete}
			runtimeSnapshot={runtimeSnapshot}
			onAuthenticated={runtimeTarget.reset}
			extraContent={config.extraContent}
			stepped
			identity={identity}
			firstStepSecondaryAction={
				<AuthRouterLink
					to={config.loginPath(id, safeRedirect)}
					className={authStepStyles.textButton}
					data-flx={`${prefix}.sign-in-instead`}
				>
					{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
				</AuthRouterLink>
			}
			data-flx={`${prefix}.auth-register-form-core`}
		/>
	);
});
function ResourceAuthPage<T>({id, config, mode}: ResourceAuthProps<T> & {mode: ResourceAuthMode}) {
	return (
		<AuthRuntimeTargetGate data-flx={`${config.dataFlxPrefix(mode)}.runtime-target-gate`}>
			{(snapshot) => (
				<ResourceAuthContent
					id={id}
					config={config}
					mode={mode}
					runtimeSnapshot={snapshot}
					data-flx="auth.flow.resource-auth-pages.resource-auth-page.resource-auth-content"
				/>
			)}
		</AuthRuntimeTargetGate>
	);
}
export function ResourceLoginPage<T>(props: ResourceAuthProps<T>) {
	return (
		<ResourceAuthPage
			data-flx="auth.flow.resource-auth-pages.resource-login-page.resource-auth-page"
			{...props}
			mode="login"
		/>
	);
}
export function ResourceRegisterPage<T>(props: ResourceAuthProps<T>) {
	return (
		<ResourceAuthPage
			data-flx="auth.flow.resource-auth-pages.resource-register-page.resource-auth-page"
			{...props}
			mode="register"
		/>
	);
}

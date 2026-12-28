// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import styles from '@app/features/auth/components/pages/LoginPage.module.css';
import {useAuthSingleUseRequest} from '@app/features/auth/flow/AuthSingleUseRequest';
import {AuthActions, AuthProgressText, AuthStep} from '@app/features/auth/flow/AuthStep';
import MfaScreen from '@app/features/auth/flow/MfaScreen';
import {pendingApprovalMessage} from '@app/features/auth/flow/PendingApprovalMessage';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {
	completeSsoLogin,
	type LoginSuccessPayload,
	type MfaChallenge,
	startSsoLogin,
} from '@app/features/auth/state/AuthFlow';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {type AuthRuntimeTarget, useAuthRuntimeTarget} from '@app/features/auth/state/AuthRuntimeTarget';
import {
	consumeSsoPendingContext,
	getSsoPendingContext,
	isValidOAuthState,
	type SsoPendingContext,
} from '@app/features/auth/state/SsoPendingContext';
import {safeRedirectTarget} from '@app/features/auth/utils/SafeRedirect';
import {isolateBidi} from '@app/features/i18n/utils/BidiIsolate';
import {
	BACK_TO_SIGN_IN_DESCRIPTOR,
	CONTINUE_DESCRIPTOR,
	SIGN_IN_DESCRIPTOR,
	TRY_AGAIN_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {getProtectedSessionStorage} from '@app/features/platform/state/ProtectedWebStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {failureCode} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {navigateToExternalURL} from '@app/features/ui/utils/NativeUtils';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import * as FormUtils from '@app/lib/forms';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {SSO_MOBILE_CALLBACK_URI, SSO_MOBILE_STATE_PREFIX} from '@fluxer/constants/src/SsoConstants';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useCallback, useState} from 'react';

interface SsoCallbackError {
	readonly message: string;
	readonly awaitingApproval: boolean;
}

interface SsoCallbackMfa {
	readonly challenge: MfaChallenge;
	readonly redirectTo: string;
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
}

const SSO_SIGN_IN_TIMED_OUT_PLEASE_TRY_AGAIN_DESCRIPTOR = msg({
	message: 'SSO sign-in timed out. Try again.',
	comment: 'SSO callback page error shown when the SSO sign-in timed out before the callback arrived.',
});
const MISSING_SSO_CODE_OR_STATE_PLEASE_TRY_SIGNING_DESCRIPTOR = msg({
	message: 'Your identity provider sent you back too early.',
	comment: 'SSO callback page error shown when the SSO callback is missing code or state parameters.',
});
const FAILED_TO_COMPLETE_SSO_SIGN_IN_DESCRIPTOR = msg({
	message: "Your identity provider didn't finish signing you in.",
	comment: 'Text under the heading on the SSO callback page when single sign-on could not be completed.',
});
const SSO_FAILED_WITH_PROVIDER_DESCRIPTOR = msg({
	message: "Couldn't sign you in with {providerName}",
	comment:
		"Heading on the SSO callback page when single sign-on failed. providerName is the organisation's sign-in provider, shown as typed by the admin.",
});
const SSO_FAILED_DESCRIPTOR = msg({
	message: "Single sign-on didn't finish",
	comment: 'Heading on the SSO callback page when single sign-on failed and the provider has no name.',
});
const OPEN_PRODUCT_DESCRIPTOR = msg({
	message: 'Open {productName}',
	comment: 'Button that hands SSO sign-in back to the mobile app. productName is the app name.',
});
const SSO_SIGN_IN_CANCELLED_DESCRIPTOR = msg({
	message: 'Sign-in was cancelled.',
	comment: 'SSO callback page error shown when the person cancelled the sign-in at their sign-in provider.',
});
const SSO_PROVIDER_NEEDS_SIGN_IN_DESCRIPTOR = msg({
	message: 'Your provider needs you to sign in again.',
	comment: 'SSO callback page error shown when the sign-in provider asks the person to sign in or give consent again.',
});
const SSO_PROVIDER_REPORTED_ERROR_DESCRIPTOR = msg({
	message: 'Your provider reported an error.',
	comment: 'SSO callback page error shown when the sign-in provider sent back any other error.',
});
const SSO_PROVIDER_SIGN_IN_AGAIN_ERRORS = new Set(['login_required', 'consent_required', 'interaction_required']);
const SSO_CONNECTED_DESCRIPTOR = msg({
	message: 'Your account is connected to single sign-on.',
	comment: 'Toast shown after the account was connected to single sign-on from account settings.',
});
const CONNECT_SSO_FAILED_DESCRIPTOR = msg({
	message: "Couldn't connect single sign-on",
	comment: 'Heading on the SSO callback page when connecting single sign-on from account settings failed.',
});
const CONNECTING_SSO_DESCRIPTOR = msg({
	message: 'Connecting single sign-on…',
	comment: 'Heading on the SSO callback page while connecting single sign-on from account settings.',
});
const SSO_TIMEOUT_MS = 30_000;
const SSO_MOBILE_HANDOFF_KEY_PREFIX = 'sso_mobile_handoff:';
const logger = new Logger('SsoCallbackPage');

interface SsoCallbackParameters {
	code: string;
	state: string;
}

interface SsoCallbackAttemptDependencies {
	callbackContext: SsoPendingContext | null;
	callbackParameters: SsoCallbackParameters | null;
	callbackState: string | null;
	i18n: I18n;
	isCurrent: () => boolean;
	onError: (error: SsoCallbackError) => void;
	onRequireMfa: (mfa: SsoCallbackMfa) => void;
	onProcessingChange: (isProcessing: boolean) => void;
	providerError: string | null;
	providerErrorDescription: string | null;
	runtimeTarget: AuthRuntimeTarget;
}

function resolveCallbackParameters(code: string | null, state: string | null): SsoCallbackParameters | null {
	if (code == null || code.length === 0 || state == null || state.length === 0) {
		return null;
	}
	return {code, state};
}

function pendingRedirectTo(context: SsoPendingContext | null): string | null {
	return context?.redirectTo ?? null;
}

function resolveSsoRedirectTarget(
	payloadRedirect: string | undefined,
	context: SsoPendingContext | null,
	runtimeSnapshot: RuntimeConfigSnapshot,
): string {
	const target = safeRedirectTarget(payloadRedirect) ?? safeRedirectTarget(pendingRedirectTo(context)) ?? Routes.ME;
	const singleCommunityGuildId = runtimeSnapshot.community.single_community
		? runtimeSnapshot.community.single_community_guild_id
		: null;
	return target === Routes.ME && singleCommunityGuildId ? Routes.guildChannel(singleCommunityGuildId) : target;
}

function isFreshNavigation(): boolean {
	const [entry] = performance.getEntriesByType('navigation') as Array<PerformanceNavigationTiming>;
	return entry == null || entry.type === 'navigate';
}

function fnv1aHash(value: string): string {
	let hash = 0x811c9dc5;
	for (let index = 0; index < value.length; index++) {
		hash = Math.imul(hash ^ value.charCodeAt(index), 0x01000193);
	}
	return (hash >>> 0).toString(16);
}

function claimMobileHandoff(callbackUrl: string): boolean {
	const storage = getProtectedSessionStorage();
	const key = `${SSO_MOBILE_HANDOFF_KEY_PREFIX}${fnv1aHash(callbackUrl)}`;
	if (storage == null || storage.getItem(key) != null) {
		return false;
	}
	storage.setItem(key, '1');
	return true;
}

class SsoCallbackAttempt {
	private readonly dependencies: SsoCallbackAttemptDependencies;
	private settled = false;
	private timeoutId: number | null = null;

	constructor(dependencies: SsoCallbackAttemptDependencies) {
		this.dependencies = dependencies;
	}

	public start(): void {
		this.timeoutId = window.setTimeout(() => this.handleTimeout(), SSO_TIMEOUT_MS);
		this.run().catch((error: unknown) => this.handleFailure(error));
	}

	private async run(): Promise<void> {
		const {providerError, callbackContext, i18n} = this.dependencies;
		if (providerError != null && providerError.length > 0) {
			this.finishWithError(i18n._(this.providerErrorDescriptor(providerError, callbackContext)));
			return;
		}
		const callbackParameters = this.dependencies.callbackParameters;
		if (callbackParameters == null) {
			this.finishWithError(this.dependencies.i18n._(MISSING_SSO_CODE_OR_STATE_PLEASE_TRY_SIGNING_DESCRIPTOR));
			return;
		}
		const runtimeSnapshot = this.dependencies.callbackContext?.runtimeSnapshot ?? null;
		if (runtimeSnapshot == null) {
			this.finishWithError(this.dependencies.i18n._(FAILED_TO_COMPLETE_SSO_SIGN_IN_DESCRIPTOR));
			return;
		}
		const result = await completeSsoLogin({
			code: callbackParameters.code,
			state: callbackParameters.state,
			clientBinding: this.dependencies.callbackContext?.clientBinding ?? null,
			runtimeSnapshot,
		});
		consumeSsoPendingContext(callbackParameters.state);
		if (this.settled || !this.dependencies.isCurrent()) {
			return;
		}
		this.stopTimeout();
		if (result.type === 'mfa') {
			this.settled = true;
			AuthenticationCommands.setMfaTicket({...result.challenge, runtimeSnapshot});
			this.dependencies.onRequireMfa({
				challenge: result.challenge,
				redirectTo: resolveSsoRedirectTarget(result.redirectTo, this.dependencies.callbackContext, runtimeSnapshot),
				runtimeSnapshot,
			});
			return;
		}
		if (result.type === 'linked') {
			this.settled = true;
			ToastCommands.success(this.dependencies.i18n._(SSO_CONNECTED_DESCRIPTOR));
			RouterUtils.replaceWith(
				resolveSsoRedirectTarget(result.redirectTo, this.dependencies.callbackContext, runtimeSnapshot),
			);
			return;
		}
		const redirectTo = resolveSsoRedirectTarget(
			result.payload.redirect_to,
			this.dependencies.callbackContext,
			runtimeSnapshot,
		);
		await AuthenticationCommands.completeLogin(
			{
				...result.payload,
				runtimeSnapshot,
			},
			{redirectPath: redirectTo},
		);
		this.dependencies.runtimeTarget.reset();
		this.settled = true;
	}

	private handleTimeout(): void {
		this.timeoutId = null;
		this.finishWithError(this.dependencies.i18n._(SSO_SIGN_IN_TIMED_OUT_PLEASE_TRY_AGAIN_DESCRIPTOR));
	}

	private handleFailure(error: unknown): void {
		if (!this.settled && AuthenticationCommands.showAccountRestriction(error)) {
			this.settled = true;
			this.stopTimeout();
			return;
		}
		const awaitingApproval = failureCode(error) === APIErrorCodes.REGISTRATION_PENDING_APPROVAL;
		const runtimeSnapshot = this.dependencies.callbackContext?.runtimeSnapshot ?? null;
		if (awaitingApproval && runtimeSnapshot != null) {
			this.finishWithError(pendingApprovalMessage(this.dependencies.i18n, runtimeSnapshot), true);
			return;
		}
		const message =
			error != null && typeof error === 'object' && 'body' in error
				? FormUtils.extractErrorMessage(this.dependencies.i18n, error)
				: this.dependencies.i18n._(FAILED_TO_COMPLETE_SSO_SIGN_IN_DESCRIPTOR);
		this.finishWithError(message, awaitingApproval);
	}

	private finishWithError(message: string, awaitingApproval = false): void {
		if (this.settled) {
			return;
		}
		this.settled = true;
		this.stopTimeout();
		if (!this.dependencies.isCurrent()) {
			return;
		}
		this.dependencies.onError({message, awaitingApproval});
		this.dependencies.onProcessingChange(false);
	}

	private providerErrorDescriptor(providerError: string, callbackContext: SsoPendingContext | null): MessageDescriptor {
		const {callbackState, providerErrorDescription} = this.dependencies;
		if (callbackContext == null || callbackState == null) {
			return FAILED_TO_COMPLETE_SSO_SIGN_IN_DESCRIPTOR;
		}
		consumeSsoPendingContext(callbackState);
		logger.warn('SSO provider returned an error', {error: providerError, description: providerErrorDescription});
		if (providerError === 'access_denied') {
			return SSO_SIGN_IN_CANCELLED_DESCRIPTOR;
		}
		if (SSO_PROVIDER_SIGN_IN_AGAIN_ERRORS.has(providerError)) {
			return SSO_PROVIDER_NEEDS_SIGN_IN_DESCRIPTOR;
		}
		return SSO_PROVIDER_REPORTED_ERROR_DESCRIPTOR;
	}

	private stopTimeout(): void {
		if (this.timeoutId == null) {
			return;
		}
		window.clearTimeout(this.timeoutId);
		this.timeoutId = null;
	}
}

const SsoCallbackPage = observer(function SsoCallbackPage() {
	const {i18n} = useLingui();
	const runtimeTarget = useAuthRuntimeTarget();
	useFluxerDocumentTitle(i18n._(SIGN_IN_DESCRIPTOR));
	useAuthPresentation({variant: AuthCardVariant.COMPACT});
	const params = new URLSearchParams(window.location.search);
	const code = params['get']('code');
	const state = params['get']('state');
	const providerError = params['get']('error');
	const providerErrorDescription = params['get']('error_description');
	const mobileCallbackUrl = state?.startsWith(SSO_MOBILE_STATE_PREFIX)
		? `${SSO_MOBILE_CALLBACK_URI}${window.location.search}`
		: null;
	const [error, setError] = useState<SsoCallbackError | null>(null);
	const [isProcessing, setIsProcessing] = useState(true);
	const [pendingContext, setPendingContext] = useState<SsoPendingContext | null>(null);
	const [mfa, setMfa] = useState<SsoCallbackMfa | null>(null);
	const handleBackToLogin = useCallback(() => {
		if (state != null && state.length > 0) {
			consumeSsoPendingContext(state);
		}
		const runtimeSnapshot = pendingContext?.runtimeSnapshot ?? null;
		if (runtimeSnapshot == null) {
			runtimeTarget.reset();
		} else {
			runtimeTarget.select(runtimeSnapshot);
		}
		RouterUtils.replaceWith('/login');
	}, [pendingContext, runtimeTarget, state]);
	const isLink = pendingContext?.link === true;
	const handleContinue = useCallback(() => {
		if (state != null && state.length > 0) {
			consumeSsoPendingContext(state);
		}
		RouterUtils.replaceWith(Routes.ME);
	}, [state]);
	const handleRetry = useCallback(async () => {
		setError(null);
		setIsProcessing(true);
		try {
			const runtimeSnapshot = pendingContext?.runtimeSnapshot ?? runtimeTarget.snapshot;
			if (runtimeSnapshot == null) {
				RouterUtils.replaceWith('/login');
				return;
			}
			const {authorizationUrl} = await startSsoLogin({
				redirectTo: pendingRedirectTo(pendingContext),
				registrationUrlCode: pendingContext?.registrationUrlCode,
				runtimeSnapshot,
			});
			await navigateToExternalURL(authorizationUrl);
		} catch {
			RouterUtils.replaceWith('/login');
		}
	}, [pendingContext, runtimeTarget]);
	const handleMfaSuccess = useCallback(
		async (payload: LoginSuccessPayload) => {
			if (mfa == null) {
				return;
			}
			await AuthenticationCommands.completeLogin(
				{...payload, runtimeSnapshot: mfa.runtimeSnapshot},
				{redirectPath: mfa.redirectTo},
			);
			AuthenticationCommands.clearMfaTicket();
			runtimeTarget.reset();
		},
		[mfa, runtimeTarget],
	);
	const handleMfaCancel = useCallback(() => {
		AuthenticationCommands.clearMfaTicket();
		setMfa(null);
		handleBackToLogin();
	}, [handleBackToLogin]);
	useAuthSingleUseRequest(`${code ?? ''}:${state ?? ''}`, (request) => {
		if (mobileCallbackUrl != null) {
			if (isFreshNavigation() && claimMobileHandoff(mobileCallbackUrl)) {
				window.location.replace(mobileCallbackUrl);
			}
			return;
		}
		const callbackContext = state == null || !isValidOAuthState(state) ? null : getSsoPendingContext(state);
		setPendingContext(callbackContext);
		const attempt = new SsoCallbackAttempt({
			callbackContext,
			callbackParameters: resolveCallbackParameters(code, state),
			callbackState: state,
			i18n,
			isCurrent: () => request.isCurrent(),
			onError: setError,
			onRequireMfa: setMfa,
			onProcessingChange: setIsProcessing,
			providerError,
			providerErrorDescription,
			runtimeTarget,
		});
		attempt.start();
	});
	if (mobileCallbackUrl != null) {
		const productName = RuntimeConfig.productName;
		return (
			<AuthStep
				title={<Trans>Signing you in</Trans>}
				subtitle={
					<Trans comment="Shown on the web page after an SSO sign-in that started in the mobile app. productName is the app name.">
						Continue in the {productName} app.
					</Trans>
				}
				data-flx="auth.sso-callback-page.mobile"
			>
				<AuthActions
					primary={
						<a
							href={mobileCallbackUrl}
							className={styles.ssoOpenApp}
							data-flx="auth.sso-callback-page.sso-open-app-button"
						>
							{i18n._(OPEN_PRODUCT_DESCRIPTOR, {productName: RuntimeConfig.productName})}
						</a>
					}
					data-flx="auth.sso-callback-page.mobile-actions"
				/>
			</AuthStep>
		);
	}
	if (mfa != null) {
		return (
			<MfaScreen
				challenge={mfa.challenge}
				onSuccess={handleMfaSuccess}
				onCancel={handleMfaCancel}
				offerBrowserSignIn={true}
				data-flx="auth.sso-callback-page.mfa-screen"
			/>
		);
	}
	if (error != null && isLink) {
		return (
			<AuthStep
				title={i18n._(CONNECT_SSO_FAILED_DESCRIPTOR)}
				subtitle={error.message}
				subtitleRole="alert"
				focusHeading
				data-flx="auth.sso-callback-page.link-error"
			>
				<AuthActions
					primary={
						<Button onClick={handleContinue} data-flx="auth.sso-callback-page.sso-continue-button">
							{i18n._(CONTINUE_DESCRIPTOR)}
						</Button>
					}
					data-flx="auth.sso-callback-page.link-error-actions"
				/>
			</AuthStep>
		);
	}
	if (error != null) {
		const canRetry = !error.awaitingApproval;
		const ssoProviderName = (pendingContext?.runtimeSnapshot ?? runtimeTarget.snapshot)?.sso?.display_name ?? null;
		const failedTitle =
			ssoProviderName == null
				? i18n._(SSO_FAILED_DESCRIPTOR)
				: i18n._(SSO_FAILED_WITH_PROVIDER_DESCRIPTOR, {providerName: isolateBidi(ssoProviderName)});
		const backToSignIn = (
			<QuietButton onClick={handleBackToLogin} data-flx="auth.sso-callback-page.sso-back-button.back-to-login">
				{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
			</QuietButton>
		);
		return (
			<AuthStep
				title={
					error.awaitingApproval ? (
						<Trans comment="Heading on the SSO callback page when the new account is waiting for an admin to approve it.">
							Waiting for approval
						</Trans>
					) : (
						failedTitle
					)
				}
				subtitle={error.message}
				subtitleRole="alert"
				focusHeading
				data-flx="auth.sso-callback-page.error"
			>
				<AuthActions
					primary={
						canRetry ? (
							<Button onClick={handleRetry} data-flx="auth.sso-callback-page.sso-retry-button">
								{i18n._(TRY_AGAIN_DESCRIPTOR)}
							</Button>
						) : (
							<Button onClick={handleBackToLogin} data-flx="auth.sso-callback-page.sso-back-button">
								{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
							</Button>
						)
					}
					secondary={canRetry ? backToSignIn : null}
					data-flx="auth.sso-callback-page.error-actions"
				/>
			</AuthStep>
		);
	}
	return (
		<AuthStep
			title={isLink ? i18n._(CONNECTING_SSO_DESCRIPTOR) : <Trans>Signing you in</Trans>}
			subtitle={
				isProcessing ? (
					<AuthProgressText data-flx="auth.sso-callback-page.processing.live">
						<Trans>This only takes a moment.</Trans>
					</AuthProgressText>
				) : null
			}
			subtitleRole="status"
			data-flx="auth.sso-callback-page.processing"
		/>
	);
});

export default SsoCallbackPage;

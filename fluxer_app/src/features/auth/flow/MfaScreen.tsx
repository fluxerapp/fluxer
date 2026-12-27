// SPDX-License-Identifier: AGPL-3.0-or-later

import {MFA_CODE_DIGIT_COUNT} from '@app/features/app/config/I18nDisplayConstants';
import {SIGN_IN_WITH_BROWSER_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import FormField from '@app/features/auth/flow/AuthFormField';
import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import {
	AccountChip,
	AuthActions,
	AuthNote,
	AuthOptionList,
	AuthOptionRow,
	AuthStep,
	authStepStyles,
} from '@app/features/auth/flow/AuthStep';
import {
	AuthLoginBrowserStep,
	resolveShouldOfferBrowserStep,
} from '@app/features/auth/flow/auth_login_core/AuthLoginBrowserStep';
import {EmailCodeField} from '@app/features/auth/flow/EmailCodeField';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {type StepTitleChangeHandler, useReportStepTitle} from '@app/features/auth/flow/useReportStepTitle';
import {
	currentMfaRuntimeSnapshot,
	PasskeyLoginCapability,
	useMfaController,
	useResolvedPasskeyLoginCapability,
} from '@app/features/auth/hooks/useLoginFlow';
import type {LoginSuccessPayload, MfaChallenge} from '@app/features/auth/state/AuthFlow';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {
	AUTHENTICATOR_CODE_DESCRIPTOR,
	BACK_DESCRIPTOR,
	BACK_TO_SIGN_IN_DESCRIPTOR,
	BACKUP_CODE_DESCRIPTOR,
	VERIFY_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {BrowserIcon, DeviceMobileIcon, FingerprintIcon, KeyIcon} from '@phosphor-icons/react';
import {type ReactNode, useCallback, useState} from 'react';

const TWO_STEP_VERIFICATION_DESCRIPTOR = msg({
	message: 'Two-step verification',
	comment: 'Heading of the sign-in step that asks for a second factor, such as an authenticator code.',
});
const MFA_CODE_INSTRUCTIONS_DESCRIPTOR = msg({
	message: 'Enter the {digitCount}-digit code from your authenticator app.',
	comment:
		'Text under the heading of the two-factor sign-in step. digitCount is the expected authenticator-code length.',
});
const SECURITY_KEY_HINT_DESCRIPTOR = msg({
	message: 'Use your security key or passkey to finish signing in.',
	comment: 'Text under the heading of the two-factor sign-in step when a security key or passkey is used.',
});
const USE_SECURITY_KEY_DESCRIPTOR = msg({
	message: 'Use security key',
	comment: 'Primary button on the two-factor sign-in step. It starts the security key or passkey prompt.',
});
const SECURITY_KEY_HELP_DESCRIPTOR = msg({
	message: "When your browser asks, touch your key or use this device's screen lock.",
	comment: 'Text under the heading of the two-step sign-in step when a security key or passkey is used.',
});
const TRY_ANOTHER_WAY_DESCRIPTOR = msg({
	message: 'Try another way',
	comment: 'Text button on the two-factor sign-in step. It opens a list of other ways to verify.',
});
const CHOOSE_METHOD_DESCRIPTOR = msg({
	message: 'Choose how to verify',
	comment: 'Heading of the list of two-factor methods during sign-in.',
});
const CHOOSE_METHOD_HINT_DESCRIPTOR = msg({
	message: "Pick a way to confirm it's you.",
	comment: 'Text under the heading of the list of two-factor methods during sign-in.',
});
const AUTHENTICATOR_APP_DESCRIPTOR = msg({
	message: 'Authenticator app',
	comment: 'Row in the list of two-factor methods during sign-in.',
});
const AUTHENTICATOR_APP_HINT_DESCRIPTOR = msg({
	message: 'Get a code from your app',
	comment: 'Second line of the Authenticator app row in the list of two-factor methods.',
});
const SECURITY_KEY_DESCRIPTOR = msg({
	message: 'Security key or passkey',
	comment: 'Row in the list of two-factor methods during sign-in.',
});
const SECURITY_KEY_ROW_HINT_DESCRIPTOR = msg({
	message: 'Use a key or this device',
	comment: 'Second line of the Security key or passkey row in the list of two-factor methods.',
});
const BACKUP_CODE_ROW_DESCRIPTOR = msg({
	message: 'Backup code',
	comment: 'Row in the list of two-factor methods during sign-in.',
});
const BACKUP_CODE_ROW_HINT_DESCRIPTOR = msg({
	message: 'Use one of your saved codes',
	comment: 'Second line of the Backup code row in the list of two-factor methods.',
});
const BROWSER_ROW_HINT_DESCRIPTOR = msg({
	message: 'Finish signing in with your browser',
	comment: 'Second line of the browser row in the list of two-factor methods.',
});
const SIGN_IN_TIMED_OUT_DESCRIPTOR = msg({
	message: 'Sign-in timed out',
	comment: 'Heading on the two-step verification screen when the sign-in attempt expired before a code was entered.',
});
const SIGN_IN_TIMED_OUT_BODY_DESCRIPTOR = msg({
	message: 'For your security, this step only stays open for a few minutes. Sign in again to continue.',
	comment: 'Text under the heading when the two-step verification step expired.',
});
const WRONG_MFA_CODE_DESCRIPTOR = msg({
	message: "That code isn't right.",
	comment: 'Error under the code field of the two-factor sign-in step when the authenticator or backup code is wrong.',
});
const CANT_USE_PASSKEY_CONTACT_SUPPORT_DESCRIPTOR = msg({
	message: "Can't use any of these? Contact support from the email address on your account.",
	comment:
		'Help text on the list of two-factor methods when the account has no backup codes. Tells people how to reach support.',
});

type MfaMethod = 'totp' | 'key' | 'backup' | 'browser';

const METHOD_LABELS: Record<MfaMethod, MessageDescriptor> = {
	totp: AUTHENTICATOR_APP_DESCRIPTOR,
	key: SECURITY_KEY_DESCRIPTOR,
	backup: BACKUP_CODE_ROW_DESCRIPTOR,
	browser: SIGN_IN_WITH_BROWSER_DESCRIPTOR,
};

const METHOD_HINTS: Record<MfaMethod, MessageDescriptor> = {
	totp: AUTHENTICATOR_APP_HINT_DESCRIPTOR,
	key: SECURITY_KEY_ROW_HINT_DESCRIPTOR,
	backup: BACKUP_CODE_ROW_HINT_DESCRIPTOR,
	browser: BROWSER_ROW_HINT_DESCRIPTOR,
};

const METHOD_ICONS: Record<MfaMethod, ReactNode> = {
	totp: <DeviceMobileIcon weight="bold" data-flx="auth.flow.mfa-screen.methods.icon.totp" />,
	key: <FingerprintIcon weight="bold" data-flx="auth.flow.mfa-screen.methods.icon.key" />,
	backup: <KeyIcon weight="bold" data-flx="auth.flow.mfa-screen.methods.icon.backup" />,
	browser: <BrowserIcon weight="bold" data-flx="auth.flow.mfa-screen.methods.icon.browser" />,
};

interface MfaScreenProps {
	challenge: MfaChallenge;
	inviteCode?: string;
	onSuccess: (payload: LoginSuccessPayload) => Promise<void> | void;
	onCancel: () => void;
	offerBrowserSignIn: boolean;
	onStepTitleChange?: StepTitleChangeHandler | null;
	email?: string | null;
}

const MfaScreen = ({
	challenge,
	inviteCode,
	onSuccess,
	onCancel,
	offerBrowserSignIn,
	onStepTitleChange = null,
	email = null,
}: MfaScreenProps) => {
	const {i18n} = useLingui();
	const [showBrowserStep, setShowBrowserStep] = useState(false);
	const [method, setMethod] = useState<MfaMethod | 'methods' | null>(null);
	const [previousMethod, setPreviousMethod] = useState<MfaMethod | null>(null);
	const [dismissedErrors, setDismissedErrors] = useState<ReadonlyMap<string, string> | null>(null);
	const title = i18n._(showBrowserStep ? SIGN_IN_WITH_BROWSER_DESCRIPTOR : TWO_STEP_VERIFICATION_DESCRIPTOR);
	useReportStepTitle(onStepTitleChange, title);
	const handleShowBrowserStep = useCallback(() => setShowBrowserStep(true), []);
	const handleBackFromBrowser = useCallback(() => setShowBrowserStep(false), []);
	const {
		form,
		isLoading,
		fieldErrors,
		error: formError,
		handleWebAuthn,
		isWebAuthnLoading,
		supports,
		rateLimit,
	} = useMfaController({
		ticket: challenge.ticket,
		methods: {totp: challenge.totp, webauthn: challenge.webauthn, backupCodes: challenge.backupCodes},
		inviteCode,
		onLoginSuccess: onSuccess,
	});
	const passkeyLoginCapability = useResolvedPasskeyLoginCapability();
	useAuthPresentation({variant: showBrowserStep ? AuthCardVariant.STANDARD : AuthCardVariant.COMPACT});
	if (showBrowserStep) {
		return (
			<AuthLoginBrowserStep
				showTitle={onStepTitleChange == null}
				title={title}
				runtimeSnapshot={currentMfaRuntimeSnapshot()}
				onBack={handleBackFromBrowser}
				onChangeInstance={null}
				onSuccess={onSuccess}
				data-flx="auth.flow.mfa-screen.auth-login-browser-step"
			/>
		);
	}
	const showWebAuthn =
		supports.webauthn && (!offerBrowserSignIn || passkeyLoginCapability === PasskeyLoginCapability.AVAILABLE);
	const showBrowserSignIn =
		supports.webauthn &&
		offerBrowserSignIn &&
		resolveShouldOfferBrowserStep() &&
		(passkeyLoginCapability === PasskeyLoginCapability.AVAILABLE ||
			passkeyLoginCapability === PasskeyLoginCapability.BROWSER_HANDOFF);
	const available: Array<MfaMethod> = [];
	if (supports.totp) available.push('totp');
	if (showWebAuthn) available.push('key');
	if (supports.backupCodes) available.push('backup');
	if (showBrowserSignIn) available.push('browser');
	const activeMethod: MfaMethod | 'methods' =
		method === 'methods' || (method !== null && available.includes(method)) ? method : (available[0] ?? 'backup');
	const serverErrors = fieldErrors === dismissedErrors ? null : fieldErrors;
	if (serverErrors?.get('ticket')) {
		return (
			<AuthStep
				title={i18n._(SIGN_IN_TIMED_OUT_DESCRIPTOR)}
				showTitle={onStepTitleChange == null}
				subtitle={i18n._(SIGN_IN_TIMED_OUT_BODY_DESCRIPTOR)}
				subtitleRole="alert"
				focusHeading
				data-flx="auth.flow.mfa-screen.timed-out"
			>
				<AuthActions
					primary={
						<Button onClick={onCancel} data-flx="auth.flow.mfa-screen.timed-out.back">
							{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
						</Button>
					}
					data-flx="auth.flow.mfa-screen.timed-out.actions"
				/>
			</AuthStep>
		);
	}
	const codeError = serverErrors?.get('code')
		? i18n._(WRONG_MFA_CODE_DESCRIPTOR)
		: form.getError('code') || formError || undefined;
	const chip =
		email === null ? null : <AccountChip email={email} onChange={onCancel} data-flx="auth.flow.mfa-screen.chip" />;
	const editCode = (value: string) => {
		if (codeError) {
			setDismissedErrors(fieldErrors ?? null);
			form.setErrors(new Map());
		}
		form.setValue('code', value);
	};
	const busy = isLoading || form.isSubmitting;
	const anotherWay =
		available.length > 1 ? (
			<QuietButton onClick={() => chooseMethod('methods')} data-flx="auth.flow.mfa-screen.footer-button.another-way">
				{i18n._(TRY_ANOTHER_WAY_DESCRIPTOR)}
			</QuietButton>
		) : (
			<QuietButton onClick={onCancel} data-flx="auth.flow.mfa-screen.footer-button.cancel">
				{i18n._(BACK_DESCRIPTOR)}
			</QuietButton>
		);
	const showTitle = onStepTitleChange == null;
	const chooseMethod = (next: MfaMethod | 'methods') => {
		if (next === 'methods' && activeMethod !== 'methods') setPreviousMethod(activeMethod);
		form.setValue('code', '');
		form.setErrors(new Map());
		setDismissedErrors(fieldErrors ?? null);
		setMethod(next);
	};
	if (activeMethod === 'methods') {
		return (
			<AuthStep
				title={i18n._(CHOOSE_METHOD_DESCRIPTOR)}
				showTitle={showTitle}
				subtitle={i18n._(CHOOSE_METHOD_HINT_DESCRIPTOR)}
				chip={chip}
				focusHeading
				data-flx="auth.flow.mfa-screen.methods"
			>
				<AuthOptionList data-flx="auth.flow.mfa-screen.methods.list">
					{available.map((option) => (
						<AuthOptionRow
							key={option}
							icon={METHOD_ICONS[option]}
							label={i18n._(METHOD_LABELS[option])}
							description={i18n._(METHOD_HINTS[option])}
							current={option === previousMethod}
							onClick={() => {
								if (option === 'browser') {
									handleShowBrowserStep();
									return;
								}
								chooseMethod(option);
							}}
							data-flx={`auth.flow.mfa-screen.methods.${option}`}
						/>
					))}
				</AuthOptionList>
				{supports.webauthn && !supports.backupCodes ? (
					<AuthNote tone="small" data-flx="auth.flow.mfa-screen.passkey-help.contact-support">
						{i18n._(CANT_USE_PASSKEY_CONTACT_SUPPORT_DESCRIPTOR)}
					</AuthNote>
				) : null}
				<AuthActions
					secondary={
						<QuietButton
							onClick={previousMethod === null ? onCancel : () => chooseMethod(previousMethod)}
							data-flx="auth.flow.mfa-screen.footer-button.cancel"
						>
							{i18n._(BACK_DESCRIPTOR)}
						</QuietButton>
					}
					data-flx="auth.flow.mfa-screen.methods.actions"
				/>
			</AuthStep>
		);
	}
	if (activeMethod === 'key' || activeMethod === 'browser') {
		return (
			<AuthStep
				title={title}
				showTitle={showTitle}
				subtitle={i18n._(activeMethod === 'key' ? SECURITY_KEY_HELP_DESCRIPTOR : SECURITY_KEY_HINT_DESCRIPTOR)}
				chip={chip}
				data-flx="auth.flow.mfa-screen.container--2"
			>
				<AuthActions
					primary={
						activeMethod === 'key' ? (
							<Button
								onClick={handleWebAuthn}
								submitting={isWebAuthnLoading}
								autoFocus
								data-step-focus="true"
								data-flx="auth.flow.mfa-screen.button.web-authn"
							>
								{i18n._(USE_SECURITY_KEY_DESCRIPTOR)}
							</Button>
						) : (
							<Button
								onClick={handleShowBrowserStep}
								autoFocus
								data-step-focus="true"
								data-flx="auth.flow.mfa-screen.button.browser-sign-in"
							>
								{i18n._(SIGN_IN_WITH_BROWSER_DESCRIPTOR)}
							</Button>
						)
					}
					secondary={anotherWay}
					data-flx="auth.flow.mfa-screen.actions"
				/>
			</AuthStep>
		);
	}
	const usingTotp = activeMethod === 'totp';
	return (
		<AuthStep
			title={title}
			showTitle={showTitle}
			subtitle={
				usingTotp ? (
					i18n._(MFA_CODE_INSTRUCTIONS_DESCRIPTOR, {digitCount: MFA_CODE_DIGIT_COUNT})
				) : (
					<Trans comment="Text under the heading of the two-factor sign-in step when a backup code is used. The words inside the tag stay on one line.">
						Enter one of the backup codes you saved when you set up{' '}
						<span className={authStepStyles.nowrap} data-flx="auth.flow.mfa-screen.span">
							two-step verification
						</span>
						.
					</Trans>
				)
			}
			chip={chip}
			data-flx="auth.flow.mfa-screen.container--2"
		>
			<form onSubmit={form.handleSubmit} autoComplete="on" name="mfa" data-flx="auth.flow.mfa-screen.form.submit">
				{usingTotp ? (
					<EmailCodeField
						key="totp"
						value={form.getValue('code')}
						label={i18n._(AUTHENTICATOR_CODE_DESCRIPTOR)}
						error={codeError || null}
						disabled={busy || rateLimit.limited}
						onChange={editCode}
						onComplete={() => void form.handleSubmit()}
						onReset={() => form.setValue('code', '')}
						data-flx="auth.flow.mfa-screen.code-field"
					/>
				) : (
					<FormField
						key="backup"
						id="totp"
						name="totp"
						type="text"
						autoComplete="one-time-code"
						autoCapitalize="none"
						autoCorrect="off"
						enterKeyHint="done"
						inputMode="text"
						spellCheck={false}
						autoFocus
						data-step-focus="true"
						required
						label={i18n._(BACKUP_CODE_DESCRIPTOR)}
						value={form.getValue('code')}
						onChange={editCode}
						error={codeError || undefined}
						data-flx="auth.flow.mfa-screen.form-field.set-value.text"
					/>
				)}
				<AuthFormStatus
					message={rateLimit.notice}
					announcement={rateLimit.announcement}
					data-flx="auth.flow.mfa-screen.rate-limit"
				/>
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={busy}
							disabled={rateLimit.limited}
							data-flx="auth.flow.mfa-screen.button.submit"
						>
							{i18n._(VERIFY_DESCRIPTOR)}
						</Button>
					}
					secondary={anotherWay}
					data-flx="auth.flow.mfa-screen.actions"
				/>
			</form>
		</AuthStep>
	);
};

export default MfaScreen;

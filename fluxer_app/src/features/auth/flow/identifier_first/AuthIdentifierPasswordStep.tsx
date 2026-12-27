// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import FormField from '@app/features/auth/flow/AuthFormField';
import sharedStyles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {AuthRouterLink} from '@app/features/auth/flow/AuthRouterLink';
import {AuthActions, AuthStep, type AuthStepDirection, authStepStyles} from '@app/features/auth/flow/AuthStep';
import type {
	AuthIdentifierFirstStepProps,
	AuthStepFailure,
	AuthStepRunner,
} from '@app/features/auth/flow/identifier_first/AuthIdentifierFirstStep';
import styles from '@app/features/auth/flow/identifier_first/AuthIdentifierFirstStep.module.css';
import type {IdentifierStep} from '@app/features/auth/flow/identifier_first/IdentifierFirstState';
import {
	describePasswordRejection,
	PASSWORD_RULES_ATTRIBUTE,
	PASSWORD_TOO_LONG_DESCRIPTOR,
	PASSWORD_TOO_SHORT_DESCRIPTOR,
	PasswordRules,
	passwordLength,
	passwordMeetsLengthRules,
} from '@app/features/auth/flow/PasswordRules';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {
	type RegistrationLegalConsentConfig,
	RegistrationLegalNotice,
} from '@app/features/auth/flow/RegistrationLegalNotice';
import {loginWithPassword, toLoginSuccessPayload} from '@app/features/auth/state/AuthFlow';
import {
	BACK_DESCRIPTOR,
	CREATE_ACCOUNT_DESCRIPTOR,
	PASSWORD_DESCRIPTOR,
	SIGN_IN_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import type {InstanceHTTPTarget} from '@app/features/platform/transport/InstanceHTTP';
import {failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {PASSWORD_MAX_LENGTH, PASSWORD_MIN_LENGTH} from '@fluxer/schema/src/primitives/UserValidators';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {type KeyboardEvent, type ReactNode, type RefObject, useId, useState} from 'react';

const WRONG_PASSWORD_DESCRIPTOR = msg({
	message: "That password doesn't match this account.",
	comment: 'Error under the password field when the password is wrong. The typed password stays selected.',
});
const WRONG_PASSWORD_RESET_HINT_DESCRIPTOR = msg({
	message: 'Wrong password. Try again or reset it.',
	comment:
		'Error under the password field after the password was wrong three times. The Forgot password? button next to Sign in opens password reset.',
});
const ENTER_YOUR_PASSWORD_FIELD_DESCRIPTOR = msg({
	message: 'Enter your password.',
	comment: 'Error under the password field when it was left empty.',
});
const FORGOT_PASSWORD_SHORT_DESCRIPTOR = msg({
	message: 'Forgot password?',
	comment: 'Text button next to Sign in on the password step. It opens password reset.',
});
const PASSWORD_STEP_HINT_DESCRIPTOR = msg({
	message: 'Enter the password for your account.',
	comment: 'Text under the heading of the password step of sign-in.',
});
const CREATE_PASSWORD_STEP_HINT_DESCRIPTOR = msg({
	message: "You'll use it to sign in to {productName}.",
	comment:
		'Text under the heading of the sign-up step where a new person picks a password. productName is the app name.',
});
const CAPS_LOCK_ON_DESCRIPTOR = msg({
	message: 'Caps Lock is on',
	comment: 'Note under a password field while Caps Lock is turned on.',
});

const WRONG_PASSWORD_CODES: ReadonlySet<string> = new Set([
	ValidationErrorCodes.INVALID_EMAIL_OR_PASSWORD,
	ValidationErrorCodes.INVALID_PASSWORD,
]);
const RESET_OFFER_AFTER_FAILURES = 3;

interface AuthIdentifierPasswordStepProps
	extends Pick<
		AuthIdentifierFirstStepProps,
		'runtimeSnapshot' | 'identity' | 'inviteCode' | 'onSignedIn' | 'onRequireMfa' | 'onRequireIpAuthorization'
	> {
	readonly step: Extract<IdentifierStep, {kind: 'password' | 'create_password'}>;
	readonly target: InstanceHTTPTarget;
	readonly registrationUrlCode: string | null;
	readonly heading: ReactNode;
	readonly chip: ReactNode;
	readonly direction: AuthStepDirection;
	readonly onBack: () => void;
	readonly consentConfig: RegistrationLegalConsentConfig;
	readonly fieldId: string;
	readonly fieldRef: RefObject<HTMLInputElement | null>;
	readonly error: string | null;
	readonly setError: (value: string | null) => void;
	readonly submitting: boolean;
	readonly rateLimitNotice: string | null;
	readonly status: ReactNode;
	readonly run: AuthStepRunner;
	readonly onPendingApproval: () => void;
}

function isWrongPassword(error: unknown): boolean {
	return (failureValidationErrors(error) ?? []).some(
		(fault) => fault.code !== undefined && WRONG_PASSWORD_CODES.has(fault.code),
	);
}

export function AuthIdentifierPasswordStep({
	runtimeSnapshot,
	identity,
	inviteCode,
	onSignedIn,
	onRequireMfa,
	onRequireIpAuthorization,
	step,
	target,
	registrationUrlCode,
	heading,
	chip,
	direction,
	onBack,
	consentConfig,
	fieldId,
	fieldRef,
	error,
	setError,
	submitting,
	rateLimitNotice,
	status,
	run,
	onPendingApproval,
}: AuthIdentifierPasswordStepProps) {
	const {i18n} = useLingui();
	const rulesId = useId();
	const [password, setPassword] = useState('');
	const [failures, setFailures] = useState(0);
	const [capsLock, setCapsLock] = useState(false);
	const [fieldRevision, setFieldRevision] = useState(0);
	const creating = step.kind === 'create_password';
	const offersReset = !creating && runtimeSnapshot.features.emails_enabled;

	const classifySignIn = (caught: unknown): AuthStepFailure | null => {
		if (!isWrongPassword(caught)) return null;
		setFailures((count) => count + 1);
		return {field: i18n._(WRONG_PASSWORD_DESCRIPTOR)};
	};

	const classifyCreate = (caught: unknown): AuthStepFailure | null => {
		const rejection = describePasswordRejection(caught, i18n);
		return rejection === null ? null : {field: rejection};
	};

	const handlePasswordSubmit = () =>
		run(async () => {
			if (step.kind !== 'password') return;
			const result = await loginWithPassword({
				email: step.email,
				password,
				inviteCode: inviteCode ?? undefined,
				runtimeSnapshot,
			});
			if (result.type === 'mfa') {
				onRequireMfa(result.challenge);
				return;
			}
			if (result.type === 'ip_authorization') {
				onRequireIpAuthorization(result.challenge);
				return;
			}
			if (result.type === 'success') {
				await onSignedIn(result.payload, null);
			}
		}, classifySignIn);

	const handleCreateWithPassword = () =>
		run(async () => {
			if (step.kind !== 'create_password') return;
			const response = await AuthenticationCommands.register(
				{
					email: step.email,
					password,
					consent: true,
					invite_code: inviteCode ?? undefined,
					registration_url_code: registrationUrlCode ?? undefined,
				},
				target,
			);
			if (AuthenticationCommands.isRegistrationPendingApprovalResponse(response)) {
				onPendingApproval();
				return;
			}
			await onSignedIn(toLoginSuccessPayload(response), null);
		}, classifyCreate);

	const localProblem = (): string | null => {
		if (password.length === 0) return i18n._(ENTER_YOUR_PASSWORD_FIELD_DESCRIPTOR);
		if (!creating || passwordMeetsLengthRules(password)) return null;
		if (passwordLength(password) < PASSWORD_MIN_LENGTH) {
			return i18n._(PASSWORD_TOO_SHORT_DESCRIPTOR, {count: PASSWORD_MIN_LENGTH});
		}
		return i18n._(PASSWORD_TOO_LONG_DESCRIPTOR, {count: PASSWORD_MAX_LENGTH});
	};

	const trackCapsLock = (event: KeyboardEvent<HTMLInputElement>) => {
		setCapsLock(event.getModifierState('CapsLock'));
	};

	const offerReset =
		error !== null &&
		failures >= RESET_OFFER_AFTER_FAILURES &&
		offersReset &&
		error === i18n._(WRONG_PASSWORD_DESCRIPTOR);

	const forgotLink = creating ? null : (
		<AuthRouterLink
			to={offersReset ? '/forgot' : Routes.RECOVER_ACCOUNT}
			className={authStepStyles.textButton}
			data-flx="auth.flow.identifier-first.link.forgot"
		>
			{i18n._(FORGOT_PASSWORD_SHORT_DESCRIPTOR)}
		</AuthRouterLink>
	);

	const backAction = creating ? (
		<QuietButton onClick={onBack} data-flx="auth.flow.identifier-first.password-step.back">
			{i18n._(BACK_DESCRIPTOR)}
		</QuietButton>
	) : null;

	const shownError = offerReset ? i18n._(WRONG_PASSWORD_RESET_HINT_DESCRIPTOR) : error;
	const hint = creating
		? i18n._(CREATE_PASSWORD_STEP_HINT_DESCRIPTOR, {productName: RuntimeConfig.productName})
		: i18n._(PASSWORD_STEP_HINT_DESCRIPTOR);

	return (
		<AuthStep
			media={identity?.media}
			eyebrow={identity?.eyebrow}
			title={identity?.title ?? heading}
			subtitle={identity === null ? hint : identity.meta}
			aside={identity?.aside}
			chip={identity === null ? chip : null}
			direction={direction}
			data-flx="auth.flow.identifier-first.password-step"
		>
			<form
				onSubmit={(event) => {
					event.preventDefault();
					if (submitting) return;
					const problem = localProblem();
					if (problem !== null) {
						setError(problem);
						fieldRef.current?.focus();
						return;
					}
					if (rateLimitNotice !== null) return;
					setFieldRevision((revision) => revision + 1);
					void (creating ? handleCreateWithPassword() : handlePasswordSubmit());
				}}
				noValidate
				autoComplete="on"
				name="login"
				data-flx="auth.flow.identifier-first.password-form"
			>
				{identity === null ? null : (
					<div className={authStepStyles.columnHead} data-flx="auth.flow.identifier-first.password-intro">
						<h2 className={authStepStyles.columnTitle} data-flx="auth.flow.identifier-first.password-intro.title">
							{heading}
						</h2>
						{chip}
					</div>
				)}
				<input
					type="email"
					name="email"
					autoComplete="username"
					value={step.email}
					readOnly
					tabIndex={-1}
					aria-hidden="true"
					className={sharedStyles.visuallyHidden}
					data-flx="auth.flow.identifier-first.hidden-email"
				/>
				<div className={sharedStyles.fieldStack} data-flx="auth.flow.identifier-first.password-group">
					<div className={sharedStyles.authPasswordField} data-flx="auth.flow.identifier-first.password-field">
						<FormField
							key={fieldRevision}
							id={`${fieldId}-password`}
							name="password"
							type="password"
							autoComplete={creating ? 'new-password' : 'current-password'}
							passwordrules={creating ? PASSWORD_RULES_ATTRIBUTE : undefined}
							enterKeyHint="done"
							autoFocus
							data-step-focus="true"
							required
							label={i18n._(PASSWORD_DESCRIPTOR)}
							value={password}
							onChange={(value) => {
								setPassword(value);
								if (error !== null && (!creating || passwordMeetsLengthRules(value))) setError(null);
							}}
							onKeyDown={trackCapsLock}
							onKeyUp={trackCapsLock}
							onBlur={() => setCapsLock(false)}
							onFocus={(event) => event.currentTarget.scrollIntoView({block: 'nearest'})}
							aria-describedby={creating ? rulesId : undefined}
							error={shownError ?? undefined}
							inputRef={fieldRef}
							data-flx="auth.flow.identifier-first.form-field.password"
						/>
					</div>
					{capsLock ? (
						<p className={styles.capsLock} role="status" data-flx="auth.flow.identifier-first.caps-lock">
							{i18n._(CAPS_LOCK_ON_DESCRIPTOR)}
						</p>
					) : null}
					{creating ? (
						<PasswordRules id={rulesId} value={password} data-flx="auth.flow.identifier-first.password-rules" />
					) : null}
				</div>
				{status}
				{creating ? (
					<RegistrationLegalNotice
						config={consentConfig}
						data-flx="auth.flow.identifier-first.auth-identifier-first-step.registration-legal-notice--2"
					/>
				) : null}
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={submitting}
							disabled={rateLimitNotice !== null}
							data-flx="auth.flow.identifier-first.button.password-submit"
						>
							{i18n._(creating ? CREATE_ACCOUNT_DESCRIPTOR : SIGN_IN_DESCRIPTOR)}
						</Button>
					}
					secondary={forgotLink ?? backAction}
					data-flx="auth.flow.identifier-first.password-actions"
				/>
			</form>
		</AuthStep>
	);
}

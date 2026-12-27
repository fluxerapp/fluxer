// SPDX-License-Identifier: AGPL-3.0-or-later

import {NEW_CODE_SENT_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import type {AccountEntryResult} from '@app/features/auth/commands/AccountEntryCommands';
import * as AccountEntryCommands from '@app/features/auth/commands/AccountEntryCommands';
import {rateLimitRetrySeconds} from '@app/features/auth/flow/AuthFormStatus';
import {AuthActions, AuthStep, type AuthStepDirection, authStepStyles} from '@app/features/auth/flow/AuthStep';
import {isExpiredSignInTicket} from '@app/features/auth/flow/AuthTicketRetry';
import {EmailCodeField} from '@app/features/auth/flow/EmailCodeField';
import type {
	AuthIdentifierFirstStepProps,
	AuthStepFailure,
	AuthStepRunner,
} from '@app/features/auth/flow/identifier_first/AuthIdentifierFirstStep';
import styles from '@app/features/auth/flow/identifier_first/AuthIdentifierFirstStep.module.css';
import {isProfileRejection} from '@app/features/auth/flow/identifier_first/AuthIdentifierProfileStep';
import {type IdentifierStep, isCompleteEmailCode} from '@app/features/auth/flow/identifier_first/IdentifierFirstState';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {
	type RegistrationLegalConsentConfig,
	RegistrationLegalNotice,
} from '@app/features/auth/flow/RegistrationLegalNotice';
import {formatCountdown} from '@app/features/auth/hooks/useResendCooldown';
import {
	BACK_DESCRIPTOR,
	CREATE_ACCOUNT_DESCRIPTOR,
	SIGN_IN_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {failureCode} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {makeAutoObservable} from 'mobx';
import {observer} from 'mobx-react-lite';
import {type ReactNode, useId, useRef, useState} from 'react';

const WRONG_CODE_DESCRIPTOR = msg({
	message: "That code isn't right. Check the latest email.",
	comment: 'Error under the email code field when the code is wrong.',
});
const ENTER_THE_CODE_DESCRIPTOR = msg({
	message: 'Enter the 6-digit code from the email.',
	comment: 'Error under the email code field when fewer than 6 digits were typed.',
});
const CHECK_YOUR_EMAIL_DESCRIPTOR = msg({
	message: 'Check your email',
	comment: 'Heading of the sign-in and sign-up step where people type the code we emailed them.',
});
const ENTER_CODE_DESCRIPTOR = msg({
	message: 'We emailed you a 6-digit code.',
	comment: 'Text under the heading of the email code step when the code lifetime is unknown.',
});
const ENTER_CODE_LIFETIME_DESCRIPTOR = msg({
	message:
		'We emailed you a 6-digit\u00a0code that expires in {minutes, plural, one {#\u00a0minute} other {#\u00a0minutes}}.',
	comment: 'Text under the heading of the email code step. minutes is how long the emailed code stays valid.',
});

export type CodeDeliveryRequest = Pick<Extract<IdentifierStep, {kind: 'code'}>, 'email' | 'ticket' | 'existingAccount'>;

export class IdentifierCodeDraft {
	code = '';
	status: string | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	setCode(value: string): void {
		this.code = value;
	}

	setStatus(value: string | null): void {
		this.status = value;
	}
}

interface AuthIdentifierCodeStepProps extends Pick<AuthIdentifierFirstStepProps, 'runtimeSnapshot' | 'inviteCode'> {
	readonly step: Extract<IdentifierStep, {kind: 'code'}>;
	readonly draft: IdentifierCodeDraft;
	readonly registrationUrlCode: string | null;
	readonly chip: ReactNode;
	readonly progress: {readonly current: number; readonly total: number} | null;
	readonly direction: AuthStepDirection;
	readonly onBack: () => void;
	readonly onEdit: () => void;
	readonly consentConfig: RegistrationLegalConsentConfig;
	readonly error: string | null;
	readonly submitting: boolean;
	readonly rateLimitNotice: string | null;
	readonly resendSeconds: number;
	readonly status: ReactNode;
	readonly run: AuthStepRunner;
	readonly finishEntry: (result: AccountEntryResult) => Promise<void>;
	readonly sendCode: (request: CodeDeliveryRequest) => Promise<void>;
	readonly profile: AccountEntryCommands.NewAccountProfile | null;
	readonly onProfileRejected: (error: unknown) => void;
}

function classifyCodeFailure(caught: unknown, wrongCode: string): AuthStepFailure | null {
	if (failureCode(caught) === APIErrorCodes.INVALID_SIGN_IN_CODE) return {field: wrongCode};
	if (failureCode(caught) === APIErrorCodes.SIGN_IN_CODE_EXPIRED || isExpiredSignInTicket(caught)) {
		return {status: {kind: 'code_expired'}};
	}
	if (rateLimitRetrySeconds(caught) !== null) return {status: {kind: 'too_many_codes'}};
	return null;
}

export const AuthIdentifierCodeStep = observer(function AuthIdentifierCodeStep({
	runtimeSnapshot,
	inviteCode,
	step,
	draft,
	registrationUrlCode,
	chip,
	progress,
	direction,
	onBack,
	onEdit,
	consentConfig,
	error,
	submitting,
	rateLimitNotice,
	resendSeconds,
	status,
	run,
	finishEntry,
	sendCode,
	profile,
	onProfileRejected,
}: AuthIdentifierCodeStepProps) {
	const {i18n} = useLingui();
	const hintId = useId();
	const autoSubmitted = useRef<string | null>(null);
	const [localError, setLocalError] = useState<string | null>(null);
	const {code, status: resendStatus, setCode, setStatus} = draft;
	const signingUp = step.purpose === 'sign_up';
	const wrongCode = i18n._(WRONG_CODE_DESCRIPTOR);

	const verify = (value: string) => {
		const {ticket, purpose} = step;
		const signUpProfile = purpose === 'sign_up' ? profile : null;
		void run(
			async () => {
				let result: AccountEntryResult;
				try {
					result = await AccountEntryCommands.verifyEmailCode({
						ticket,
						code: value,
						consent: purpose === 'sign_up',
						inviteCode,
						registrationUrlCode,
						profile: signUpProfile,
						snapshot: runtimeSnapshot,
					});
				} catch (caught) {
					if (signUpProfile === null || !isProfileRejection(caught)) throw caught;
					onProfileRejected(caught);
					return;
				}
				await finishEntry(result);
			},
			(caught) => classifyCodeFailure(caught, wrongCode),
		);
	};

	const handleAutoSubmit = (value: string) => {
		if (signingUp || submitting || rateLimitNotice !== null || autoSubmitted.current === value) return;
		autoSubmitted.current = value;
		setLocalError(null);
		verify(value);
	};

	const handleResend = () => {
		const {email: address, ticket, existingAccount} = step;
		void run(async () => {
			await sendCode({email: address, ticket, existingAccount});
			setStatus(i18n._(NEW_CODE_SENT_DESCRIPTOR));
		});
	};

	const shownError = localError ?? error;
	const countdown = formatCountdown(resendSeconds);

	const resendControl =
		resendSeconds > 0 ? (
			<Trans comment="Hint under the email code boxes while a new code cannot be sent yet. countdown is a time like 0:29. The words inside the tag stay on one line.">
				Didn't get it? Check spam, or{' '}
				<span className={authStepStyles.nowrap} data-flx="auth.flow.identifier-first.auth-identifier-code-step.span">
					resend in {countdown}
				</span>
				.
			</Trans>
		) : (
			<Trans comment="Hint under the email code boxes once a new code can be sent. The button sends a new code.">
				Didn't get it? Check spam, or{' '}
				<QuietButton
					inline
					disabled={submitting || rateLimitNotice !== null}
					onClick={handleResend}
					data-flx="auth.flow.identifier-first.auth-identifier-first-step.quiet-button.resend"
				>
					send a new code
				</QuietButton>
				.
			</Trans>
		);

	return (
		<AuthStep
			title={i18n._(CHECK_YOUR_EMAIL_DESCRIPTOR)}
			progress={progress}
			chip={chip}
			subtitle={
				step.codeLifetimeMinutes === null
					? i18n._(ENTER_CODE_DESCRIPTOR)
					: i18n._(ENTER_CODE_LIFETIME_DESCRIPTOR, {minutes: step.codeLifetimeMinutes})
			}
			direction={direction}
			data-flx="auth.flow.identifier-first.code-step"
		>
			<form
				onSubmit={(event) => {
					event.preventDefault();
					if (submitting) return;
					if (!isCompleteEmailCode(code)) {
						setLocalError(i18n._(ENTER_THE_CODE_DESCRIPTOR));
						return;
					}
					setLocalError(null);
					verify(code);
				}}
				noValidate
				data-flx="auth.flow.identifier-first.code-form"
			>
				<EmailCodeField
					value={code}
					error={shownError}
					disabled={submitting}
					describedBy={hintId}
					onChange={(value) => {
						setLocalError(null);
						if (error !== null) onEdit();
						setCode(value);
					}}
					onComplete={signingUp ? undefined : handleAutoSubmit}
					onReset={() => setCode('')}
					data-flx="auth.flow.identifier-first.email-code-field"
				/>
				<p id={hintId} className={styles.hint} dir="auto" data-flx="auth.flow.identifier-first.code-hint">
					{resendControl}
				</p>
				{resendStatus === null ? null : (
					<p className={styles.hint} role="status" data-flx="auth.flow.identifier-first.resend-status">
						{resendStatus}
					</p>
				)}
				{status}
				{signingUp ? (
					<RegistrationLegalNotice
						config={consentConfig}
						data-flx="auth.flow.identifier-first.auth-identifier-first-step.registration-legal-notice"
					/>
				) : null}
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={submitting}
							disabled={rateLimitNotice !== null}
							data-flx="auth.flow.identifier-first.button.verify-code"
						>
							{i18n._(signingUp ? CREATE_ACCOUNT_DESCRIPTOR : SIGN_IN_DESCRIPTOR)}
						</Button>
					}
					secondary={
						<QuietButton onClick={onBack} data-flx="auth.flow.identifier-first.code-step.back">
							{i18n._(BACK_DESCRIPTOR)}
						</QuietButton>
					}
					data-flx="auth.flow.identifier-first.code-actions"
				/>
			</form>
		</AuthStep>
	);
});

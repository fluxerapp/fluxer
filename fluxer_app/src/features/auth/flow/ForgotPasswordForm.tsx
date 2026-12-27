// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import {USE_A_DIFFERENT_EMAIL_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import FormField from '@app/features/auth/flow/AuthFormField';
import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import {AuthActions, AuthNote, AuthStep, authStepStyles as stepStyles} from '@app/features/auth/flow/AuthStep';
import {ReadbackAddress} from '@app/features/auth/flow/EmailReadback';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {RESET_LINK_RESEND_COOLDOWN_MS, useForgotPasswordForm} from '@app/features/auth/flow/useForgotPasswordForm';
import {type StepTitleChangeHandler, useReportStepTitle} from '@app/features/auth/flow/useReportStepTitle';
import {formatCountdown, useResendCooldown} from '@app/features/auth/hooks/useResendCooldown';
import {EMAIL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {Button} from '@app/features/ui/button/Button';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {type ReactNode, useState} from 'react';

const CHECK_YOUR_EMAIL_DESCRIPTOR = msg({
	message: 'Check your email',
	comment: 'Heading shown after a password reset link was requested.',
});

const RESET_YOUR_PASSWORD_DESCRIPTOR = msg({
	message: 'Reset your password',
	comment: 'Heading of the screen where people ask for a password reset link.',
});
const RESET_HINT_DESCRIPTOR = msg({
	message: "We'll email you a link to reset it.",
	comment: 'Text under the heading of the screen where people ask for a password reset link.',
});
const SEND_LINK_DESCRIPTOR = msg({
	message: 'Send link',
	comment: 'Primary button on the password reset request screen. It emails a reset link.',
});

interface ForgotPasswordFormProps {
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
	readonly sentPrimaryAction?: ReactNode;
	readonly formSecondaryAction?: ReactNode;
	readonly renderContainer?: (children: ReactNode, isSent: boolean) => ReactNode;
	readonly onStepTitleChange?: StepTitleChangeHandler | null;
}

export const ForgotPasswordForm = observer(function ForgotPasswordForm({
	runtimeSnapshot,
	sentPrimaryAction = null,
	formSecondaryAction = null,
	renderContainer,
	onStepTitleChange = null,
}: ForgotPasswordFormProps) {
	const {i18n} = useLingui();
	const {form, emailId, sentTo, sentAt, sendAgain, chooseDifferentEmail, resendError} = useForgotPasswordForm(
		instanceTargetFromSnapshot(runtimeSnapshot),
	);
	const [resending, setResending] = useState(false);
	const cooldownSeconds = useResendCooldown(sentAt === null ? null : sentAt + RESET_LINK_RESEND_COOLDOWN_MS);
	const isSent = sentTo !== null;
	const title = i18n._(isSent ? CHECK_YOUR_EMAIL_DESCRIPTOR : RESET_YOUR_PASSWORD_DESCRIPTOR);
	useReportStepTitle(onStepTitleChange, title);
	const showTitle = onStepTitleChange == null;
	if (sentTo !== null) {
		const countdown = formatCountdown(cooldownSeconds);
		const content = (
			<AuthStep
				title={title}
				showTitle={showTitle}
				subtitle={
					<Trans comment="Shown after a password reset link was requested. <0/> is the address that was typed. The same text shows whether or not an account uses it.">
						If <ReadbackAddress email={sentTo} data-flx="auth.forgot-password-page.sent-to" /> has an account, we sent a
						link. It expires in 1&nbsp;hour.
					</Trans>
				}
				subtitleRole="status"
				focusHeading
				data-flx="auth.forgot-password-page.sent"
			>
				<AuthNote data-flx="auth.forgot-password-page.resend-line">
					{cooldownSeconds > 0 ? (
						<Trans comment="Shown on the reset link sent screen while another link cannot be sent yet. countdown is a time like 0:59. The words inside the tag stay on one line.">
							Didn't get it? Check spam, or{' '}
							<span className={stepStyles.nowrap} data-flx="auth.flow.forgot-password-form.span">
								resend in {countdown}
							</span>
							.
						</Trans>
					) : (
						<Trans comment="Shown on the reset link sent screen once the link can be sent again. The text button sends it again.">
							Didn't get it? Check spam, or{' '}
							<QuietButton
								inline
								disabled={resending}
								onClick={() => {
									setResending(true);
									void sendAgain().finally(() => setResending(false));
								}}
								data-flx="auth.forgot-password-page.button.send-again"
							>
								send it again
							</QuietButton>
							.
						</Trans>
					)}
				</AuthNote>
				<AuthFormStatus message={resendError} data-flx="auth.forgot-password-page.resend-status" />
				<AuthActions
					primary={sentPrimaryAction}
					secondary={
						<QuietButton onClick={chooseDifferentEmail} data-flx="auth.forgot-password-page.button.different-email">
							{i18n._(USE_A_DIFFERENT_EMAIL_DESCRIPTOR)}
						</QuietButton>
					}
					data-flx="auth.forgot-password-page.sent-actions"
				/>
			</AuthStep>
		);
		return renderContainer ? renderContainer(content, true) : content;
	}
	const content = (
		<AuthStep
			title={title}
			showTitle={showTitle}
			subtitle={i18n._(RESET_HINT_DESCRIPTOR)}
			data-flx="auth.forgot-password-page.form-step"
		>
			<form onSubmit={form.handleSubmit} noValidate data-flx="auth.forgot-password-page.form.submit">
				<FormField
					id={emailId}
					name="email"
					type="email"
					inputMode="email"
					autoComplete="username"
					autoCapitalize="none"
					autoCorrect="off"
					spellCheck={false}
					enterKeyHint="send"
					autoFocus
					required
					label={i18n._(EMAIL_DESCRIPTOR)}
					value={form.getValue('email')}
					onChange={(value) => form.setValue('email', value)}
					error={form.getError('email')}
					data-flx="auth.forgot-password-page.form-field.set-value.email"
				/>
				<AuthActions
					primary={
						<Button type="submit" submitting={form.isSubmitting} data-flx="auth.forgot-password-page.button.submit">
							{i18n._(SEND_LINK_DESCRIPTOR)}
						</Button>
					}
					secondary={formSecondaryAction}
					data-flx="auth.forgot-password-page.form-actions"
				/>
			</form>
		</AuthStep>
	);
	return renderContainer ? renderContainer(content, false) : content;
});

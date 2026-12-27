// SPDX-License-Identifier: AGPL-3.0-or-later

import {AuthActions, AuthNote} from '@app/features/auth/flow/AuthStep';
import {EmailCodeField} from '@app/features/auth/flow/EmailCodeField';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {
	CONTINUE_DESCRIPTOR,
	MINUTES_DURATION_PLURAL_DESCRIPTOR,
	SECONDS_DURATION_PLURAL_DESCRIPTOR,
	VERIFICATION_CODE_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import styles from '@app/features/moderation/components/pages/ReportPage.module.css';
import {ReportStepFrame} from '@app/features/moderation/components/report/ReportStepFrame';
import {Button} from '@app/features/ui/button/Button';
import type {I18n} from '@lingui/core';
import {Trans, useLingui} from '@lingui/react/macro';
import type React from 'react';

const VERIFICATION_CODE_LENGTH = 8;

function cooldownInSeconds(seconds: number): boolean {
	return seconds <= 60;
}

export function formatCooldownDuration(i18n: I18n, seconds: number): string {
	if (cooldownInSeconds(seconds)) return i18n._(SECONDS_DURATION_PLURAL_DESCRIPTOR, {seconds});
	return i18n._(MINUTES_DURATION_PLURAL_DESCRIPTOR, {minutes: Math.ceil(seconds / 60)});
}

interface Props {
	email: string;
	verified: boolean;
	verificationCode: string;
	errorMessage: string | null;
	isVerifying: boolean;
	isResending: boolean;
	resendCooldownSeconds: number;
	onChangeEmail: () => void;
	onResend: () => void;
	onVerify: () => void;
	onCodeChange: (value: string) => void;
}

export const ReportStepVerification: React.FC<Props> = ({
	email,
	verified,
	verificationCode,
	errorMessage,
	isVerifying,
	isResending,
	resendCooldownSeconds,
	onChangeEmail,
	onResend,
	onVerify,
	onCodeChange,
}) => {
	const {i18n} = useLingui();
	const countdown = `${Math.floor(resendCooldownSeconds / 60)}:${String(resendCooldownSeconds % 60).padStart(2, '0')}`;
	const resendLine =
		resendCooldownSeconds > 0 ? (
			<Trans comment="Hint under the code field on the report page while a new code cannot be sent yet. countdown is a time like 0:29.">
				Didn't get it? Check spam, or resend in {countdown}.
			</Trans>
		) : (
			<Trans comment="Hint under the code field on the report page once a new code can be sent. The button sends a new code.">
				Didn't get it? Check spam, or{' '}
				<QuietButton
					inline
					disabled={isResending || isVerifying}
					onClick={onResend}
					data-flx="moderation.report.report-step-verification.button.resend"
				>
					send a new code
				</QuietButton>
				.
			</Trans>
		);
	return (
		<ReportStepFrame
			title={<Trans>Enter verification code</Trans>}
			subtitle={<Trans>We emailed a code to {email}.</Trans>}
			data-flx="moderation.report.report-step-verification.card"
		>
			<form
				className={styles.form}
				onSubmit={(e) => {
					e.preventDefault();
					onVerify();
				}}
				data-flx="moderation.report.report-step-verification.form.prevent-default"
			>
				<EmailCodeField
					label={i18n._(VERIFICATION_CODE_DESCRIPTOR)}
					length={VERIFICATION_CODE_LENGTH}
					alphanumeric
					value={verificationCode.replace(/-/g, '')}
					onChange={onCodeChange}
					error={errorMessage}
					disabled={verified || isVerifying}
					data-flx="moderation.report.report-step-verification.email-code-field.code-change"
				/>
				{verified ? null : (
					<AuthNote data-flx="moderation.report.report-step-verification.resend">{resendLine}</AuthNote>
				)}
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={isVerifying}
							data-flx="moderation.report.report-step-verification.action-button.submit"
						>
							{verified ? i18n._(CONTINUE_DESCRIPTOR) : <Trans>Verify code</Trans>}
						</Button>
					}
					secondary={
						<QuietButton
							onClick={onChangeEmail}
							data-flx="moderation.report.report-step-verification.link-button.change-email"
						>
							<Trans>Change email</Trans>
						</QuietButton>
					}
					data-flx="moderation.report.report-step-verification.actions"
				/>
			</form>
		</ReportStepFrame>
	);
};

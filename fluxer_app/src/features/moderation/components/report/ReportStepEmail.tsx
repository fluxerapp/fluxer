// SPDX-License-Identifier: AGPL-3.0-or-later

import {AuthActions} from '@app/features/auth/flow/AuthStep';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {formatCountdown} from '@app/features/auth/hooks/useResendCooldown';
import {
	BACK_DESCRIPTOR,
	CONTINUE_DESCRIPTOR,
	EMAIL_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import styles from '@app/features/moderation/components/pages/ReportPage.module.css';
import {ReportStepFrame} from '@app/features/moderation/components/report/ReportStepFrame';
import {Button} from '@app/features/ui/button/Button';
import {Input} from '@app/features/ui/components/form/FormInput';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import type React from 'react';
import {useRef, useState} from 'react';

const ENTER_A_VALID_EMAIL_DESCRIPTOR = msg({
	message: 'Enter a valid email address.',
	comment: 'Error under the email field on the report page when the address is not a valid email.',
});

const TOO_MANY_CODES_DESCRIPTOR = msg({
	message: 'Too many codes sent.',
	comment:
		'Error under the email field on the report page when too many codes were sent. The button under it counts down until another code can be sent.',
});

interface Props {
	email: string;
	errorMessage: string | null;
	errorIsRateLimit: boolean;
	isSending: boolean;
	verified: boolean;
	resendCooldownSeconds: number;
	onEmailChange: (value: string) => void;
	onSubmit: () => void;
	onBack: () => void;
}

export const ReportStepEmail: React.FC<Props> = ({
	email,
	errorMessage,
	errorIsRateLimit,
	isSending,
	verified,
	resendCooldownSeconds,
	onEmailChange,
	onSubmit,
	onBack,
}) => {
	const {i18n} = useLingui();
	const [formatError, setFormatError] = useState(false);
	const normalizedEmail = email.trim();
	const emailLooksValid = normalizedEmail.length > 0 && /^[^\s@]+@[^\s@]+\.[^\s@]+$/.test(normalizedEmail);
	const coolingDown = !verified && resendCooldownSeconds > 0;
	const inputRef = useRef<HTMLInputElement>(null);
	const fieldError = errorIsRateLimit && coolingDown ? i18n._(TOO_MANY_CODES_DESCRIPTOR) : errorMessage;
	const countdown = formatCountdown(resendCooldownSeconds);
	let submitLabel: React.ReactNode = <Trans>Send verification code</Trans>;
	if (verified) {
		submitLabel = i18n._(CONTINUE_DESCRIPTOR);
	} else if (coolingDown) {
		submitLabel = (
			<Trans comment="Main button on the report email step while a new code cannot be sent yet. countdown is a time like 4:59.">
				Send code in {countdown}
			</Trans>
		);
	}
	return (
		<ReportStepFrame
			title={<Trans>Confirm your email</Trans>}
			subtitle={<Trans>We'll send a short code to confirm you can receive updates about this report.</Trans>}
			data-flx="moderation.report.report-step-email.card"
		>
			<form
				className={styles.form}
				noValidate
				onSubmit={(e) => {
					e.preventDefault();
					if (!emailLooksValid) {
						setFormatError(true);
						inputRef.current?.focus();
						return;
					}
					onSubmit();
				}}
				data-flx="moderation.report.report-step-email.form.prevent-default"
			>
				<Input
					label={i18n._(EMAIL_DESCRIPTOR)}
					type="email"
					dir="ltr"
					value={email}
					onChange={(e) => {
						setFormatError(false);
						onEmailChange(e.target.value);
					}}
					autoComplete="email"
					ref={inputRef}
					error={formatError ? i18n._(ENTER_A_VALID_EMAIL_DESCRIPTOR) : fieldError}
					data-flx="moderation.report.report-step-email.input.email-change"
				/>
				<AuthActions
					primary={
						<Button
							type="submit"
							disabled={isSending || coolingDown}
							submitting={isSending}
							data-flx="moderation.report.report-step-email.action-button.submit"
						>
							{submitLabel}
						</Button>
					}
					secondary={
						<QuietButton
							onClick={onBack}
							disabled={isSending}
							data-flx="moderation.report.report-step-email.action-button.back"
						>
							{i18n._(BACK_DESCRIPTOR)}
						</QuietButton>
					}
					data-flx="moderation.report.report-step-email.actions"
				/>
			</form>
		</ReportStepFrame>
	);
};

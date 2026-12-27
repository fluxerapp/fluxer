// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UseFormReturn} from '@app/features/app/hooks/useForm';
import {useForm} from '@app/features/app/hooks/useForm';
import {EMAIL_FORMAT_DESCRIPTOR, ENTER_YOUR_EMAIL_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {rateLimitRetrySeconds} from '@app/features/auth/flow/AuthFormStatus';
import {looksLikeEmail} from '@app/features/auth/flow/identifier_first/IdentifierFirstState';
import {readRememberedAuthEmail, rememberAuthEmail} from '@app/features/auth/flow/RememberedAuthEmail';
import {getAuthErrorMessage} from '@app/features/auth/hooks/useAuthForm';
import {formatRateLimitDuration} from '@app/features/i18n/utils/RateLimitDuration';
import type {InstanceHTTPTarget} from '@app/features/platform/transport/InstanceHTTP';
import {failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {useCallback, useId, useState} from 'react';

const TOO_MANY_RESET_REQUESTS_DESCRIPTOR = msg({
	message: 'Too many requests. Try again in {duration}.',
	comment:
		'Error under the email field of the forgot password form after too many reset requests. duration is a short localized length of time, such as "2 minutes".',
});
const DOMAIN_CANNOT_RECEIVE_MAIL_DESCRIPTOR = msg({
	message: "{domain} can't receive email. Check the address.",
	comment: 'Error under the email field of the forgot password form. domain is the part of the address after the @.',
});

export const RESET_LINK_RESEND_COOLDOWN_MS = 60_000;

export interface ForgotPasswordFormState {
	readonly form: UseFormReturn;
	readonly emailId: string;
	readonly sentTo: string | null;
	readonly sentAt: number | null;
	readonly sendAgain: () => Promise<void>;
	readonly chooseDifferentEmail: () => void;
	readonly resendError: string | null;
}

function describeResetRequestFailure(error: unknown, email: string, i18n: I18n): string {
	const retry = rateLimitRetrySeconds(error);
	if (retry !== null) {
		return i18n._(TOO_MANY_RESET_REQUESTS_DESCRIPTOR, {duration: formatRateLimitDuration(i18n, retry)});
	}
	const domainFault = (failureValidationErrors(error) ?? []).some(
		(fault) => fault.code === ValidationErrorCodes.EMAIL_DOMAIN_CANNOT_RECEIVE_MAIL,
	);
	if (domainFault) {
		const domain = email.slice(email.lastIndexOf('@') + 1);
		return i18n._(DOMAIN_CANNOT_RECEIVE_MAIL_DESCRIPTOR, {domain});
	}
	return getAuthErrorMessage(error, i18n);
}

export function emailFormatProblem(value: string, i18n: I18n): string | null {
	const trimmed = value.trim();
	if (trimmed.length === 0) return i18n._(ENTER_YOUR_EMAIL_DESCRIPTOR);
	if (!looksLikeEmail(trimmed)) return i18n._(EMAIL_FORMAT_DESCRIPTOR);
	return null;
}

export function useForgotPasswordForm(target: InstanceHTTPTarget): ForgotPasswordFormState {
	const {i18n} = useLingui();
	const emailId = useId();
	const [sentTo, setSentTo] = useState<string | null>(null);
	const [sentAt, setSentAt] = useState<number | null>(null);
	const [resendError, setResendError] = useState<string | null>(null);
	const focusEmailField = () => document.getElementById(emailId)?.focus({preventScroll: true});
	const form = useForm({
		initialValues: {email: readRememberedAuthEmail() ?? ''},
		onSubmit: async (submission) => {
			const email = submission.getValue('email').trim();
			const problem = emailFormatProblem(email, i18n);
			if (problem !== null) {
				form.setError('email', problem);
				focusEmailField();
				return;
			}
			rememberAuthEmail(email);
			try {
				await AuthenticationCommands.forgotPassword(email, target);
				if (!submission.isCurrent()) {
					return;
				}
				setResendError(null);
				setSentTo(email);
				setSentAt(Date.now());
			} catch (error) {
				if (!submission.isCurrent()) {
					return;
				}
				form.setError('email', describeResetRequestFailure(error, email, i18n));
				focusEmailField();
			}
		},
	});
	const sendAgain = useCallback(async () => {
		if (sentTo === null) return;
		try {
			await AuthenticationCommands.forgotPassword(sentTo, target);
			setResendError(null);
			setSentAt(Date.now());
		} catch (error) {
			setResendError(describeResetRequestFailure(error, sentTo, i18n));
		}
	}, [i18n, sentTo, target]);
	const chooseDifferentEmail = useCallback(() => {
		setSentTo(null);
		setSentAt(null);
		setResendError(null);
	}, []);
	return {form, emailId, sentTo, sentAt, sendAgain, chooseDifferentEmail, resendError};
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {type FormSubmission, type UseFormReturn, useForm} from '@app/features/app/hooks/useForm';
import {showAccountRestriction} from '@app/features/auth/commands/AuthenticationCommands';
import {
	formatRateLimitDuration,
	RATE_LIMITED_DURATION_BODY_DESCRIPTOR,
} from '@app/features/i18n/utils/RateLimitDuration';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {
	failureMessage,
	failureRetryAfterSeconds,
	failureValidationErrors,
} from '@app/features/platform/utils/ResponseInspection';
import {HttpStatus} from '@fluxer/constants/src/HttpConstants';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {useState} from 'react';

const SOMETHING_WENT_WRONG_DESCRIPTOR = msg({
	message: 'Something went wrong on our side. Try again in a moment.',
	comment: 'Error on a sign-in or sign-up form when the server failed without saying why.',
});
const COULD_NOT_CONNECT_DESCRIPTOR = msg({
	message: "Couldn't connect. Check your connection.",
	comment: 'Error on a sign-in or sign-up form when the request did not reach the server.',
});

type AuthFormSubmitResult = false | undefined;

interface UseAuthFormOptions {
	initialValues: Record<string, string>;
	onSubmit: (values: Record<string, string>) => Promise<AuthFormSubmitResult>;
	redirectPath?: string;
	firstFieldName?: string;
	rateLimitAsFormError?: boolean;
}

interface ApplyAuthFormErrorsRequest {
	error: unknown;
	form: UseFormReturn;
	i18n: I18n;
	firstFieldName: string | undefined;
	rateLimitAsFormError: boolean;
	setError: (error: string | null) => void;
	setFieldErrors: (errors: ReadonlyMap<string, string> | null) => void;
}

const collectSubmittedValues = (
	submission: FormSubmission,
	initialValues: Record<string, string>,
): Record<string, string> => {
	const values: Record<string, string> = {};
	for (const fieldName of Object.keys(initialValues)) {
		values[fieldName] = submission.getValue(fieldName);
	}
	return values;
};
const collectFieldErrors = (
	violations: ReadonlyArray<{path: string; message: string}>,
): ReadonlyMap<string, string> => {
	const fieldErrors = new Map<string, string>();
	for (const {path, message} of violations) {
		const existingMessage = fieldErrors.get(path);
		fieldErrors.set(path, existingMessage ? `${existingMessage} ${message}` : message);
	}
	return fieldErrors;
};
const applyAuthFormErrors = ({
	error,
	form,
	i18n,
	firstFieldName,
	rateLimitAsFormError,
	setError,
	setFieldErrors,
}: ApplyAuthFormErrorsRequest): void => {
	if (showAccountRestriction(error)) {
		return;
	}
	const fieldViolations = failureValidationErrors(error) ?? [];
	if (fieldViolations.length > 0) {
		const fieldErrors = collectFieldErrors(fieldViolations);
		setFieldErrors(fieldErrors);
		form.setErrors(fieldErrors);
		return;
	}
	const message = getAuthErrorMessage(error, i18n);
	const rateLimited = error instanceof HttpError && error.status === HttpStatus.TOO_MANY_REQUESTS;
	if (!firstFieldName || (rateLimited && rateLimitAsFormError)) {
		setError(message);
		return;
	}
	const fieldErrors = new Map([[firstFieldName, message]]);
	setFieldErrors(fieldErrors);
	form.setErrors(fieldErrors);
};

export function useAuthForm({
	initialValues,
	onSubmit,
	redirectPath,
	firstFieldName,
	rateLimitAsFormError = false,
}: UseAuthFormOptions) {
	const {i18n} = useLingui();
	const [error, setError] = useState<string | null>(null);
	const [fieldErrors, setFieldErrors] = useState<ReadonlyMap<string, string> | null>(null);
	const form = useForm({
		initialValues,
		onSubmit: async (submission) => {
			setError(null);
			setFieldErrors(null);
			try {
				const shouldRedirect = await onSubmit(collectSubmittedValues(submission, initialValues));
				if (!submission.isCurrent()) {
					return;
				}
				if (shouldRedirect !== false && redirectPath) {
					RouterUtils.replaceWith(redirectPath);
				}
			} catch (err) {
				if (!submission.isCurrent()) {
					return;
				}
				applyAuthFormErrors({
					error: err,
					form,
					i18n,
					firstFieldName,
					rateLimitAsFormError,
					setError,
					setFieldErrors,
				});
			}
		},
	});
	return {
		form,
		isLoading: form.isSubmitting,
		error,
		fieldErrors,
	};
}

export function isConnectionFailure(error: unknown): boolean {
	if (error instanceof TypeError) return true;
	return error instanceof Error && (error.name === 'TimeoutError' || error.message === 'Network error during request');
}

export const getAuthErrorMessage = (error: unknown, i18n: I18n): string => {
	const fieldMessage = failureValidationErrors(error)?.[0]?.message;
	if (fieldMessage) {
		return fieldMessage;
	}
	const retryAfterSeconds =
		error instanceof HttpError && error.status === HttpStatus.TOO_MANY_REQUESTS
			? failureRetryAfterSeconds(error)
			: undefined;
	if (retryAfterSeconds != null && retryAfterSeconds > 0) {
		return i18n._(RATE_LIMITED_DURATION_BODY_DESCRIPTOR, {duration: formatRateLimitDuration(i18n, retryAfterSeconds)});
	}
	const message = failureMessage(error);
	if (message) {
		return message;
	}
	if (error instanceof HttpError) {
		return i18n._(SOMETHING_WENT_WRONG_DESCRIPTOR);
	}
	if (isConnectionFailure(error)) {
		return i18n._(COULD_NOT_CONNECT_DESCRIPTOR);
	}
	if (error instanceof Error) {
		return error.message;
	}
	return i18n._(SOMETHING_WENT_WRONG_DESCRIPTOR);
};

export function resolveAuthBannerError(
	error: string | null,
	fieldErrors: ReadonlyMap<string, string> | null | undefined,
	renderedFields: ReadonlySet<string>,
): string | null {
	if (error != null) {
		return error;
	}
	if (fieldErrors == null) {
		return null;
	}
	for (const [fieldName, message] of fieldErrors) {
		if (!renderedFields.has(fieldName)) {
			return message;
		}
	}
	return null;
}

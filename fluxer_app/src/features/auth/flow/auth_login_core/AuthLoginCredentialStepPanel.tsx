// SPDX-License-Identifier: AGPL-3.0-or-later

import {ENTER_YOUR_EMAIL_DESCRIPTOR, OTHER_WAYS_TO_SIGN_IN_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import FormField from '@app/features/auth/flow/AuthFormField';
import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import sharedStyles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {AuthActions, AuthStep, type AuthStepIdentity} from '@app/features/auth/flow/AuthStep';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {
	EMAIL_DESCRIPTOR,
	PASSWORD_DESCRIPTOR,
	USERNAME_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import type React from 'react';
import {type ReactNode, useId, useRef, useState} from 'react';

const USE_EMAIL_AND_PASSWORD_DESCRIPTOR = msg({
	message: 'Use your email and password.',
	comment: 'Text under the heading of the sign-in form that asks for an email and a password.',
});
const USE_USERNAME_AND_PASSWORD_DESCRIPTOR = msg({
	message: 'Use your username and password.',
	comment: 'Text under the heading of the sign-in form that asks for a username and a password.',
});
const USERNAME_WITH_TAG_HINT_DESCRIPTOR = msg({
	message: 'Include your tag, like alex#4821.',
	comment: 'Hint under the username field on the sign-in form of an instance where usernames have tags.',
});
const ENTER_YOUR_USERNAME_DESCRIPTOR = msg({
	message: 'Enter your username.',
	comment: 'Error under the username field on the sign-in form when it was left empty.',
});
const ENTER_YOUR_PASSWORD_DESCRIPTOR = msg({
	message: 'Enter your password.',
	comment: 'Error under the password field when it was left empty.',
});

type EmptyField = 'identifier' | 'password';

export interface AuthFormControllerLike {
	handleSubmit: (event: React.SubmitEvent<HTMLFormElement>) => void;
	getValue: (name: string) => string;
	setValue: (name: string, value: string) => void;
	getError: (name: string) => string | null | undefined;
	isSubmitting?: boolean;
}

interface AuthLoginCredentialStepPanelProps {
	readonly disableSubmit?: boolean;
	readonly identity: AuthStepIdentity | null;
	readonly fieldErrors: ReadonlyMap<string, string> | null;
	readonly forgotPasswordLink?: ReactNode;
	readonly identifierField: 'email' | 'login';
	readonly identifierHasTag?: boolean;
	readonly form: AuthFormControllerLike;
	readonly isLoading: boolean;
	readonly showTitle: boolean;
	readonly statusMessage?: string | null;
	readonly submitLabel: ReactNode;
	readonly switchError?: string | null;
	readonly title: ReactNode;
	readonly subtitle: ReactNode | null;
	readonly onOtherWays: (() => void) | null;
}

export function AuthLoginCredentialStepPanel({
	disableSubmit,
	identity,
	fieldErrors,
	forgotPasswordLink,
	identifierField,
	identifierHasTag = false,
	form,
	isLoading,
	showTitle,
	statusMessage,
	submitLabel,
	switchError,
	title,
	subtitle,
	onOtherWays,
}: AuthLoginCredentialStepPanelProps) {
	const {i18n} = useLingui();
	const identifierId = useId();
	const passwordId = useId();
	const hintId = `${identifierId}-hint`;
	const identifierRef = useRef<HTMLInputElement>(null);
	const passwordRef = useRef<HTMLInputElement>(null);
	const [emptyFields, setEmptyFields] = useState<ReadonlySet<EmptyField>>(() => new Set());
	const isPending = isLoading || Boolean(form.isSubmitting);
	const handleSubmit = (event: React.SubmitEvent<HTMLFormElement>) => {
		const missing = new Set<EmptyField>();
		if (form.getValue(identifierField).trim().length === 0) missing.add('identifier');
		if (form.getValue('password').length === 0) missing.add('password');
		if (missing.size > 0) {
			event.preventDefault();
			setEmptyFields(missing);
			(missing.has('identifier') ? identifierRef : passwordRef).current?.focus();
			return;
		}
		setEmptyFields(new Set());
		form.handleSubmit(event);
	};
	const clearEmpty = (field: EmptyField) => {
		if (!emptyFields.has(field)) return;
		const next = new Set(emptyFields);
		next.delete(field);
		setEmptyFields(next);
	};
	const identifierError =
		form.getError(identifierField) ||
		fieldErrors?.get(identifierField) ||
		(emptyFields.has('identifier')
			? i18n._(identifierField === 'email' ? ENTER_YOUR_EMAIL_DESCRIPTOR : ENTER_YOUR_USERNAME_DESCRIPTOR)
			: undefined);
	const passwordError =
		form.getError('password') ||
		fieldErrors?.get('password') ||
		(emptyFields.has('password') ? i18n._(ENTER_YOUR_PASSWORD_DESCRIPTOR) : undefined);
	const showHint = identifierHasTag && !identifierError;
	const otherWays =
		onOtherWays === null ? null : (
			<QuietButton
				onClick={onOtherWays}
				data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.other-ways"
			>
				{i18n._(OTHER_WAYS_TO_SIGN_IN_DESCRIPTOR)}
			</QuietButton>
		);
	const hasForgotLink = forgotPasswordLink != null && forgotPasswordLink !== false;
	return (
		<AuthStep
			media={identity?.media}
			eyebrow={identity?.eyebrow}
			title={identity?.title ?? title}
			showTitle={identity !== null || showTitle}
			subtitle={
				identity === null
					? (subtitle ??
						i18n._(
							identifierField === 'email' ? USE_EMAIL_AND_PASSWORD_DESCRIPTOR : USE_USERNAME_AND_PASSWORD_DESCRIPTOR,
						))
					: identity.meta
			}
			aside={identity?.aside}
			foot={hasForgotLink ? otherWays : null}
			single={identity === null}
			data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel"
		>
			<AuthFormStatus
				message={switchError == null || switchError.length === 0 ? null : switchError}
				data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.notice"
			/>
			<form
				onSubmit={handleSubmit}
				noValidate
				autoComplete="on"
				name="login"
				data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.form"
			>
				<div
					className={sharedStyles.fieldStack}
					data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.identifier-group"
				>
					<FormField
						id={identifierId}
						name={identifierField}
						type={identifierField === 'email' ? 'email' : 'text'}
						autoComplete="username"
						autoCapitalize="none"
						autoCorrect="off"
						enterKeyHint="next"
						spellCheck={false}
						data-step-focus="true"
						required
						label={i18n._(identifierField === 'email' ? EMAIL_DESCRIPTOR : USERNAME_DESCRIPTOR)}
						aria-describedby={showHint ? hintId : undefined}
						value={form.getValue(identifierField)}
						onChange={(value) => {
							clearEmpty('identifier');
							form.setValue(identifierField, value);
						}}
						error={identifierError}
						inputRef={identifierRef}
						data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.identifier"
					/>
					{showHint ? (
						<p
							id={hintId}
							className={sharedStyles.fieldHint}
							data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.identifier-hint"
						>
							{i18n._(USERNAME_WITH_TAG_HINT_DESCRIPTOR)}
						</p>
					) : null}
				</div>
				<FormField
					id={passwordId}
					name="password"
					type="password"
					autoComplete="current-password"
					enterKeyHint="done"
					required
					label={i18n._(PASSWORD_DESCRIPTOR)}
					value={form.getValue('password')}
					onChange={(value) => {
						clearEmpty('password');
						form.setValue('password', value);
					}}
					error={passwordError}
					inputRef={passwordRef}
					data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.password"
				/>
				<AuthFormStatus
					message={statusMessage == null || statusMessage.length === 0 ? null : statusMessage}
					data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.status"
				/>
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={isPending}
							disabled={Boolean(disableSubmit)}
							data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.submit"
						>
							{submitLabel}
						</Button>
					}
					secondary={hasForgotLink ? forgotPasswordLink : otherWays}
					data-flx="auth.flow.auth-login-core.auth-login-credential-step-panel.actions"
				/>
			</form>
		</AuthStep>
	);
}

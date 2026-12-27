// SPDX-License-Identifier: AGPL-3.0-or-later

import {useVisibleInstanceNotice} from '@app/features/app/components/layout/app_layout/nagbars/InstanceNoticeState';
import {
	EMAIL_FORMAT_DESCRIPTOR,
	ENTER_YOUR_EMAIL_DESCRIPTOR,
	OTHER_WAYS_TO_SIGN_IN_DESCRIPTOR,
} from '@app/features/auth/AuthMessageDescriptors';
import FormField from '@app/features/auth/flow/AuthFormField';
import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import {
	AuthActions,
	AuthNote,
	AuthStep,
	type AuthStepDirection,
	authStepStyles,
	hasFinePointer,
} from '@app/features/auth/flow/AuthStep';
import type {AuthIdentifierFirstStepProps} from '@app/features/auth/flow/identifier_first/AuthIdentifierFirstStep';
import {looksLikeEmail} from '@app/features/auth/flow/identifier_first/IdentifierFirstState';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {EMAIL_DESCRIPTOR, NEXT_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {InfoIcon} from '@phosphor-icons/react';
import {type ReactNode, type RefObject, useEffect} from 'react';

const NOTICE_DETAILS_DESCRIPTOR = msg({
	message: 'Details',
	comment: 'Link at the end of a notice from the server admin on the sign-in screen. Opens the page the admin added.',
});

interface AuthIdentifierEmailStepProps extends Pick<AuthIdentifierFirstStepProps, 'showTitle' | 'identity' | 'notice'> {
	readonly title: ReactNode;
	readonly subtitle: ReactNode;
	readonly email: string;
	readonly setEmail: (value: string) => void;
	readonly error: string | null;
	readonly setError: (value: string | null) => void;
	readonly submitting: boolean;
	readonly rateLimitNotice: string | null;
	readonly status: ReactNode;
	readonly fieldId: string;
	readonly fieldRef: RefObject<HTMLInputElement | null>;
	readonly offersOtherWays: boolean;
	readonly direction: AuthStepDirection;
	readonly onSubmit: () => void;
	readonly onOtherWays: () => void;
}

export function AuthIdentifierEmailStep({
	showTitle,
	identity,
	notice,
	title,
	subtitle,
	email,
	setEmail,
	error,
	setError,
	submitting,
	rateLimitNotice,
	status,
	fieldId,
	fieldRef,
	offersOtherWays,
	direction,
	onSubmit,
	onOtherWays,
}: AuthIdentifierEmailStepProps) {
	const {i18n} = useLingui();
	const instanceNotice = useVisibleInstanceNotice();

	useEffect(() => {
		const field = fieldRef.current;
		if (field === null || field.value.length === 0) return;
		field.focus();
		field.select();
	}, [fieldRef]);

	const formatProblem = (value: string): string | null => {
		const trimmed = value.trim();
		if (trimmed.length === 0) return i18n._(ENTER_YOUR_EMAIL_DESCRIPTOR);
		if (!looksLikeEmail(trimmed)) return i18n._(EMAIL_FORMAT_DESCRIPTOR);
		return null;
	};

	const submit = () => {
		if (submitting) return;
		if (rateLimitNotice !== null) return;
		const problem = formatProblem(email);
		if (problem !== null) {
			setError(problem);
			fieldRef.current?.focus();
			return;
		}
		onSubmit();
	};

	return (
		<AuthStep
			media={identity?.media}
			eyebrow={identity?.eyebrow}
			title={identity?.title ?? title}
			showTitle={identity !== null || showTitle}
			subtitle={identity === null ? subtitle : identity.meta}
			chip={
				instanceNotice === null ? null : (
					<p
						className={authStepStyles.inlineNotice}
						role="status"
						dir="auto"
						data-flx="auth.flow.identifier-first.instance-notice"
					>
						<InfoIcon
							weight="bold"
							className={authStepStyles.inlineNoticeIcon}
							aria-hidden="true"
							data-flx="auth.flow.identifier-first.instance-notice.icon"
						/>
						<span data-flx="auth.flow.identifier-first.instance-notice.text">
							{instanceNotice.message}
							{instanceNotice.url === null ? null : (
								<>
									{' '}
									<a
										href={instanceNotice.url}
										target="_blank"
										rel="noreferrer"
										data-flx="auth.flow.identifier-first.instance-notice.link"
									>
										{i18n._(NOTICE_DETAILS_DESCRIPTOR)}
									</a>
								</>
							)}
						</span>
					</p>
				)
			}
			aside={identity?.aside}
			direction={direction}
			data-flx="auth.flow.identifier-first.email-step"
		>
			<AuthFormStatus message={notice} data-flx="auth.flow.identifier-first.notice" />
			<form
				onSubmit={(event) => {
					event.preventDefault();
					submit();
				}}
				noValidate
				autoComplete="on"
				name="login"
				data-flx="auth.flow.identifier-first.email-form"
			>
				{identity === null ? null : (
					<div className={authStepStyles.columnHead} data-flx="auth.flow.identifier-first.email-intro">
						<h2 className={authStepStyles.columnTitle} data-flx="auth.flow.identifier-first.email-intro.title">
							{title}
						</h2>
						<AuthNote data-flx="auth.flow.identifier-first.email-intro.text">{subtitle}</AuthNote>
					</div>
				)}
				<FormField
					id={`${fieldId}-email`}
					name="email"
					type="email"
					inputMode="email"
					autoComplete="username webauthn"
					autoCapitalize="none"
					autoCorrect="off"
					spellCheck={false}
					enterKeyHint="go"
					autoFocus={hasFinePointer()}
					data-step-focus="true"
					required
					label={i18n._(EMAIL_DESCRIPTOR)}
					value={email}
					onChange={(value) => {
						if (error !== null && looksLikeEmail(value)) setError(null);
						setEmail(value);
					}}
					onBlur={() => {
						if (email.trim().length === 0) return;
						const problem = formatProblem(email);
						if (problem !== null) setError(problem);
					}}
					onFocus={(event) => event.currentTarget.scrollIntoView({block: 'nearest'})}
					error={error ?? undefined}
					inputRef={fieldRef}
					data-flx="auth.flow.identifier-first.form-field.email"
				/>
				{status}
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={submitting}
							disabled={rateLimitNotice !== null}
							data-flx="auth.flow.identifier-first.button.continue"
						>
							{i18n._(NEXT_DESCRIPTOR)}
						</Button>
					}
					secondary={
						offersOtherWays ? (
							<QuietButton onClick={onOtherWays} data-flx="auth.flow.identifier-first.button.other-ways">
								{i18n._(OTHER_WAYS_TO_SIGN_IN_DESCRIPTOR)}
							</QuietButton>
						) : null
					}
					data-flx="auth.flow.identifier-first.email-actions"
				/>
			</form>
		</AuthStep>
	);
}

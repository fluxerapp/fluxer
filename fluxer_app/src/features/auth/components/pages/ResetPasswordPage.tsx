// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {useLinkParam} from '@app/features/app/hooks/useLinkParam';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {usesUsernameSignIn} from '@app/features/app/utils/AccountIdentityFeatures';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import styles from '@app/features/auth/components/pages/ResetPasswordPage.module.css';
import FormField from '@app/features/auth/flow/AuthFormField';
import sharedStyles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {AuthRouterLink} from '@app/features/auth/flow/AuthRouterLink';
import {AuthRuntimeTargetGate} from '@app/features/auth/flow/AuthRuntimeTargetGate';
import {AccountChip, AuthActions, AuthLiveLine, AuthStep, authStepStyles} from '@app/features/auth/flow/AuthStep';
import {
	describePasswordRejection,
	PASSWORD_RULES_ATTRIBUTE,
	PASSWORD_TOO_LONG_DESCRIPTOR,
	PASSWORD_TOO_SHORT_DESCRIPTOR,
	PasswordRules,
	passwordLength,
	passwordMeetsLengthRules,
} from '@app/features/auth/flow/PasswordRules';
import {readRememberedAuthEmail} from '@app/features/auth/flow/RememberedAuthEmail';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {resolveAuthBannerError, useAuthForm} from '@app/features/auth/hooks/useAuthForm';
import {type LoginSuccessPayload, resetPassword as resetPasswordFlow} from '@app/features/auth/state/AuthFlow';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {
	checkResetPasswordToken,
	peekSettledResetPasswordTokenCheck,
	takeSettledResetPasswordTokenCheck,
} from '@app/features/auth/state/ResetPasswordTokenCheck';
import {BACK_TO_SIGN_IN_DESCRIPTOR, NEW_PASSWORD_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import {PASSWORD_MAX_LENGTH, PASSWORD_MIN_LENGTH} from '@fluxer/schema/src/primitives/UserValidators';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useEffect, useId, useMemo, useState} from 'react';

const RESET_PASSWORD_DESCRIPTOR = msg({
	message: 'Reset password',
	comment: 'Short label in the authentication reset password page. Keep the tone plain and specific.',
});
const INVALID_RESET_TOKEN_DESCRIPTOR = msg({
	message: "This link isn't valid. Open the link from your email again.",
	comment: 'Validation error shown when a password reset URL has no usable reset token.',
});

const NEW_PASSWORD_HINT_DESCRIPTOR = msg({
	message: "You'll use it to sign in to {productName}.",
	comment:
		'Text under the heading of the screen where people choose a new password. productName is the app name, such as Fluxer.',
});

type TokenStatus = 'validating' | 'valid' | 'invalid';

const API_RENDERED_FIELDS = new Set(['password']);

interface ResetPasswordPageContentProps {
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
}

const ResetPasswordPageContent = observer(function ResetPasswordPageContent({
	runtimeSnapshot,
}: ResetPasswordPageContentProps) {
	const {i18n} = useLingui();
	const passwordId = useId();
	const rulesId = useId();
	const [knownEmail] = useState(() => readRememberedAuthEmail());
	const [updated, setUpdated] = useState<LoginSuccessPayload | null>(null);
	const [continuing, setContinuing] = useState(false);
	const token = useLinkParam('token');
	const requestTarget = useMemo(() => instanceTargetFromSnapshot(runtimeSnapshot), [runtimeSnapshot]);
	const [tokenStatus, setTokenStatus] = useState<TokenStatus>(() =>
		token === null ? 'validating' : (peekSettledResetPasswordTokenCheck(token, requestTarget) ?? 'validating'),
	);
	const {form, isLoading, error, fieldErrors} = useAuthForm({
		initialValues: {
			password: '',
		},
		onSubmit: async (values) => {
			if (!token) {
				form.setError('password', i18n._(INVALID_RESET_TOKEN_DESCRIPTOR));
				return false;
			}
			if (!passwordMeetsLengthRules(values.password)) {
				form.setError(
					'password',
					passwordLength(values.password) < PASSWORD_MIN_LENGTH
						? i18n._(PASSWORD_TOO_SHORT_DESCRIPTOR, {count: PASSWORD_MIN_LENGTH})
						: i18n._(PASSWORD_TOO_LONG_DESCRIPTOR, {count: PASSWORD_MAX_LENGTH}),
				);
				return false;
			}
			let response: Awaited<ReturnType<typeof resetPasswordFlow>>;
			try {
				response = await resetPasswordFlow(token, values.password, requestTarget);
			} catch (caught) {
				const rejection =
					(failureValidationErrors(caught) ?? []).length === 1 ? describePasswordRejection(caught, i18n) : null;
				if (rejection === null) throw caught;
				form.setError('password', rejection);
				return false;
			}
			if (response.type === 'mfa') {
				AuthenticationCommands.setMfaTicket({
					ticket: response.challenge.ticket,
					totp: response.challenge.totp,
					webauthn: response.challenge.webauthn,
					backupCodes: response.challenge.backupCodes,
					runtimeSnapshot,
				});
				RouterUtils.replaceWith('/login');
				return undefined;
			}
			setUpdated(response.payload);
			return undefined;
		},
	});
	const usernameSignIn = usesUsernameSignIn(runtimeSnapshot.features);
	const productName = RuntimeConfig.productName;
	useEffect(() => {
		if (!token) return;
		const settled = takeSettledResetPasswordTokenCheck(token, requestTarget);
		if (settled !== null) {
			setTokenStatus(settled);
			return;
		}
		let cancelled = false;
		setTokenStatus('validating');
		void checkResetPasswordToken(token, requestTarget).then((status) => {
			if (cancelled) return;
			setTokenStatus(status);
		});
		return () => {
			cancelled = true;
		};
	}, [token, requestTarget]);
	const bannerError = resolveAuthBannerError(error, fieldErrors, API_RENDERED_FIELDS);
	const newLinkActions = (
		<AuthActions
			primary={
				<Button
					onClick={() => RouterUtils.transitionTo(usernameSignIn ? Routes.RECOVER_ACCOUNT : '/forgot')}
					data-flx="auth.reset-password-page.link"
				>
					{usernameSignIn ? <Trans>Use your recovery kit</Trans> : <Trans>Send a new link</Trans>}
				</Button>
			}
			secondary={
				<AuthRouterLink to="/login" className={authStepStyles.textButton} data-flx="auth.reset-password-page.link--2">
					{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
				</AuthRouterLink>
			}
			data-flx="auth.reset-password-page.invalid-actions"
		/>
	);
	if (!token) {
		return (
			<AuthStep
				title={
					<Trans comment="Heading when a password reset link was opened without its code.">Link didn't work</Trans>
				}
				subtitle={
					usernameSignIn ? (
						<Trans>Open the link from your latest email again, or use your recovery kit.</Trans>
					) : (
						<Trans>Open the link from your latest email, or ask for a new one.</Trans>
					)
				}
				focusHeading
				data-flx="auth.reset-password-page.no-token"
			>
				{newLinkActions}
			</AuthStep>
		);
	}
	if (updated !== null) {
		return (
			<AuthStep
				title={<Trans comment="Heading after a new password was saved from a reset link.">Password updated</Trans>}
				subtitle={
					<Trans comment="Text under the heading after a new password was saved. The button under it opens the app signed in.">
						You're signed in with your new password.
					</Trans>
				}
				subtitleRole="status"
				focusHeading
				data-flx="auth.reset-password-page.updated"
			>
				<AuthActions
					primary={
						<Button
							submitting={continuing}
							onClick={() => {
								setContinuing(true);
								void AuthenticationCommands.completeLogin({...updated, runtimeSnapshot}).finally(() =>
									setContinuing(false),
								);
							}}
							data-flx="auth.reset-password-page.button.continue"
						>
							<Trans comment="Button after a new password was saved. It opens the app signed in. productName is the app name, such as Fluxer.">
								Continue to {productName}
							</Trans>
						</Button>
					}
					data-flx="auth.reset-password-page.updated-actions"
				/>
			</AuthStep>
		);
	}
	if (tokenStatus === 'validating') {
		return (
			<AuthStep title={<Trans>Checking your link</Trans>} data-flx="auth.reset-password-page.validating">
				<AuthLiveLine data-flx="auth.reset-password-page.validating.live">
					<Trans>This only takes a moment.</Trans>
				</AuthLiveLine>
			</AuthStep>
		);
	}
	if (tokenStatus === 'invalid') {
		return (
			<AuthStep
				title={<Trans>Link no longer works</Trans>}
				subtitle={
					usernameSignIn ? (
						<Trans>
							This reset link has expired or was already used. Ask an admin for a new one, or use your recovery kit.
						</Trans>
					) : (
						<Trans>Reset links work for 1 hour. Ask for a new one and use the latest email.</Trans>
					)
				}
				focusHeading
				data-flx="auth.reset-password-page.invalid"
			>
				{newLinkActions}
			</AuthStep>
		);
	}
	return (
		<AuthStep
			title={<Trans>Choose a new password</Trans>}
			subtitle={i18n._(NEW_PASSWORD_HINT_DESCRIPTOR, {productName: RuntimeConfig.productName})}
			chip={
				knownEmail === null ? null : (
					<AccountChip email={knownEmail} onChange={null} data-flx="auth.reset-password-page.chip" />
				)
			}
			data-flx="auth.reset-password-page.form-step"
		>
			{bannerError ? (
				<div className={styles.formError} role="alert" data-flx="auth.reset-password-page.form-error">
					{bannerError}
				</div>
			) : null}
			<form onSubmit={form.handleSubmit} noValidate data-flx="auth.reset-password-page.form.submit">
				{knownEmail === null ? null : (
					<input
						type="email"
						name="email"
						autoComplete="username"
						value={knownEmail}
						readOnly
						tabIndex={-1}
						aria-hidden="true"
						className={sharedStyles.visuallyHidden}
						data-flx="auth.reset-password-page.hidden-email"
					/>
				)}
				<div className={sharedStyles.fieldStack} data-flx="auth.reset-password-page.password-group">
					<div className={sharedStyles.authPasswordField} data-flx="auth.reset-password-page.password-field">
						<FormField
							id={passwordId}
							name="password"
							type="password"
							autoComplete="new-password"
							passwordrules={PASSWORD_RULES_ATTRIBUTE}
							autoFocus
							required
							label={i18n._(NEW_PASSWORD_DESCRIPTOR)}
							value={form.getValue('password')}
							onChange={(value) => form.setValue('password', value)}
							aria-describedby={rulesId}
							error={form.getError('password') || fieldErrors?.get('password')}
							data-flx="auth.reset-password-page.form-field.set-value.password"
						/>
					</div>
					<PasswordRules
						id={rulesId}
						value={form.getValue('password')}
						data-flx="auth.reset-password-page.password-rules"
					/>
				</div>
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={isLoading || form.isSubmitting}
							data-flx="auth.reset-password-page.button.submit"
						>
							<Trans>Save password</Trans>
						</Button>
					}
					secondary={
						<AuthRouterLink
							to="/login"
							className={authStepStyles.textButton}
							data-flx="auth.reset-password-page.link--3"
						>
							{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
						</AuthRouterLink>
					}
					data-flx="auth.reset-password-page.actions"
				/>
			</form>
		</AuthStep>
	);
});

const ResetPasswordPage = observer(function ResetPasswordPage() {
	const {i18n} = useLingui();
	useFluxerDocumentTitle(i18n._(RESET_PASSWORD_DESCRIPTOR));
	useAuthPresentation({variant: AuthCardVariant.STANDARD});
	return (
		<AuthRuntimeTargetGate data-flx="auth.reset-password-page.runtime-target-gate">
			{(runtimeSnapshot) => (
				<ResetPasswordPageContent runtimeSnapshot={runtimeSnapshot} data-flx="auth.reset-password-page.content" />
			)}
		</AuthRuntimeTargetGate>
	);
});

export default ResetPasswordPage;

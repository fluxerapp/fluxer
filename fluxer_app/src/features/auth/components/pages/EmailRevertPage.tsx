// SPDX-License-Identifier: AGPL-3.0-or-later

import {useLinkParam} from '@app/features/app/hooks/useLinkParam';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {CONTINUE_TO_APP_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import FormField from '@app/features/auth/flow/AuthFormField';
import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import sharedStyles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {AuthRouterLink} from '@app/features/auth/flow/AuthRouterLink';
import {AuthRuntimeTargetGate} from '@app/features/auth/flow/AuthRuntimeTargetGate';
import {useAuthSingleUseRequest} from '@app/features/auth/flow/AuthSingleUseRequest';
import {AuthActions, AuthStep, authStepStyles} from '@app/features/auth/flow/AuthStep';
import {PASSWORD_RULES_ATTRIBUTE, PasswordRules} from '@app/features/auth/flow/PasswordRules';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {useAuthForm} from '@app/features/auth/hooks/useAuthForm';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {
	BACK_TO_SIGN_IN_DESCRIPTOR,
	CONFIRM_NEW_PASSWORD_DESCRIPTOR,
	NEW_PASSWORD_DESCRIPTOR,
	PASSWORDS_DO_NOT_MATCH_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import {HttpStatus} from '@fluxer/constants/src/HttpConstants';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useId, useState} from 'react';

const SECURE_YOUR_ACCOUNT_DESCRIPTOR = msg({
	message: 'Secure your account',
	comment: 'Short label in the authentication email revert page. Keep the tone plain and specific.',
});
const INVALID_REVERT_TOKEN_DESCRIPTOR = msg({
	message: "This link isn't valid. Open the link from your email again.",
	comment: 'Validation error shown when an email revert URL has no usable revert token.',
});
const REVERT_FAILED_DESCRIPTOR = msg({
	message: 'Something went wrong on our end. Try again.',
	comment: 'Error above the buttons on the secure your account page when the server failed.',
});

function hasPasswordFault(error: unknown): boolean {
	return (failureValidationErrors(error) ?? []).some((fault) => fault.path === 'password');
}

function isLinkFailure(error: unknown): boolean {
	return (
		error instanceof HttpError &&
		error.status >= 400 &&
		error.status < 500 &&
		error.status !== HttpStatus.TOO_MANY_REQUESTS
	);
}

type RevertResponse = Awaited<ReturnType<typeof AuthenticationCommands.revertEmailChange>>;

interface EmailRevertPageContentProps {
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
}

const EmailRevertPageContent = observer(function EmailRevertPageContent({
	runtimeSnapshot,
}: EmailRevertPageContentProps) {
	const {i18n} = useLingui();
	const passwordId = useId();
	const confirmPasswordId = useId();
	const token = useLinkParam('token');
	const rulesId = useId();
	const [formError, setFormError] = useState<string | null>(null);
	const [linkDead, setLinkDead] = useState(false);
	const [restored, setRestored] = useState<RevertResponse | null>(null);
	const [continuing, setContinuing] = useState(false);
	const {form, isLoading, fieldErrors} = useAuthForm({
		initialValues: {
			password: '',
			confirmPassword: '',
		},
		onSubmit: async (values) => {
			setFormError(null);
			if (!token) {
				setFormError(i18n._(INVALID_REVERT_TOKEN_DESCRIPTOR));
				return false;
			}
			if (values.password !== values.confirmPassword) {
				form.setError('confirmPassword', i18n._(PASSWORDS_DO_NOT_MATCH_DESCRIPTOR));
				return false;
			}
			let response: RevertResponse;
			try {
				response = await AuthenticationCommands.revertEmailChange(
					token,
					values.password,
					instanceTargetFromSnapshot(runtimeSnapshot),
				);
			} catch (caught) {
				if (hasPasswordFault(caught)) throw caught;
				if (isLinkFailure(caught)) {
					setLinkDead(true);
					return false;
				}
				setFormError(i18n._(REVERT_FAILED_DESCRIPTOR));
				return false;
			}
			setRestored(response);
			return undefined;
		},
		firstFieldName: 'password',
	});
	useAuthSingleUseRequest(token ?? '', () => {
		if (token == null || token.length === 0) {
			RouterUtils.replaceWith('/login');
		}
	});
	const continueToApp = async (response: RevertResponse) => {
		setContinuing(true);
		const userData = AuthenticationCommands.authResponseUserToUserData(response.user);
		try {
			await AuthenticationCommands.completeLogin({
				token: response.token,
				userId: response.user_id,
				...(userData ? {userData} : {}),
				runtimeSnapshot,
			});
		} finally {
			setContinuing(false);
		}
	};
	const backToSignIn = (
		<AuthRouterLink to="/login" className={authStepStyles.textButton} data-flx="auth.email-revert-page.link">
			{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
		</AuthRouterLink>
	);
	if (restored !== null) {
		return (
			<AuthStep
				title={<Trans>Account secured</Trans>}
				subtitle={
					<Trans>Your previous email is back, other sessions are signed out and your new password is set.</Trans>
				}
				subtitleRole="status"
				single
				focusHeading
				data-flx="auth.email-revert-page.success"
			>
				<AuthActions
					primary={
						<Button
							submitting={continuing}
							onClick={() => void continueToApp(restored)}
							data-flx="auth.email-revert-page.success.continue"
						>
							{i18n._(CONTINUE_TO_APP_DESCRIPTOR, {productName: RuntimeConfig.productName})}
						</Button>
					}
					data-flx="auth.email-revert-page.success.actions"
				/>
			</AuthStep>
		);
	}
	if (linkDead) {
		return (
			<AuthStep
				title={<Trans>Link no longer works</Trans>}
				subtitle={<Trans>This link expired or was already used. Open the latest email from us to try again.</Trans>}
				subtitleRole="alert"
				single
				focusHeading
				data-flx="auth.email-revert-page.invalid"
			>
				<AuthActions secondary={backToSignIn} data-flx="auth.email-revert-page.invalid.actions" />
			</AuthStep>
		);
	}
	return (
		<AuthStep
			title={<Trans>Secure your account</Trans>}
			subtitle={
				<Trans>
					We'll restore your previous email, sign out other sessions, turn off two-step verification and set a new
					password.
				</Trans>
			}
			single
			data-flx="auth.email-revert-page.step"
		>
			<form onSubmit={form.handleSubmit} noValidate data-flx="auth.email-revert-page.form.submit">
				<div className={sharedStyles.fieldStack} data-flx="auth.email-revert-page.password-group">
					<FormField
						id={passwordId}
						name="password"
						type="password"
						autoComplete="new-password"
						passwordrules={PASSWORD_RULES_ATTRIBUTE}
						required
						label={i18n._(NEW_PASSWORD_DESCRIPTOR)}
						value={form.getValue('password')}
						onChange={(value) => form.setValue('password', value)}
						aria-describedby={rulesId}
						error={form.getError('password') || fieldErrors?.get('password')}
						data-flx="auth.email-revert-page.form-field.set-value.password"
					/>
					<PasswordRules
						id={rulesId}
						value={form.getValue('password')}
						data-flx="auth.email-revert-page.password-rules"
					/>
				</div>
				<FormField
					id={confirmPasswordId}
					name="confirmPassword"
					type="password"
					autoComplete="new-password"
					required
					label={i18n._(CONFIRM_NEW_PASSWORD_DESCRIPTOR)}
					value={form.getValue('confirmPassword')}
					onChange={(value) => form.setValue('confirmPassword', value)}
					error={form.getError('confirmPassword')}
					data-flx="auth.email-revert-page.form-field.set-value.password--2"
				/>
				<AuthFormStatus message={formError} data-flx="auth.email-revert-page.form-error" />
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={isLoading || form.isSubmitting}
							data-flx="auth.email-revert-page.button.submit"
						>
							<Trans>Restore account</Trans>
						</Button>
					}
					secondary={backToSignIn}
					data-flx="auth.email-revert-page.actions"
				/>
			</form>
		</AuthStep>
	);
});

const EmailRevertPage = observer(function EmailRevertPage() {
	const {i18n} = useLingui();
	useFluxerDocumentTitle(i18n._(SECURE_YOUR_ACCOUNT_DESCRIPTOR));
	useAuthPresentation({variant: AuthCardVariant.STANDARD});
	return (
		<AuthRuntimeTargetGate data-flx="auth.email-revert-page.runtime-target-gate">
			{(runtimeSnapshot) => (
				<EmailRevertPageContent runtimeSnapshot={runtimeSnapshot} data-flx="auth.email-revert-page.content" />
			)}
		</AuthRuntimeTargetGate>
	);
});

export default EmailRevertPage;

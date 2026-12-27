// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {PRODUCT_NAME} from '@app/features/app/config/I18nDisplayConstants';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import {usesUsernameSignIn} from '@app/features/app/utils/AccountIdentityFeatures';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {openRecoveryKitModal} from '@app/features/auth/components/modals/RecoveryKitModal';
import styles from '@app/features/auth/components/pages/RecoverAccountPage.module.css';
import FormField from '@app/features/auth/flow/AuthFormField';
import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import sharedStyles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {AuthRouterLink} from '@app/features/auth/flow/AuthRouterLink';
import {AuthRuntimeTargetGate} from '@app/features/auth/flow/AuthRuntimeTargetGate';
import {AuthActions, AuthStep, authStepStyles} from '@app/features/auth/flow/AuthStep';
import MfaScreen from '@app/features/auth/flow/MfaScreen';
import {PASSWORD_RULES_ATTRIBUTE, PasswordRules} from '@app/features/auth/flow/PasswordRules';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {type StepTitleChangeHandler, useReportStepTitle} from '@app/features/auth/flow/useReportStepTitle';
import {resolveAuthBannerError, useAuthForm} from '@app/features/auth/hooks/useAuthForm';
import {type LoginSuccessPayload, type MfaChallenge, recoverAccount} from '@app/features/auth/state/AuthFlow';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {
	BACK_TO_SIGN_IN_DESCRIPTOR,
	TWO_FACTOR_AUTHENTICATION_DESCRIPTOR,
	USERNAME_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {Button} from '@app/features/ui/button/Button';
import {rememberRecoveryKit} from '@app/features/user/commands/RecoveryKitCommands';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import {formatRecoveryKeyInput} from '@fluxer/constants/src/RecoveryKeyUtils';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type {ReactNode} from 'react';
import {useCallback, useEffect, useId, useState} from 'react';

const RECOVER_ACCOUNT_DESCRIPTOR = msg({
	message: 'Recover your account',
	comment: 'Title of the page where someone resets their password with a recovery kit.',
});
const RECOVERY_KEY_DESCRIPTOR = msg({
	message: 'Recovery key',
	comment: 'Label for the recovery key field on the account recovery page.',
});
const NEW_PASSWORD_DESCRIPTOR = msg({
	message: 'New password',
	comment: 'Label for the new password field on the account recovery page.',
});
const CONFIRM_NEW_PASSWORD_DESCRIPTOR = msg({
	message: 'Confirm new password',
	comment: 'Label for the new password confirmation field on the account recovery page.',
});
const PASSWORDS_DO_NOT_MATCH_DESCRIPTOR = msg({
	message: 'Passwords do not match',
	comment: 'Account recovery page error when the new password and its confirmation differ.',
});

const API_RENDERED_FIELDS = new Set(['login', 'recovery_key', 'password']);

interface RecoveryFragment {
	username: string;
	key: string;
}

function readRecoveryFragment(): RecoveryFragment {
	const params = new URLSearchParams(window.location.hash.replace(/^#/, ''));
	return {username: params.get('username') ?? '', key: params.get('key') ?? ''};
}

function clearRecoveryFragment(): void {
	if (!window.location.hash) return;
	window.history.replaceState(window.history.state, '', `${window.location.pathname}${window.location.search}`);
}

function usernameFromLogin(login: string): {username: string; discriminator?: string} {
	const [username, discriminator] = login.split('#');
	return discriminator ? {username, discriminator} : {username};
}

interface PendingRecoveryKit {
	recoveryKey: string;
	createdAt: string;
	login: string;
}

function showRecoveredKit(payload: LoginSuccessPayload, kit: PendingRecoveryKit): void {
	const account = payload.userData
		? {username: payload.userData.username, discriminator: payload.userData.discriminator}
		: usernameFromLogin(kit.login);
	openRecoveryKitModal({
		recoveryKey: kit.recoveryKey,
		createdAt: kit.createdAt,
		username: account.username,
		discriminator: account.discriminator,
		reason: 'recovered',
	});
	rememberRecoveryKit(payload.userId, kit.createdAt);
}

const EMPTY_RECOVERY_FRAGMENT: RecoveryFragment = {username: '', key: ''};

interface RecoverAccountFormProps {
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
	readonly fragment?: RecoveryFragment;
	readonly footerLink?: ReactNode;
	readonly onRecovered: (payload: LoginSuccessPayload) => Promise<void>;
	readonly onStepTitleChange?: StepTitleChangeHandler | null;
}

export const RecoverAccountForm = observer(function RecoverAccountForm({
	runtimeSnapshot,
	fragment = EMPTY_RECOVERY_FRAGMENT,
	footerLink,
	onRecovered,
	onStepTitleChange = null,
}: RecoverAccountFormProps) {
	const {i18n} = useLingui();
	const loginId = useId();
	const keyId = useId();
	const passwordId = useId();
	const confirmPasswordId = useId();
	const keyHintId = useId();
	const rulesId = useId();
	const [mfaChallenge, setMfaChallenge] = useState<MfaChallenge | null>(null);
	const [pendingKit, setPendingKit] = useState<PendingRecoveryKit | null>(null);
	useReportStepTitle(
		onStepTitleChange,
		i18n._(mfaChallenge ? TWO_FACTOR_AUTHENTICATION_DESCRIPTOR : RECOVER_ACCOUNT_DESCRIPTOR),
	);
	const {form, isLoading, error, fieldErrors} = useAuthForm({
		initialValues: {
			login: fragment.username,
			recovery_key: formatRecoveryKeyInput(fragment.key),
			password: '',
			confirm_password: '',
		},
		onSubmit: async (values) => {
			if (values.password !== values.confirm_password) {
				form.setError('confirm_password', i18n._(PASSWORDS_DO_NOT_MATCH_DESCRIPTOR));
				return false;
			}
			const login = values.login.trim();
			const result = await recoverAccount({
				login,
				recoveryKey: values.recovery_key,
				password: values.password,
				runtimeSnapshot,
			});
			if (result.type === 'mfa') {
				setPendingKit({...result.kit, login});
				AuthenticationCommands.setMfaTicket({...result.challenge, runtimeSnapshot});
				setMfaChallenge(result.challenge);
				return false;
			}
			try {
				await onRecovered(result.payload);
			} finally {
				showRecoveredKit(result.payload, {...result.kit, login});
			}
			return undefined;
		},
		firstFieldName: 'login',
	});
	const handleMfaSuccess = useCallback(
		async (payload: LoginSuccessPayload) => {
			try {
				await onRecovered(payload);
				AuthenticationCommands.clearMfaTicket();
			} finally {
				if (pendingKit) {
					showRecoveredKit(payload, pendingKit);
				}
			}
		},
		[onRecovered, pendingKit],
	);
	const handleMfaCancel = useCallback(() => {
		AuthenticationCommands.clearMfaTicket();
		setMfaChallenge(null);
		setPendingKit(null);
	}, []);
	if (mfaChallenge) {
		return (
			<MfaScreen
				challenge={mfaChallenge}
				onSuccess={handleMfaSuccess}
				onCancel={handleMfaCancel}
				offerBrowserSignIn={false}
				onStepTitleChange={onStepTitleChange}
				data-flx="auth.recover-account-page.mfa-screen"
			/>
		);
	}
	const bannerError = resolveAuthBannerError(error, fieldErrors, API_RENDERED_FIELDS);
	return (
		<AuthStep
			title={i18n._(RECOVER_ACCOUNT_DESCRIPTOR)}
			showTitle={onStepTitleChange == null}
			subtitle={
				<>
					<p data-flx="auth.recover-account-page.intro">
						<Trans>Enter your username and the recovery key from your recovery kit, then choose a new password.</Trans>
					</p>
					<p data-flx="auth.recover-account-page.no-kit-hint">
						<Trans>No recovery kit? Ask whoever runs this {PRODUCT_NAME} for a reset link.</Trans>
					</p>
				</>
			}
			data-flx="auth.recover-account-page.step"
		>
			<AuthFormStatus message={bannerError || null} data-flx="auth.recover-account-page.form-error" />
			<form onSubmit={form.handleSubmit} noValidate data-flx="auth.recover-account-page.form.submit">
				<FormField
					id={loginId}
					name="login"
					type="text"
					autoComplete="username"
					autoCapitalize="none"
					autoCorrect="off"
					spellCheck={false}
					required
					label={i18n._(USERNAME_DESCRIPTOR)}
					value={form.getValue('login')}
					onChange={(value) => form.setValue('login', value)}
					error={form.getError('login') || fieldErrors?.get('login')}
					data-flx="auth.recover-account-page.form-field.set-value.login"
				/>
				<div className={sharedStyles.fieldStack} data-flx="auth.recover-account-page.key-group">
					<FormField
						id={keyId}
						name="recovery_key"
						type="text"
						autoComplete="off"
						autoCapitalize="characters"
						autoCorrect="off"
						spellCheck={false}
						required
						className={styles.keyInput}
						aria-describedby={form.getError('recovery_key') || fieldErrors?.get('recovery_key') ? undefined : keyHintId}
						label={i18n._(RECOVERY_KEY_DESCRIPTOR)}
						value={form.getValue('recovery_key')}
						onChange={(value) => form.setValue('recovery_key', value)}
						onBlur={() => form.setValue('recovery_key', formatRecoveryKeyInput(form.getValue('recovery_key')))}
						onPaste={(event) => {
							const input = event.currentTarget;
							const current = input.value;
							const start = input.selectionStart ?? current.length;
							const end = input.selectionEnd ?? current.length;
							const pasted = event.clipboardData.getData('text');
							event.preventDefault();
							form.setValue(
								'recovery_key',
								formatRecoveryKeyInput(`${current.slice(0, start)}${pasted}${current.slice(end)}`),
							);
						}}
						error={form.getError('recovery_key') || fieldErrors?.get('recovery_key')}
						data-flx="auth.recover-account-page.form-field.set-value.recovery-key"
					/>
					{form.getError('recovery_key') || fieldErrors?.get('recovery_key') ? null : (
						<p id={keyHintId} className={sharedStyles.fieldHint} data-flx="auth.recover-account-page.key-hint">
							<Trans>It's in your recovery kit.</Trans>
						</p>
					)}
				</div>
				<div className={sharedStyles.fieldStack} data-flx="auth.recover-account-page.password-group">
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
						data-flx="auth.recover-account-page.form-field.set-value.password"
					/>
					<PasswordRules
						id={rulesId}
						value={form.getValue('password')}
						data-flx="auth.recover-account-page.password-rules"
					/>
				</div>
				<FormField
					id={confirmPasswordId}
					name="confirm_password"
					type="password"
					autoComplete="new-password"
					required
					label={i18n._(CONFIRM_NEW_PASSWORD_DESCRIPTOR)}
					value={form.getValue('confirm_password')}
					onChange={(value) => form.setValue('confirm_password', value)}
					error={form.getError('confirm_password')}
					data-flx="auth.recover-account-page.form-field.set-value.confirm-password"
				/>
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={isLoading || form.isSubmitting}
							data-flx="auth.recover-account-page.button.submit"
						>
							<Trans>Reset password</Trans>
						</Button>
					}
					secondary={footerLink ?? null}
					data-flx="auth.recover-account-page.actions"
				/>
			</form>
		</AuthStep>
	);
});

interface RecoverAccountPageContentProps {
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
}

const RecoverAccountPageContent = observer(function RecoverAccountPageContent({
	runtimeSnapshot,
}: RecoverAccountPageContentProps) {
	const {i18n} = useLingui();
	const [fragment] = useState(readRecoveryFragment);
	const usernameSignIn = usesUsernameSignIn(runtimeSnapshot.features);
	useEffect(() => {
		if (!usernameSignIn) {
			RouterUtils.replaceWith(Routes.LOGIN);
		}
	}, [usernameSignIn]);
	useEffect(() => {
		clearRecoveryFragment();
	}, []);
	const handleRecovered = useCallback(
		(payload: LoginSuccessPayload) => AuthenticationCommands.completeLogin({...payload, runtimeSnapshot}),
		[runtimeSnapshot],
	);
	return (
		<RecoverAccountForm
			runtimeSnapshot={runtimeSnapshot}
			fragment={fragment}
			footerLink={
				<AuthRouterLink
					to={Routes.LOGIN}
					className={authStepStyles.textButton}
					data-flx="auth.recover-account-page.link"
				>
					{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
				</AuthRouterLink>
			}
			onRecovered={handleRecovered}
			data-flx="auth.recover-account-page.recover-account-form"
		/>
	);
});

const RecoverAccountPage = observer(function RecoverAccountPage() {
	const {i18n} = useLingui();
	useFluxerDocumentTitle(i18n._(RECOVER_ACCOUNT_DESCRIPTOR));
	useAuthPresentation({variant: AuthCardVariant.STANDARD});
	return (
		<AuthRuntimeTargetGate data-flx="auth.recover-account-page.runtime-target-gate">
			{(runtimeSnapshot) => (
				<RecoverAccountPageContent runtimeSnapshot={runtimeSnapshot} data-flx="auth.recover-account-page.content" />
			)}
		</AuthRuntimeTargetGate>
	);
});

export default RecoverAccountPage;

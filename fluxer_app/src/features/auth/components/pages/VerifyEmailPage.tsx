// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {CONTINUE_TO_APP_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {AuthRuntimeTargetGate} from '@app/features/auth/flow/AuthRuntimeTargetGate';
import {AuthActions, AuthLiveLine, AuthStep} from '@app/features/auth/flow/AuthStep';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {useAuthTokenVerification} from '@app/features/auth/flow/useAuthTokenVerification';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {VerificationErrorType} from '@app/features/auth/types/VerificationError';
import {
	BACK_TO_SIGN_IN_DESCRIPTOR,
	TRY_AGAIN_DESCRIPTOR,
	VERIFY_EMAIL_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {Button} from '@app/features/ui/button/Button';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useCallback, useMemo} from 'react';

interface VerifyEmailPageContentProps {
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
}

const VerifyEmailPageContent = observer(function VerifyEmailPageContent({
	runtimeSnapshot,
}: VerifyEmailPageContentProps) {
	const requestTarget = useMemo(() => instanceTargetFromSnapshot(runtimeSnapshot), [runtimeSnapshot]);
	const verify = useCallback(
		(token: string) => AuthenticationCommands.verifyEmail(token, requestTarget),
		[requestTarget],
	);
	const {i18n} = useLingui();
	const {isLoading, isSuccess, error, retry} = useAuthTokenVerification(verify);
	if (isLoading) {
		return (
			<AuthStep title={<Trans>Verifying your email</Trans>} data-flx="auth.verify-email-page.verify-page.loading">
				<AuthLiveLine data-flx="auth.verify-email-page.verify-page.loading.live">
					<Trans>This only takes a moment.</Trans>
				</AuthLiveLine>
			</AuthStep>
		);
	}
	const backToSignIn = () => RouterUtils.transitionTo('/login');
	if (isSuccess) {
		return (
			<AuthStep
				title={<Trans>Email verified</Trans>}
				subtitle={<Trans>You're all set.</Trans>}
				subtitleRole="status"
				focusHeading
				data-flx="auth.verify-email-page.verify-page.success"
			>
				<AuthActions
					primary={
						<Button onClick={backToSignIn} data-flx="auth.verify-email-page.verify-page.link">
							{i18n._(CONTINUE_TO_APP_DESCRIPTOR, {productName: RuntimeConfig.productName})}
						</Button>
					}
					data-flx="auth.verify-email-page.verify-page.success-actions"
				/>
			</AuthStep>
		);
	}
	if (error?.type === VerificationErrorType.SERVER_ERROR) {
		return (
			<AuthStep
				title={<Trans>Couldn't verify your email</Trans>}
				subtitle={<Trans>Something went wrong on our end.</Trans>}
				subtitleRole="alert"
				focusHeading
				data-flx="auth.verify-email-page.verify-page.server-error"
			>
				<AuthActions
					primary={
						<Button onClick={retry} data-flx="auth.verify-email-page.verify-page.retry">
							{i18n._(TRY_AGAIN_DESCRIPTOR)}
						</Button>
					}
					secondary={
						<QuietButton onClick={backToSignIn} data-flx="auth.verify-email-page.verify-page.server-error.back">
							{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
						</QuietButton>
					}
					data-flx="auth.verify-email-page.verify-page.server-error-actions"
				/>
			</AuthStep>
		);
	}
	const expired = error?.type === VerificationErrorType.LINK_EXPIRED;
	return (
		<AuthStep
			title={expired ? <Trans>Link already used</Trans> : <Trans>Link didn't work</Trans>}
			subtitle={
				expired ? (
					<Trans>Sign in to see if your email is verified.</Trans>
				) : (
					<Trans>Sign in and we'll send you a new verification email.</Trans>
				)
			}
			subtitleRole="alert"
			focusHeading
			data-flx="auth.verify-email-page.verify-page.error"
		>
			<AuthActions
				primary={
					<Button onClick={backToSignIn} data-flx="auth.verify-email-page.verify-page.link--2">
						{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
					</Button>
				}
				data-flx="auth.verify-email-page.verify-page.error-actions"
			/>
		</AuthStep>
	);
});

const VerifyPage = observer(function VerifyPage() {
	const {i18n} = useLingui();
	useFluxerDocumentTitle(i18n._(VERIFY_EMAIL_DESCRIPTOR));
	useAuthPresentation({variant: AuthCardVariant.COMPACT});
	return (
		<AuthRuntimeTargetGate data-flx="auth.verify-email-page.runtime-target-gate">
			{(runtimeSnapshot) => (
				<VerifyEmailPageContent runtimeSnapshot={runtimeSnapshot} data-flx="auth.verify-email-page.content" />
			)}
		</AuthRuntimeTargetGate>
	);
});

export default VerifyPage;

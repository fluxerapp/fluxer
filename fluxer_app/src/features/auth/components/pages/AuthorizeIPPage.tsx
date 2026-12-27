// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {AuthRuntimeTargetGate} from '@app/features/auth/flow/AuthRuntimeTargetGate';
import {AuthActions, AuthProgressText, AuthStep} from '@app/features/auth/flow/AuthStep';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {useAuthTokenVerification} from '@app/features/auth/flow/useAuthTokenVerification';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {type VerificationError, VerificationErrorType} from '@app/features/auth/types/VerificationError';
import {BACK_TO_SIGN_IN_DESCRIPTOR, TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {Button} from '@app/features/ui/button/Button';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useCallback, useMemo} from 'react';

const AUTHORIZE_IP_DESCRIPTOR = msg({
	message: 'Approve new location',
	comment: 'Browser tab title of the page opened from the email that approves a sign-in from a new device or location.',
});
const renderErrorMessage = (error: VerificationError | null) => {
	if (!error) return null;
	switch (error.type) {
		case VerificationErrorType.LINK_EXPIRED:
			return <Trans>Sign in again to get a new link.</Trans>;
		default:
			return <Trans>Something went wrong on our end</Trans>;
	}
};

interface AuthorizeIPPageContentProps {
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
}

const AuthorizeIPPageContent = observer(function AuthorizeIPPageContent({
	runtimeSnapshot,
}: AuthorizeIPPageContentProps) {
	const requestTarget = useMemo(() => instanceTargetFromSnapshot(runtimeSnapshot), [runtimeSnapshot]);
	const verify = useCallback(
		(token: string) => AuthenticationCommands.authorizeIp(token, requestTarget),
		[requestTarget],
	);
	const {i18n} = useLingui();
	const {isLoading, isSuccess, error, retry} = useAuthTokenVerification(verify);
	if (isLoading) {
		return (
			<AuthStep
				title={i18n._(AUTHORIZE_IP_DESCRIPTOR)}
				subtitle={
					<AuthProgressText data-flx="auth.authorize-ip-page.loading.live">
						<Trans>This only takes a moment.</Trans>
					</AuthProgressText>
				}
				subtitleRole="status"
				data-flx="auth.authorize-ip-page.loading"
			/>
		);
	}
	const backToSignIn = () => RouterUtils.transitionTo('/login');
	if (isSuccess) {
		return (
			<AuthStep
				title={<Trans>Location approved</Trans>}
				subtitle={<Trans>You can close this page and finish signing in where you started.</Trans>}
				subtitleRole="status"
				focusHeading
				data-flx="auth.authorize-ip-page.success"
			>
				<AuthActions
					secondary={
						<QuietButton onClick={backToSignIn} data-flx="auth.authorize-ip-page.link">
							<Trans comment="Quiet link on the location approved page for signing in on the device that opened the email.">
								Sign in on this device instead
							</Trans>
						</QuietButton>
					}
					data-flx="auth.authorize-ip-page.success-actions"
				/>
			</AuthStep>
		);
	}
	const expired = error?.type === VerificationErrorType.LINK_EXPIRED;
	return (
		<AuthStep
			title={expired ? <Trans>Link expired</Trans> : <Trans>Couldn't approve this location</Trans>}
			subtitle={renderErrorMessage(error)}
			subtitleRole="alert"
			focusHeading
			data-flx="auth.authorize-ip-page.error"
		>
			{expired ? (
				<AuthActions
					primary={
						<Button onClick={backToSignIn} data-flx="auth.authorize-ip-page.link">
							{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
						</Button>
					}
					data-flx="auth.authorize-ip-page.error-actions"
				/>
			) : (
				<AuthActions
					primary={
						<Button onClick={retry} data-flx="auth.authorize-ip-page.retry">
							{i18n._(TRY_AGAIN_DESCRIPTOR)}
						</Button>
					}
					secondary={
						<QuietButton onClick={backToSignIn} data-flx="auth.authorize-ip-page.link">
							{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
						</QuietButton>
					}
					data-flx="auth.authorize-ip-page.error-actions"
				/>
			)}
		</AuthStep>
	);
});

const AuthorizeIPPage = observer(function AuthorizeIPPage() {
	const {i18n} = useLingui();
	useFluxerDocumentTitle(i18n._(AUTHORIZE_IP_DESCRIPTOR));
	useAuthPresentation({variant: AuthCardVariant.STANDARD});
	return (
		<AuthRuntimeTargetGate data-flx="auth.authorize-ip-page.runtime-target-gate">
			{(runtimeSnapshot) => (
				<AuthorizeIPPageContent runtimeSnapshot={runtimeSnapshot} data-flx="auth.authorize-ip-page.content" />
			)}
		</AuthRuntimeTargetGate>
	);
});

export default AuthorizeIPPage;

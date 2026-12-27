// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {AuthRuntimeTargetGate} from '@app/features/auth/flow/AuthRuntimeTargetGate';
import {useAuthSingleUseRequest} from '@app/features/auth/flow/AuthSingleUseRequest';
import {AuthActions, AuthProgressText, AuthStep} from '@app/features/auth/flow/AuthStep';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {toLoginSuccessPayload} from '@app/features/auth/state/AuthFlow';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {useAuthRuntimeTarget} from '@app/features/auth/state/AuthRuntimeTarget';
import {BACK_TO_SIGN_IN_DESCRIPTOR, TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import * as FormUtils from '@app/lib/forms';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useState} from 'react';

const SIGN_IN_LINK_EXPIRED_DESCRIPTOR = msg({
	message: 'This sign-in link expired or was already used.',
	comment: 'Shown when someone opens a one-time sign-in link that no longer works.',
});

function isExpiredLink(error: unknown): boolean {
	return (
		failureValidationErrors(error)?.some(
			(fault) => fault.code === ValidationErrorCodes.INVALID_OR_EXPIRED_AUTHORIZATION_TOKEN,
		) === true
	);
}

interface SignInLinkContentProps {
	readonly token: string;
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
	readonly onBack: () => void;
}

const SignInLinkContent = observer(function SignInLinkContent({
	token,
	runtimeSnapshot,
	onBack,
}: SignInLinkContentProps) {
	const {i18n} = useLingui();
	const runtimeTarget = useAuthRuntimeTarget();
	const [error, setError] = useState<{readonly message: string; readonly expired: boolean} | null>(null);
	const [attempt, setAttempt] = useState(0);
	const handleRetry = () => {
		setError(null);
		setAttempt((current) => current + 1);
	};
	useAuthSingleUseRequest(`${token}:${attempt}`, async (request) => {
		try {
			const response = await AuthenticationCommands.redeemSignInLink(
				token,
				instanceTargetFromSnapshot(runtimeSnapshot),
			);
			await AuthenticationCommands.completeLogin(
				{...toLoginSuccessPayload(response), runtimeSnapshot},
				{redirectPath: Routes.ME},
			);
			runtimeTarget.reset();
		} catch (failure) {
			if (AuthenticationCommands.showAccountRestriction(failure) || !request.isCurrent()) {
				return;
			}
			const expired = isExpiredLink(failure);
			setError({
				expired,
				message: expired ? i18n._(SIGN_IN_LINK_EXPIRED_DESCRIPTOR) : FormUtils.extractErrorMessage(i18n, failure),
			});
		}
	});
	if (error != null) {
		return (
			<AuthStep
				title={
					error.expired ? (
						<Trans comment="Heading when a one-time link no longer works because it expired or was used.">
							Link expired
						</Trans>
					) : (
						<Trans comment="Heading when a one-time sign-in link could not sign the person in.">
							Couldn't sign you in
						</Trans>
					)
				}
				subtitle={error.message}
				subtitleRole="alert"
				focusHeading
				data-flx="auth.sign-in-link-page.error"
			>
				{error.expired ? (
					<AuthActions
						primary={
							<Button onClick={onBack} data-flx="auth.sign-in-link-page.back-button">
								{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
							</Button>
						}
						data-flx="auth.sign-in-link-page.actions"
					/>
				) : (
					<AuthActions
						primary={
							<Button onClick={handleRetry} data-flx="auth.sign-in-link-page.retry-button">
								{i18n._(TRY_AGAIN_DESCRIPTOR)}
							</Button>
						}
						secondary={
							<QuietButton onClick={onBack} data-flx="auth.sign-in-link-page.back-button">
								{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
							</QuietButton>
						}
						data-flx="auth.sign-in-link-page.actions"
					/>
				)}
			</AuthStep>
		);
	}
	return (
		<AuthStep
			title={<Trans>Signing you in</Trans>}
			subtitle={
				<AuthProgressText data-flx="auth.sign-in-link-page.processing-hint">
					<Trans>This only takes a moment.</Trans>
				</AuthProgressText>
			}
			subtitleRole="status"
			data-flx="auth.sign-in-link-page.processing"
		/>
	);
});

interface SignInLinkPageProps {
	readonly token: string;
	readonly onBack: () => void;
}

export const SignInLinkPage = observer(function SignInLinkPage({token, onBack}: SignInLinkPageProps) {
	useAuthPresentation({variant: AuthCardVariant.COMPACT});
	return (
		<AuthRuntimeTargetGate data-flx="auth.sign-in-link-page.runtime-target-gate">
			{(runtimeSnapshot) => (
				<SignInLinkContent
					token={token}
					runtimeSnapshot={runtimeSnapshot}
					onBack={onBack}
					data-flx="auth.sign-in-link-page.content"
				/>
			)}
		</AuthRuntimeTargetGate>
	);
});

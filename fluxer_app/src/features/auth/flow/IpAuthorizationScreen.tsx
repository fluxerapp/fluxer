// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {AuthFormStatus, rateLimitRetrySeconds} from '@app/features/auth/flow/AuthFormStatus';
import {
	AccountChip,
	AuthActions,
	AuthLiveLine,
	AuthNote,
	AuthStep,
	authStepStyles,
} from '@app/features/auth/flow/AuthStep';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {type StepTitleChangeHandler, useReportStepTitle} from '@app/features/auth/flow/useReportStepTitle';
import {formatCountdown} from '@app/features/auth/hooks/useResendCooldown';
import type {IpAuthorizationChallenge, LoginSuccessPayload} from '@app/features/auth/state/AuthFlow';
import {BACK_TO_SIGN_IN_DESCRIPTOR, TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {
	formatRateLimitDuration,
	RATE_LIMITED_DURATION_BODY_DESCRIPTOR,
} from '@app/features/i18n/utils/RateLimitDuration';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {useCallback, useEffect, useRef, useState} from 'react';

type PollingState = 'polling' | 'error' | 'expired';

interface IpAuthorizationScreenProps {
	challenge: IpAuthorizationChallenge;
	runtimeSnapshot: RuntimeConfigSnapshot;
	onAuthorized: (payload: LoginSuccessPayload) => Promise<void> | void;
	onBack?: () => void;
	onStepTitleChange?: StepTitleChangeHandler | null;
}

const POLL_INTERVAL_MS = 2000;
const MAX_POLL_ERRORS = 3;
const CHECK_YOUR_EMAIL_DESCRIPTOR = msg({
	message: 'Check your email',
	comment:
		'Heading of the screen shown after signing in from a new device or location, while it waits for the emailed approval link.',
});
const APPROVAL_EXPIRED_DESCRIPTOR = msg({
	message: 'Link expired',
	comment: 'Heading shown when the emailed approval link for a sign-in from a new device or location timed out.',
});
const RESEND_FAILED_DESCRIPTOR = msg({
	message: "Couldn't send the email again. Try again in a moment.",
	comment: 'Status on the new device or location screen when sending the approval email again failed.',
});
const CONNECTION_LOST_DESCRIPTOR = msg({
	message: 'Connection lost',
	comment: 'Heading of the IP authorization screen when it can no longer check whether the link was used.',
});
const TITLE_BY_STATE: Record<PollingState, MessageDescriptor> = {
	polling: CHECK_YOUR_EMAIL_DESCRIPTOR,
	error: CONNECTION_LOST_DESCRIPTOR,
	expired: APPROVAL_EXPIRED_DESCRIPTOR,
};
const logger = new Logger('IpAuthorizationScreen');

function isExpiredAuthorizationTicket(error: unknown): boolean {
	return (failureValidationErrors(error) ?? []).some(
		(fault) => fault.code === ValidationErrorCodes.INVALID_OR_EXPIRED_AUTHORIZATION_TICKET,
	);
}
const IpAuthorizationScreen = ({
	challenge,
	runtimeSnapshot,
	onAuthorized,
	onBack,
	onStepTitleChange = null,
}: IpAuthorizationScreenProps) => {
	const {i18n} = useLingui();
	const [resendUsed, setResendUsed] = useState(false);
	const [resendIn, setResendIn] = useState(challenge.resendAvailableIn);
	const [pollingState, setPollingState] = useState<PollingState>('polling');
	const [resendError, setResendError] = useState<string | null>(null);
	const [resending, setResending] = useState(false);
	const title = i18n._(TITLE_BY_STATE[pollingState]);
	useReportStepTitle(onStepTitleChange, title);
	const onAuthorizedRef = useRef(onAuthorized);
	onAuthorizedRef.current = onAuthorized;
	useEffect(() => {
		setResendUsed(false);
		setResendIn(challenge.resendAvailableIn);
		setPollingState('polling');
	}, [challenge]);
	const isPolling = pollingState === 'polling';
	useEffect(() => {
		if (!isPolling) return;
		let pollTimeout: NodeJS.Timeout | null = null;
		let isMounted = true;
		let consecutiveErrors = 0;
		const poll = async () => {
			if (!isMounted) return;
			try {
				const result = await AuthenticationCommands.pollIpAuthorization({
					ticket: challenge.ticket,
					target: instanceTargetFromSnapshot(runtimeSnapshot),
				});
				if (!isMounted) return;
				if (result.completed && result.token && result.user_id) {
					const userData = AuthenticationCommands.authResponseUserToUserData(result.user);
					await onAuthorizedRef.current({
						token: result.token,
						userId: result.user_id,
						...(userData ? {userData} : {}),
					});
					return;
				}
				consecutiveErrors = 0;
				pollTimeout = setTimeout(poll, POLL_INTERVAL_MS);
			} catch (error) {
				if (!isMounted) return;
				if (isExpiredAuthorizationTicket(error)) {
					setPollingState('expired');
					return;
				}
				consecutiveErrors++;
				if (consecutiveErrors >= MAX_POLL_ERRORS) {
					setPollingState('error');
					logger.error('Failed to poll IP authorization after max retries', error);
				} else {
					pollTimeout = setTimeout(poll, POLL_INTERVAL_MS);
				}
			}
		};
		poll();
		return () => {
			isMounted = false;
			if (pollTimeout) {
				clearTimeout(pollTimeout);
			}
		};
	}, [challenge.ticket, isPolling, runtimeSnapshot]);
	useEffect(() => {
		if (resendIn <= 0) return;
		const interval = setInterval(() => {
			setResendIn((prev) => (prev > 0 ? prev - 1 : 0));
		}, 1000);
		return () => clearInterval(interval);
	}, [resendIn]);
	const handleResend = useCallback(async () => {
		if (resendIn > 0 || resending) return;
		setResending(true);
		try {
			await AuthenticationCommands.resendIpAuthorization({
				ticket: challenge.ticket,
				target: instanceTargetFromSnapshot(runtimeSnapshot),
			});
			setResendUsed(true);
			setResendIn(30);
			setResendError(null);
		} catch (error) {
			logger.error('Failed to resend IP authorization email', error);
			if (isExpiredAuthorizationTicket(error)) {
				setPollingState('expired');
				return;
			}
			const retry = rateLimitRetrySeconds(error);
			setResendError(
				retry === null
					? i18n._(RESEND_FAILED_DESCRIPTOR)
					: i18n._(RATE_LIMITED_DURATION_BODY_DESCRIPTOR, {duration: formatRateLimitDuration(i18n, retry)}),
			);
		} finally {
			setResending(false);
		}
	}, [challenge.ticket, i18n, resendIn, resending, runtimeSnapshot]);
	const handleRetry = useCallback(() => {
		setPollingState('polling');
	}, []);
	const renderDescription = () => {
		if (pollingState === 'error') {
			return <Trans>Check your connection. We'll keep waiting once you're back online.</Trans>;
		}
		if (pollingState === 'expired') {
			return <Trans>Sign in again to get a new link.</Trans>;
		}
		return (
			<Trans comment="Shown after signing in from a new device or location, under the heading. The email chip below shows the address.">
				We emailed you a link to approve this new location. The link works for 15 minutes.
			</Trans>
		);
	};
	const countdown = formatCountdown(resendIn);
	const renderPrimaryAction = () => {
		if (pollingState === 'error') {
			return (
				<Button onClick={handleRetry} data-flx="auth.flow.ip-authorization-screen.button.retry">
					{i18n._(TRY_AGAIN_DESCRIPTOR)}
				</Button>
			);
		}
		if (pollingState === 'expired') {
			if (!onBack) return null;
			return (
				<Button onClick={onBack} data-flx="auth.flow.ip-authorization-screen.button.sign-in-again">
					{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
				</Button>
			);
		}
		return null;
	};
	const backAction =
		onBack == null || pollingState === 'expired' ? null : (
			<QuietButton onClick={onBack} data-flx="auth.flow.ip-authorization-screen.button.back">
				{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
			</QuietButton>
		);
	const resendWaitLine = resendUsed ? (
		<Trans comment="Hint on the new location screen right after the approval email was sent again. countdown is a time like 0:29.">
			Sent again. You can{' '}
			<span className={authStepStyles.nowrap} data-flx="auth.flow.ip-authorization-screen.span">
				resend in {countdown}
			</span>
			.
		</Trans>
	) : (
		<Trans comment="Hint on the new device or location screen while the approval email cannot be sent again yet. countdown is a time like 0:29.">
			Didn't get it? Check spam, or{' '}
			<span className={authStepStyles.nowrap} data-flx="auth.flow.ip-authorization-screen.span--2">
				resend in {countdown}
			</span>
			.
		</Trans>
	);
	const resendLine =
		resendIn > 0 ? (
			resendWaitLine
		) : (
			<Trans comment="Hint on the new device or location screen once the approval email can be sent again. The button sends it again.">
				Didn't get it? Check spam, or{' '}
				<QuietButton
					inline
					disabled={resending}
					onClick={() => void handleResend()}
					data-flx="auth.flow.ip-authorization-screen.button.resend"
				>
					send the email again
				</QuietButton>
				.
			</Trans>
		);
	return (
		<AuthStep
			title={title}
			showTitle={onStepTitleChange == null}
			subtitle={renderDescription()}
			subtitleRole={pollingState === 'polling' ? 'status' : 'alert'}
			chip={
				<AccountChip
					email={challenge.email}
					onChange={onBack ?? null}
					data-flx="auth.flow.ip-authorization-screen.chip"
				/>
			}
			focusHeading
			data-flx="auth.flow.ip-authorization-screen.container"
		>
			<AuthFormStatus message={resendError} data-flx="auth.flow.ip-authorization-screen.resend-status" />
			{pollingState === 'polling' ? (
				<>
					<AuthLiveLine data-flx="auth.flow.ip-authorization-screen.waiting">
						<Trans>Waiting for approval</Trans>
					</AuthLiveLine>
					<AuthNote role="status" data-flx="auth.flow.ip-authorization-screen.resend">
						{resendLine}
					</AuthNote>
				</>
			) : null}
			<AuthActions
				primary={renderPrimaryAction()}
				secondary={backAction}
				data-flx="auth.flow.ip-authorization-screen.actions"
			/>
		</AuthStep>
	);
};

export default IpAuthorizationScreen;

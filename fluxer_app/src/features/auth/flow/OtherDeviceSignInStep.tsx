// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import {AuthActions, AuthStep} from '@app/features/auth/flow/AuthStep';
import {resolveSignInAddress} from '@app/features/auth/flow/auth_login_core/AuthLoginBrowserStep';
import {HandoffCodeTile} from '@app/features/auth/flow/HandoffCodeDisplay';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import type {LoginSuccessPayload} from '@app/features/auth/state/AuthFlow';
import {BACK_DESCRIPTOR, TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {currentInstanceTarget} from '@app/features/platform/transport/InstanceHTTP';
import {Button} from '@app/features/ui/button/Button';
import * as FormUtils from '@app/lib/forms';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {useCallback, useEffect, useRef, useState} from 'react';

export const SIGN_IN_FROM_ANOTHER_DEVICE_DESCRIPTOR = msg({
	message: 'Use another device',
	comment: 'Row on the other ways to sign in screen. A device that is already signed in approves this one with a code.',
});
export const SIGN_IN_FROM_ANOTHER_DEVICE_HINT_DESCRIPTOR = msg({
	message: "Approve from a device that's signed in.",
	comment: 'Second line of the Use another device row on the other ways to sign in screen.',
});
const USE_ANOTHER_DEVICE_DESCRIPTOR = msg({
	message: 'Use another device',
	comment: 'Heading of the screen that shows a code to approve this sign-in from a device that is already signed in.',
});
const SUBTITLE_DESCRIPTOR = msg({
	message: "Use a phone or computer where you're already signed in.",
	comment: 'Text under the heading of the Sign in from another device screen.',
});
const CODE_EXPIRED_TITLE_DESCRIPTOR = msg({
	message: 'Code expired',
	comment: 'Heading of the Sign in from another device screen when the shown code timed out.',
});
const CODE_EXPIRED_DESCRIPTOR = msg({
	message: 'Get a new code to keep going.',
	comment: 'Text under the Code expired heading on the Sign in from another device screen.',
});
const GET_NEW_CODE_DESCRIPTOR = msg({
	message: 'Get a new code',
	comment: 'Primary button on the Sign in from another device screen after the code expired.',
});

const POLL_INTERVAL_MS = 2000;

function secondsUntil(expiresAt: string | null): number | null {
	if (expiresAt === null) return null;
	return Math.max(0, Math.ceil((new Date(expiresAt).getTime() - Date.now()) / 1000));
}

function useRemainingSeconds(expiresAt: string | null): number | null {
	const [remaining, setRemaining] = useState(() => secondsUntil(expiresAt));
	useEffect(() => {
		setRemaining(secondsUntil(expiresAt));
		if (expiresAt === null) return;
		const timer = setInterval(() => {
			const next = secondsUntil(expiresAt);
			setRemaining(next);
			if (next === 0) clearInterval(timer);
		}, 500);
		return () => clearInterval(timer);
	}, [expiresAt]);
	return remaining;
}

interface OtherDeviceSignInStepProps {
	readonly onSuccess: (payload: LoginSuccessPayload) => Promise<void>;
	readonly onBack: () => void;
}

export function OtherDeviceSignInStep({onSuccess, onBack}: OtherDeviceSignInStepProps) {
	const {i18n} = useLingui();
	const [code, setCode] = useState<string | null>(null);
	const [expiresAt, setExpiresAt] = useState<string | null>(null);
	const [generating, setGenerating] = useState(false);
	const [error, setError] = useState<string | null>(null);
	const pollSecretRef = useRef<string | null>(null);
	const onSuccessRef = useRef(onSuccess);
	onSuccessRef.current = onSuccess;
	const remaining = useRemainingSeconds(expiresAt);
	const expired = remaining === 0;
	const generate = useCallback(async () => {
		setGenerating(true);
		setError(null);
		setCode(null);
		setExpiresAt(null);
		try {
			const result = await AuthenticationCommands.initiateDesktopHandoff(currentInstanceTarget());
			pollSecretRef.current = result.poll_secret ?? null;
			setCode(result.code);
			setExpiresAt(result.expires_at);
		} catch (caught) {
			setError(FormUtils.extractErrorMessage(i18n, caught));
		} finally {
			setGenerating(false);
		}
	}, [i18n]);
	useEffect(() => {
		void generate();
	}, [generate]);
	useEffect(() => {
		if (code === null || expired) return;
		let active = true;
		const timer = setInterval(async () => {
			if (!active) return;
			try {
				const result = await AuthenticationCommands.pollDesktopHandoffStatus(
					code,
					pollSecretRef.current,
					currentInstanceTarget(),
				);
				if (!active) return;
				if (result.status === 'completed' && result.token && result.user_id) {
					active = false;
					clearInterval(timer);
					const userData = AuthenticationCommands.authResponseUserToUserData(result.user);
					await onSuccessRef.current({
						token: result.token,
						userId: result.user_id,
						...(userData ? {userData} : {}),
					});
				} else if (result.status === 'expired') {
					active = false;
					clearInterval(timer);
					setExpiresAt(new Date(0).toISOString());
				}
			} catch {
				active = false;
				clearInterval(timer);
			}
		}, POLL_INTERVAL_MS);
		return () => {
			active = false;
			clearInterval(timer);
		};
	}, [code, expired]);
	const signInAddress = resolveSignInAddress(RuntimeConfig.webAppEndpoint);
	const failed = error !== null;
	const showExpired = expired && !failed;
	return (
		<AuthStep
			title={i18n._(showExpired ? CODE_EXPIRED_TITLE_DESCRIPTOR : USE_ANOTHER_DEVICE_DESCRIPTOR)}
			subtitle={i18n._(showExpired ? CODE_EXPIRED_DESCRIPTOR : SUBTITLE_DESCRIPTOR)}
			subtitleRole={showExpired ? 'status' : undefined}
			focusHeading
			data-flx="auth.flow.other-device-sign-in"
		>
			<AuthFormStatus message={error} data-flx="auth.flow.other-device-sign-in.status" />
			{failed || expired ? null : (
				<HandoffCodeTile
					code={generating ? null : code}
					remainingSeconds={remaining}
					caption={
						<Trans comment="One line explanation in the desktop app above the code. signInAddress is the web address of the sign-in page, such as web.fluxer.app/login?handoff=1.">
							On your other device, sign in at {signInAddress} and enter this code when asked.
						</Trans>
					}
					data-flx="auth.flow.other-device-sign-in-step.handoff-code-tile"
				/>
			)}
			<AuthActions
				primary={
					failed || expired ? (
						<Button onClick={() => void generate()} data-flx="auth.flow.other-device-sign-in.button.retry">
							{i18n._(failed ? TRY_AGAIN_DESCRIPTOR : GET_NEW_CODE_DESCRIPTOR)}
						</Button>
					) : null
				}
				secondary={
					<QuietButton onClick={onBack} data-flx="auth.flow.other-device-sign-in.button.back">
						{i18n._(BACK_DESCRIPTOR)}
					</QuietButton>
				}
				data-flx="auth.flow.other-device-sign-in.actions"
			/>
		</AuthStep>
	);
}

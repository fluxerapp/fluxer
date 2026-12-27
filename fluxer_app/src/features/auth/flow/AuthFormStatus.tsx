// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/flow/AuthPageStyles.module.css';
import stepStyles from '@app/features/auth/flow/AuthStep.module.css';
import {formatCountdown, useResendCooldown} from '@app/features/auth/hooks/useResendCooldown';
import {formatRateLimitDuration} from '@app/features/i18n/utils/RateLimitDuration';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {failureRetryAfterSeconds} from '@app/features/platform/utils/ResponseInspection';
import {HttpStatus} from '@fluxer/constants/src/HttpConstants';
import {MS_PER_SECOND} from '@fluxer/date_utils/src/DateConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {WarningCircleIcon} from '@phosphor-icons/react';
import {type ReactNode, useCallback, useEffect, useRef, useState} from 'react';

const TOO_MANY_ATTEMPTS_DESCRIPTOR = msg({
	message: 'Too many attempts. Try again in {duration}.',
	comment:
		'Status on a sign-in or sign-up screen after too many tries. duration is a short localized length of time, such as "2 minutes", and counts down.',
});
const TRY_AGAIN_IN_COUNTDOWN_DESCRIPTOR = msg({
	message: 'Too many attempts. Try again in {countdown}.',
	comment:
		'Line under the field on a sign-in or sign-up screen after too many tries, while the main button is disabled. countdown is a time like 0:40 that counts down.',
});
const YOU_CAN_TRY_AGAIN_DESCRIPTOR = msg({
	message: 'You can try again now.',
	comment: 'Status on a sign-in or sign-up screen when the wait after too many tries is over.',
});

export function rateLimitRetrySeconds(error: unknown): number | null {
	if (!(error instanceof HttpError) || error.status !== HttpStatus.TOO_MANY_REQUESTS) return null;
	const seconds = failureRetryAfterSeconds(error);
	return seconds != null && seconds > 0 ? seconds : null;
}

export interface AuthRateLimit {
	readonly limited: boolean;
	readonly notice: string | null;
	readonly announcement: string | null;
	readonly absorb: (error: unknown) => boolean;
}

export function useAuthRateLimit(): AuthRateLimit {
	const {i18n} = useLingui();
	const [until, setUntil] = useState<number | null>(null);
	const [announcement, setAnnouncement] = useState<string | null>(null);
	const seconds = useResendCooldown(until);
	const limited = seconds > 0;
	const wasLimited = useRef(false);
	useEffect(() => {
		if (wasLimited.current && !limited) setAnnouncement(i18n._(YOU_CAN_TRY_AGAIN_DESCRIPTOR));
		wasLimited.current = limited;
	}, [i18n, limited]);
	const absorb = useCallback(
		(error: unknown) => {
			const retry = rateLimitRetrySeconds(error);
			if (retry === null) return false;
			setUntil(Date.now() + retry * MS_PER_SECOND);
			setAnnouncement(i18n._(TOO_MANY_ATTEMPTS_DESCRIPTOR, {duration: formatRateLimitDuration(i18n, retry)}));
			return true;
		},
		[i18n],
	);
	const notice = limited ? i18n._(TRY_AGAIN_IN_COUNTDOWN_DESCRIPTOR, {countdown: formatCountdown(seconds)}) : null;
	return {limited, notice, announcement, absorb};
}

interface AuthFormStatusProps {
	readonly message: string | null;
	readonly announcement?: string | null;
	readonly children?: ReactNode;
	readonly 'data-flx': string;
}

export function AuthFormStatus({message, announcement, children, 'data-flx': dataFlx}: AuthFormStatusProps) {
	const separateAnnouncement = announcement !== undefined;
	const hasActions = children !== undefined && children !== null;
	if (message === null && !separateAnnouncement) return null;
	return (
		<div className={message === null ? stepStyles.statusSlotEmpty : undefined} data-flx={dataFlx}>
			{message === null ? null : (
				<div
					className={stepStyles.status}
					role={separateAnnouncement ? undefined : 'alert'}
					data-flx={`${dataFlx}.message`}
				>
					<WarningCircleIcon
						weight="fill"
						className={stepStyles.statusIconGlyph}
						aria-hidden="true"
						data-flx={`${dataFlx}.icon`}
					/>
					<div data-flx={`${dataFlx}.content`}>
						<p className={stepStyles.statusText} dir="auto" data-flx={`${dataFlx}.text`}>
							{message}
						</p>
						{hasActions ? (
							<div className={stepStyles.statusActions} data-flx={`${dataFlx}.actions`}>
								{children}
							</div>
						) : null}
					</div>
				</div>
			)}
			{separateAnnouncement ? (
				<p
					className={styles.visuallyHidden}
					role="status"
					aria-live="polite"
					aria-atomic="true"
					data-flx={`${dataFlx}.live`}
				>
					{announcement ?? ''}
				</p>
			) : null}
		</div>
	);
}

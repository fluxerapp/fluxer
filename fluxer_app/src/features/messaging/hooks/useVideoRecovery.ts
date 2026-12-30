// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	claimFreshRound,
	forgetFreshRounds,
	isOnScreen,
	onRecoveryWake,
} from '@app/features/messaging/utils/ImageCacheUtils';
import {MEDIA_RETRY_FRESH_ROUND_FAILURES, mediaRetryDelayMs} from '@app/features/messaging/utils/MediaRetryConstants';
import {type RefObject, useCallback, useEffect, useState} from 'react';

interface VideoRecoveryState {
	src: string;
	attempt: number;
	failures: number;
	waiting: boolean;
}

const freshState = (src: string): VideoRecoveryState => ({src, attempt: 0, failures: 0, waiting: false});

export function useVideoRecovery(
	src: string,
	videoRef: RefObject<HTMLVideoElement | null>,
): {
	attempt: number;
	failed: boolean;
	onError: () => void;
	onLoaded: () => void;
} {
	const [state, setState] = useState(() => freshState(src));
	const current = state.src === src ? state : freshState(src);
	const {waiting, failures} = current;
	useEffect(() => {
		if (!waiting) return;
		const retry = (nextFailures: number) =>
			setState((value) =>
				value.src === src && value.waiting
					? {...value, attempt: value.attempt + 1, failures: nextFailures, waiting: false}
					: value,
			);
		const delay = mediaRetryDelayMs(failures);
		const stopWake = onRecoveryWake((fresh) => {
			const video = videoRef.current;
			if (fresh && video != null && isOnScreen(video) && claimFreshRound(src))
				retry(Math.min(failures, MEDIA_RETRY_FRESH_ROUND_FAILURES));
			else if (!fresh && delay !== null) retry(failures);
		});
		const timer = delay === null ? 0 : window.setTimeout(() => retry(failures), delay);
		return () => {
			stopWake();
			window.clearTimeout(timer);
		};
	}, [waiting, failures, src, videoRef]);
	const onError = useCallback(
		() =>
			setState((value) => {
				const base = value.src === src ? value : freshState(src);
				return base.waiting ? base : {...base, failures: base.failures + 1, waiting: true};
			}),
		[src],
	);
	const onLoaded = useCallback(() => {
		forgetFreshRounds(src);
		setState((value) => (value.src === src && value.failures > 0 ? {...value, failures: 0} : value));
	}, [src]);
	return {attempt: current.attempt, failed: failures > 0, onError, onLoaded};
}

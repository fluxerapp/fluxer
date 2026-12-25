// SPDX-License-Identifier: AGPL-3.0-or-later

import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {type RefObject, useCallback, useRef, useState} from 'react';

type StateEquality<T> = (previous: T, next: T) => boolean;

export function useRequestedState<T>(
	initialState: T | (() => T),
	isEqual: StateEquality<T> = Object.is,
): readonly [T, (next: T) => void, RefObject<T>] {
	const [state, setState] = useState(initialState);
	const requestedRef = useRef(state);
	const request = useCallback(
		(next: T) => {
			if (!isFluxerVoiceSwitchOn()) {
				requestedRef.current = next;
				setState((previous) => (isEqual(previous, next) ? previous : next));
				return;
			}
			if (isEqual(requestedRef.current, next)) return;
			requestedRef.current = next;
			setState(() => next);
		},
		[isEqual],
	);
	return [state, request, requestedRef];
}

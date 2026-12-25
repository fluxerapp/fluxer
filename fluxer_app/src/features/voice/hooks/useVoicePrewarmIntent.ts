// SPDX-License-Identifier: AGPL-3.0-or-later

import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {HOVER_INTENT_MS} from '@app/features/voice/presentation/VoicePresentationTimings';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {useCallback, useEffect, useMemo, useRef} from 'react';

export interface VoicePrewarmIntentHandlers {
	readonly onPointerEnter: () => void;
	readonly onPointerLeave: () => void;
	readonly onFocus: () => void;
	readonly onBlur: () => void;
}

export function useVoicePrewarmIntent(prewarm: (() => void) | null): VoicePrewarmIntentHandlers {
	const timer = useRef<number | null>(null);
	const prewarmRef = useRef(prewarm);
	prewarmRef.current = prewarm;
	const voiceViewInSight = prewarm !== null;
	useEffect(() => {
		if (voiceViewInSight) VoiceRuntime.noteVoiceViewInSight();
	}, [voiceViewInSight]);
	const cancel = useCallback(() => {
		if (timer.current === null) return;
		window.clearTimeout(timer.current);
		timer.current = null;
	}, []);
	const schedule = useCallback(() => {
		if (prewarmRef.current === null || timer.current !== null || !isFluxerVoiceSwitchOn()) return;
		timer.current = window.setTimeout(() => {
			timer.current = null;
			prewarmRef.current?.();
		}, HOVER_INTENT_MS);
	}, []);
	useEffect(() => cancel, [cancel]);
	return useMemo(
		() => ({onPointerEnter: schedule, onPointerLeave: cancel, onFocus: schedule, onBlur: cancel}),
		[schedule, cancel],
	);
}

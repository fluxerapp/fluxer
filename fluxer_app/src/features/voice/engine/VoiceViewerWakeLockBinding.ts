// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import {
	isFluxerVoiceCaptureActive,
	subscribeFluxerVoiceCaptureActive,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {
	type ScreenWakeLockLike,
	VoiceViewerWakeLock,
	viewerWantsDisplayAwake,
} from '@app/features/voice/engine/VoiceCallPower';
import {voiceMediaGraphStore} from '@app/features/voice/engine/VoiceMediaGraphStore';

const logger = new Logger('VoiceViewerWakeLock');

function screenWakeLock(): ScreenWakeLockLike | null {
	return 'wakeLock' in navigator ? navigator.wakeLock : null;
}

export function startVoiceViewerWakeLock(): () => void {
	const lock = new VoiceViewerWakeLock({
		host: getElectronAPI,
		wakeLock: screenWakeLock,
		onError: (error) => logger.debug('Screen wake lock request failed', {error}),
	});
	const recompute = (): void => {
		lock.update(
			viewerWantsDisplayAwake(
				(MediaEngine.connected || MediaEngine.reconnecting) && isFluxerVoiceCaptureActive(),
				voiceMediaGraphStore.getGraphSnapshot(),
				document.visibilityState,
			),
		);
	};
	const stopGraph = voiceMediaGraphStore.subscribe(recompute);
	const stopEngine = MediaEngine.subscribe(recompute);
	const stopCapture = subscribeFluxerVoiceCaptureActive(recompute);
	document.addEventListener('visibilitychange', recompute);
	recompute();
	return () => {
		stopGraph();
		stopEngine();
		stopCapture();
		document.removeEventListener('visibilitychange', recompute);
		lock.dispose();
	};
}

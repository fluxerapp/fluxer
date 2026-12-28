// SPDX-License-Identifier: AGPL-3.0-or-later

import {handleMediaPermissionBlocked} from '@app/features/permissions/system/commands/MacPermissionsModalCommands';
import MediaPermission from '@app/features/permissions/system/state/MediaPermission';
import {ensureMacPermission} from '@app/features/permissions/system/utils/MacPermissionGate';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {
	MIC_TEST_MONITOR_DELAY_MS,
	MicTestCallPause,
	type MicTestEngine,
	micTestMeterLevel,
	micTestMonitorGain,
	micTestPeakLevel,
} from '@app/features/user/components/modals/tabs/hooks/MicTestModel';
import {
	type MicTestSession,
	type MicTestSessionContext,
	startFluxerVoiceMicTest,
	startLiveKitMicTest,
} from '@app/features/user/components/modals/tabs/hooks/MicTestSessions';
import type {Room} from '@app/features/voice/call/CallModel';
import {expectedCaptureEngine} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import {isFluxerVoiceRoom} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {micTestCaptureHold} from '@app/features/voice/engine/VoiceCaptureHold';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {beginMicrophoneSession} from '@app/features/voice/utils/noise_suppression/DeepFilter';
import NoiseSuppressionAvailability from '@app/features/voice/utils/noise_suppression/NoiseSuppressionAvailability';
import type {VoiceNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionBackends';
import {readRequestedNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionRuntime';
import {
	resolveFluxerVoiceCaptureFromState,
	type VoiceProcessingMode,
} from '@app/features/voice/utils/VoiceProcessingProfile';
import {boostedVoiceVolumePercentToTrackVolume} from '@app/features/voice/utils/VoiceVolumeUtils';
import {useCallback, useEffect, useMemo, useRef, useState, useSyncExternalStore} from 'react';

const logger = new Logger('useMicTest');

export interface MicTestSettings {
	inputDeviceId: string;
	outputDeviceId: string;
	inputVolume: number;
	outputVolume: number;
	echoCancellation: boolean;
	autoGainControl: boolean;
	voiceProcessingMode: VoiceProcessingMode;
	stereoMicrophone: boolean;
}

const micTestCallPause = new MicTestCallPause();

function readEffectiveNoiseSuppressionBackend(): VoiceNoiseSuppressionBackend {
	return NoiseSuppressionAvailability.resolveEffectiveBackend(readRequestedNoiseSuppressionBackend());
}

function connectedRoom(): Room | null {
	return VoiceRuntime.connected ? VoiceRuntime.room : null;
}

function currentMicTestEngine(): MicTestEngine {
	const room = connectedRoom();
	if (room === null) return expectedCaptureEngine();
	return isFluxerVoiceRoom(room) ? 'fluxerVoice' : 'livekit';
}

export const useMicTest = (settings: MicTestSettings) => {
	const [isTesting, setIsTesting] = useState(false);
	const [isStarting, setIsStarting] = useState(false);
	const [level, setLevel] = useState(0);
	const [peakLevel, setPeakLevel] = useState(0);
	const [playback, setPlayback] = useState(true);
	const [callPaused, setCallPaused] = useState(false);
	const runtimeVersion = useVoiceRuntimeVersion();
	const sessionRef = useRef<MicTestSession | null>(null);
	const pauseTokenRef = useRef<number | null>(null);
	const pausedRoomRef = useRef<Room | null>(null);
	const animationFrameRef = useRef<number | null>(null);
	const peakRef = useRef({level: 0, at: 0});
	const isStartingRef = useRef(false);
	const attemptRef = useRef(0);
	const abortRef = useRef<AbortController | null>(null);
	const activeCaptureSignatureRef = useRef<string | null>(null);
	const monitorGain = micTestMonitorGain(playback, boostedVoiceVolumePercentToTrackVolume(settings.outputVolume));
	const monitorGainRef = useRef(monitorGain);
	monitorGainRef.current = monitorGain;
	const micExplicitlyDenied = MediaPermission.microphoneExplicitlyDenied;
	const noiseSuppressionBackend = useSyncExternalStore(
		NoiseSuppressionAvailability.subscribe,
		readEffectiveNoiseSuppressionBackend,
	);
	const captureSignature = useMemo(
		() =>
			JSON.stringify({
				inputDeviceId: settings.inputDeviceId,
				outputDeviceId: settings.outputDeviceId,
				echoCancellation: settings.echoCancellation,
				autoGainControl: settings.autoGainControl,
				voiceProcessingMode: settings.voiceProcessingMode,
				stereoMicrophone: settings.stereoMicrophone,
				noiseSuppressionBackend,
			}),
		[
			settings.autoGainControl,
			settings.echoCancellation,
			settings.inputDeviceId,
			settings.outputDeviceId,
			settings.stereoMicrophone,
			settings.voiceProcessingMode,
			noiseSuppressionBackend,
		],
	);
	const showLevel = useCallback((rms: number) => {
		const next = micTestMeterLevel(rms);
		const now = performance.now();
		const peak = micTestPeakLevel(peakRef.current.level, next, peakRef.current.at === 0 ? 0 : now - peakRef.current.at);
		peakRef.current = {level: peak, at: now};
		setLevel(next);
		setPeakLevel(peak);
	}, []);
	const pollLevel = useCallback(() => {
		const rms = sessionRef.current?.readLevel() ?? null;
		if (rms === null) return;
		showLevel(rms);
		animationFrameRef.current = requestAnimationFrame(pollLevel);
	}, [showLevel]);
	const resumeCall = useCallback(() => {
		const token = pauseTokenRef.current;
		pauseTokenRef.current = null;
		pausedRoomRef.current = null;
		if (token !== null) micTestCallPause.resume(token);
		setCallPaused(false);
	}, []);
	const endTest = useCallback(
		(releaseCall: boolean) => {
			attemptRef.current++;
			abortRef.current?.abort();
			abortRef.current = null;
			isStartingRef.current = false;
			setIsStarting(false);
			if (animationFrameRef.current !== null) {
				cancelAnimationFrame(animationFrameRef.current);
				animationFrameRef.current = null;
			}
			const session = sessionRef.current;
			sessionRef.current = null;
			session?.dispose();
			if (releaseCall) resumeCall();
			peakRef.current = {level: 0, at: 0};
			setIsTesting(false);
			setLevel(0);
			setPeakLevel(0);
		},
		[resumeCall],
	);
	const stop = useCallback(() => endTest(true), [endTest]);
	const start = useCallback(async () => {
		if (isStartingRef.current) return;
		if (micExplicitlyDenied) {
			handleMediaPermissionBlocked('microphone');
			return;
		}
		endTest(pauseTokenRef.current === null);
		const attempt = ++attemptRef.current;
		const controller = new AbortController();
		abortRef.current = controller;
		const isCurrent = () => attempt === attemptRef.current && !controller.signal.aborted;
		isStartingRef.current = true;
		setIsStarting(true);
		try {
			const warmedLiveKit = currentMicTestEngine() === 'livekit';
			if (warmedLiveKit) beginMicrophoneSession(controller.signal);
			const nativeResult = await ensureMacPermission('microphone', {behavior: 'interactive'});
			if (!isCurrent()) return;
			switch (nativeResult) {
				case 'granted':
				case 'unsupported-platform':
					break;
				case 'denied':
					resumeCall();
					MediaPermission.markMicrophoneExplicitlyDenied();
					handleMediaPermissionBlocked('microphone');
					return;
				default: {
					const exhaustive: never = nativeResult;
					return exhaustive;
				}
			}
			const room = connectedRoom();
			if (pauseTokenRef.current === null) {
				pauseTokenRef.current = micTestCallPause.pause(micTestCaptureHold(room));
			} else if (pausedRoomRef.current !== room) {
				micTestCallPause.retarget(micTestCaptureHold(room));
			}
			pausedRoomRef.current = room;
			setCallPaused(micTestCallPause.paused);
			const context: MicTestSessionContext = {
				signal: controller.signal,
				inputDeviceId: settings.inputDeviceId,
				outputDeviceId: settings.outputDeviceId,
				inputVolume: settings.inputVolume,
				monitorGain: monitorGainRef.current,
				onLevel: (rms) => {
					if (isCurrent()) showLevel(rms);
				},
				onEnded: () => {
					if (attempt === attemptRef.current) stop();
				},
			};
			let session: MicTestSession;
			if (currentMicTestEngine() === 'fluxerVoice') {
				session = await startFluxerVoiceMicTest(context, resolveFluxerVoiceCaptureFromState(VoiceSettings));
			} else {
				if (!warmedLiveKit) beginMicrophoneSession(controller.signal);
				session = await startLiveKitMicTest(context, settings, readEffectiveNoiseSuppressionBackend);
			}
			if (!isCurrent()) {
				session.dispose();
				return;
			}
			sessionRef.current = session;
			session.setMonitorGain(monitorGainRef.current);
			setIsTesting(true);
			activeCaptureSignatureRef.current = captureSignature;
			pollLevel();
		} catch (error) {
			if (!isCurrent()) return;
			logger.error('Error starting mic test', error);
			if (error instanceof Error && (error.name === 'NotAllowedError' || error.name === 'PermissionDeniedError')) {
				MediaPermission.markMicrophoneExplicitlyDenied();
				handleMediaPermissionBlocked('microphone');
			}
			stop();
		} finally {
			if (isCurrent()) {
				isStartingRef.current = false;
				setIsStarting(false);
			}
		}
	}, [captureSignature, settings, showLevel, pollLevel, endTest, resumeCall, stop, micExplicitlyDenied]);
	useEffect(() => {
		sessionRef.current?.setMonitorGain(monitorGain);
	}, [monitorGain]);
	useEffect(() => {
		if (isTesting) sessionRef.current?.setInputVolume(settings.inputVolume);
	}, [isTesting, settings.inputVolume]);
	useEffect(() => {
		void runtimeVersion;
		if (pauseTokenRef.current === null) return;
		const room = connectedRoom();
		if (room === pausedRoomRef.current) return;
		pausedRoomRef.current = room;
		micTestCallPause.retarget(micTestCaptureHold(room));
		setCallPaused(micTestCallPause.paused);
	}, [runtimeVersion]);
	useEffect(() => {
		if (!isTesting) {
			activeCaptureSignatureRef.current = captureSignature;
			return;
		}
		if (activeCaptureSignatureRef.current === captureSignature) {
			return;
		}
		activeCaptureSignatureRef.current = captureSignature;
		void start();
	}, [captureSignature, isTesting, start]);
	useEffect(() => {
		return () => {
			stop();
		};
	}, [stop]);
	return {
		isTesting,
		isStarting,
		level,
		peakLevel,
		playback,
		setPlayback,
		callPaused,
		monitorDelayMs: MIC_TEST_MONITOR_DELAY_MS,
		start,
		stop,
	};
};

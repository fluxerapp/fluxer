// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {createMicTestAudioGraph} from '@app/features/user/components/modals/tabs/hooks/MicTestAudioGraph';
import {
	MIC_TEST_MONITOR_DELAY_MS,
	type MicTestAudioConstraints,
	type MicTestBrowserProcessing,
	micTestAudioConstraints,
} from '@app/features/user/components/modals/tabs/hooks/MicTestModel';
import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import {loadFluxerVoiceClient} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoom';
import {fluxerVoiceRoomFacade} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import VoiceDevicePermissionState from '@app/features/voice/engine/VoiceDevicePermissionState';
import {
	acquireIdleVoiceInputSource,
	acquireVoiceInputContext,
	type VoiceInputContextLease,
	voiceInputContexts,
} from '@app/features/voice/engine/VoiceInputAudioContext';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {microphoneChannelCountConstraint} from '@app/features/voice/utils/InputChannelChoices';
import type {VoiceNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionBackends';
import {
	applyContentHintToTrack,
	type ResolvedVoiceProcessing,
	resolveVoiceProcessing,
	type VoiceProcessingSettingsLike,
} from '@app/features/voice/utils/VoiceProcessingProfile';
import {inputVoiceVolumePercentToGain} from '@app/features/voice/utils/VoiceVolumeUtils';
import type {FluxerVoiceCapture} from '@fluxer/voice_client/policy';

const logger = new Logger('MicTest');

export interface MicTestSession {
	setMonitorGain(gain: number): void;
	setInputVolume(percent: number): void;
	readLevel(): number | null;
	dispose(): void;
}

export interface MicTestSessionContext {
	readonly signal: AbortSignal;
	readonly inputDeviceId: string;
	readonly outputDeviceId: string;
	readonly inputVolume: number;
	readonly monitorGain: number;
	readonly onLevel: (rms: number) => void;
	readonly onEnded: () => void;
}

class MicTestAbortedError extends Error {
	constructor() {
		super('The mic test stopped before it started');
		this.name = 'AbortError';
	}
}

function requireLive(signal: AbortSignal): void {
	if (signal.aborted) throw new MicTestAbortedError();
}

function stopStream(stream: MediaStream): void {
	for (const track of stream.getTracks()) track.stop();
}

async function openMicrophone(
	processing: MicTestBrowserProcessing,
	deviceId: string,
	channelCount: ConstrainULong | null,
	signal: AbortSignal,
): Promise<MediaStream> {
	const request = (exact: boolean): MicTestAudioConstraints =>
		micTestAudioConstraints(processing, deviceId, exact, channelCount);
	let stream: MediaStream;
	try {
		stream = await navigator.mediaDevices.getUserMedia({audio: request(true)});
	} catch (error) {
		requireLive(signal);
		if (deviceId === 'default' || !(error instanceof Error) || error.name !== 'OverconstrainedError') throw error;
		stream = await navigator.mediaDevices.getUserMedia({audio: request(false)});
	}
	if (signal.aborted) {
		stopStream(stream);
		throw new MicTestAbortedError();
	}
	return stream;
}

interface MonitorOutput {
	readonly destination: GainNode;
	dispose(): void;
}

async function openMonitorOutput(
	context: AudioContext,
	outputDeviceId: string,
	gain: number,
	signal: AbortSignal,
): Promise<MonitorOutput> {
	const destination = context.createGain();
	destination.gain.value = gain;
	const stream = context.createMediaStreamDestination();
	destination.connect(stream);
	const element = new Audio();
	element.autoplay = true;
	element.srcObject = stream.stream;
	let routedToContext = false;
	if (outputDeviceId !== 'default' && typeof element.setSinkId === 'function') {
		try {
			await element.setSinkId(outputDeviceId);
		} catch (error) {
			logger.warn('Failed to set mic test output device', error);
		}
	}
	try {
		requireLive(signal);
		await element.play();
	} catch (error) {
		requireLive(signal);
		logger.warn('Mic test media element playback failed, playing through the AudioContext', error);
		element.pause();
		element.srcObject = null;
		destination.disconnect();
		destination.connect(context.destination);
		routedToContext = true;
	}
	return {
		destination,
		dispose: () => {
			element.pause();
			element.srcObject = null;
			destination.disconnect();
			if (!routedToContext) stream.disconnect();
			for (const track of stream.stream.getTracks()) track.stop();
		},
	};
}

function inputDeviceOf(deviceId: string): MediaDeviceInfo | null {
	return VoiceDevicePermissionState.getState().inputDevices.find((device) => device.deviceId === deviceId) ?? null;
}

function deviceOf(deviceId: string, kind: 'input' | 'output'): {deviceId: string; label: string} | null {
	const state = VoiceDevicePermissionState.getState();
	const devices = kind === 'input' ? state.inputDevices : state.outputDevices;
	const device = devices.find((candidate) => candidate.deviceId === deviceId);
	return device === undefined ? null : {deviceId: device.deviceId, label: device.label};
}

export async function startFluxerVoiceMicTest(
	context: MicTestSessionContext,
	capture: FluxerVoiceCapture,
): Promise<MicTestSession> {
	const {signal} = context;
	const client = await loadFluxerVoiceClient();
	requireLive(signal);
	const lease = await client.openFluxerVoiceMicTestPump({
		electron: window.electron ?? null,
		room: VoiceRuntime.connected ? fluxerVoiceRoomFacade(VoiceRuntime.room) : null,
		callCaptureActive: isFluxerVoiceCaptureActive(),
		inputContexts: voiceInputContexts,
		logger,
		input: deviceOf(context.inputDeviceId, 'input'),
		inputChannels: capture.inputChannels,
		output: deviceOf(context.outputDeviceId, 'output'),
		inputGain: inputVoiceVolumePercentToGain(context.inputVolume),
	});
	const {pump} = lease;
	const web = lease.host === client.FluxerVoiceMicTestHost.WEB;
	let generation = 0;
	let stream: MediaStream | null = null;
	let outputLease: VoiceInputContextLease | null = null;
	let monitor: MonitorOutput | null = null;
	const onLevel = (level: number, rms: number): void => {
		if (level === generation) context.onLevel(rms);
	};
	const onEnded = (ended: number): void => {
		if (ended === generation) context.onEnded();
	};
	const dispose = (): void => {
		pump.off('micTestLevel', onLevel);
		pump.off('micTestEnded', onEnded);
		if (generation !== 0) pump.stopMicTest(generation);
		monitor?.dispose();
		outputLease?.release();
		if (stream !== null) stopStream(stream);
		lease.release();
	};
	pump.on('micTestLevel', onLevel);
	pump.on('micTestEnded', onEnded);
	try {
		requireLive(signal);
		const channels = capture.stereoCapture ? 2 : 1;
		const request = {
			track: null,
			playout: null,
			assets: lease.assets,
			channels,
			inputChannels: capture.inputChannels,
			apm: capture.apm,
			noiseMode: capture.noiseMode,
			vad: capture.vad,
			monitor: context.monitorGain > 0,
			monitorGain: context.monitorGain,
			monitorDelayMs: MIC_TEST_MONITOR_DELAY_MS,
		};
		if (web) {
			stream = await openMicrophone(
				capture.constraints,
				context.inputDeviceId,
				microphoneChannelCountConstraint(inputDeviceOf(context.inputDeviceId), capture.stereoCapture, true),
				signal,
			);
			const track = stream.getAudioTracks()[0];
			if (track === undefined) throw new Error('getUserMedia returned no audio tracks for the mic test');
			outputLease = acquireVoiceInputContext();
			if (outputLease === null) throw new Error('No AudioContext is available for the mic test');
			monitor = await openMonitorOutput(outputLease.context, context.outputDeviceId, context.monitorGain, signal);
			generation = await pump.startMicTest({
				...request,
				track,
				playout: {context: outputLease.context, destination: monitor.destination},
				monitorGain: 1,
			});
		} else {
			generation = await pump.startMicTest(request);
		}
		requireLive(signal);
	} catch (error) {
		dispose();
		throw error;
	}
	return {
		setMonitorGain: (gain) => {
			if (monitor !== null) {
				monitor.destination.gain.value = gain;
				pump.setMicTestMonitor(gain > 0, 1);
			} else {
				pump.setMicTestMonitor(gain > 0, gain);
			}
		},
		setInputVolume: (percent) => {
			if (lease.host !== client.FluxerVoiceMicTestHost.CALL) pump.setInputGain(inputVoiceVolumePercentToGain(percent));
		},
		readLevel: () => null,
		dispose,
	};
}

export interface LiveKitMicTestSettings extends VoiceProcessingSettingsLike {
	readonly stereoMicrophone: boolean;
}

export async function startLiveKitMicTest(
	context: MicTestSessionContext,
	settings: LiveKitMicTestSettings,
	readBackend: () => VoiceNoiseSuppressionBackend,
): Promise<MicTestSession> {
	const {signal} = context;
	const profile: ResolvedVoiceProcessing = resolveVoiceProcessing(settings, readBackend(), settings.stereoMicrophone);
	const stream = await openMicrophone(
		{
			echoCancellation: profile.echoCancellation,
			noiseSuppression: profile.browserNoiseSuppression,
			autoGainControl: profile.autoGainControl,
		},
		context.inputDeviceId,
		microphoneChannelCountConstraint(inputDeviceOf(context.inputDeviceId), profile.stereoCapture, false),
		signal,
	);
	let inputLease: VoiceInputContextLease | null = null;
	let monitor: MonitorOutput | null = null;
	let graph: ReturnType<typeof createMicTestAudioGraph> | null = null;
	let inputVolume = context.inputVolume;
	const dispose = (): void => {
		graph?.dispose();
		monitor?.dispose();
		inputLease?.release();
		stopStream(stream);
	};
	try {
		const sourceTrack = stream.getAudioTracks()[0];
		if (sourceTrack === undefined) throw new Error('getUserMedia returned no audio tracks for the mic test');
		applyContentHintToTrack(sourceTrack, profile.contentHint);
		const acquired = acquireIdleVoiceInputSource(sourceTrack);
		if (acquired === null) throw new Error('No AudioContext is available for the mic test');
		inputLease = acquired.lease;
		monitor = await openMonitorOutput(acquired.lease.context, context.outputDeviceId, context.monitorGain, signal);
		graph = createMicTestAudioGraph({
			signal,
			source: acquired.source,
			sourceTrack,
			channelCount: profile.stereoCapture ? 2 : 1,
			resolveConfig: () => ({
				backend: resolveVoiceProcessing(settings, readBackend(), false).noiseSuppressionBackend,
				inputVolumePercent: inputVolume,
				gateEnabled: false,
				gateAuto: true,
				gateThresholdRms: 0,
			}),
			outputGain: 1,
			playbackTarget: monitor.destination,
			playbackDelaySeconds: MIC_TEST_MONITOR_DELAY_MS / 1000,
		});
	} catch (error) {
		dispose();
		throw error;
	}
	const samples = new Float32Array(graph.analyser.fftSize);
	const analyser = graph.analyser;
	const active = graph;
	return {
		setMonitorGain: (gain) => {
			if (monitor !== null) monitor.destination.gain.value = gain;
		},
		setInputVolume: (percent) => {
			inputVolume = percent;
			void active.configure();
		},
		readLevel: () => {
			analyser.getFloatTimeDomainData(samples);
			let sumOfSquares = 0;
			for (const sample of samples) sumOfSquares += sample * sample;
			return Math.sqrt(sumOfSquares / samples.length);
		},
		dispose,
	};
}

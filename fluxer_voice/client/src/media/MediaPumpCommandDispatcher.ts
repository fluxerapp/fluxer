// SPDX-License-Identifier: AGPL-3.0-or-later

import {getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import {MediaPumpCommandKind, MediaPumpEventKind, type PumpCommand, type PumpEvent} from './MediaPumpProtocol';
import type {QUICMediaPump} from './MediaPumpWorker';

export interface MediaPumpEventSink {
	postMessage(event: PumpEvent, transfer: Array<Transferable>): void;
}

class UnhandledMediaPumpCommandError extends Error {
	constructor() {
		super('Media pump command dispatcher received an unhandled command');
		this.name = 'UnhandledMediaPumpCommandError';
	}
}

export class MediaPumpCommandDispatcher {
	constructor(
		private readonly pump: QUICMediaPump,
		private readonly eventSink: MediaPumpEventSink,
	) {}

	dispatch(command: PumpCommand): void {
		if (this.dispatchTransportCommand(command)) {
			return;
		}
		if (this.dispatchRemoteMediaCommand(command)) {
			return;
		}
		if (this.dispatchLocalAudioCommand(command)) {
			return;
		}
		if (this.dispatchLocalVideoCommand(command)) {
			return;
		}
		throw new UnhandledMediaPumpCommandError();
	}

	private dispatchTransportCommand(command: PumpCommand): boolean {
		switch (command.kind) {
			case MediaPumpCommandKind.PREWARM:
				void this.pump.prewarm(command.assets, command.deepFilter);
				return true;
			case MediaPumpCommandKind.CONNECT:
				void this.pump.connect(command.request);
				return true;
			case MediaPumpCommandKind.EARLY_CONNECT:
				void this.pump.earlyConnect(command.request);
				return true;
			case MediaPumpCommandKind.SET_SESSION_DESCRIPTION:
				this.pump.setSessionDescription(command.description);
				return true;
			case MediaPumpCommandKind.SET_VIDEO_CODECS:
				this.pump.setVideoCodecs(command.codecs);
				return true;
			case MediaPumpCommandKind.SET_SINK_WANTS:
				this.pump.setSinkWants(command.wants);
				return true;
			case MediaPumpCommandKind.REPLACE_MEDIA_LIMITS:
				this.pump.replaceMediaLimits(command.limits);
				return true;
			case MediaPumpCommandKind.SET_REMOTE_VIDEO_GRANT:
				this.pump.setRemoteVideoGrant(command.key, command.track, command.grant);
				return true;
			case MediaPumpCommandKind.SET_VIDEO_PAUSED:
				this.pump.setVideoPaused(command.ssrc, command.paused);
				return true;
			case MediaPumpCommandKind.REQUEST_RECEIVE_REPORTS:
				this.pump.requestReceiveReports(command.ssrcs, command.intervalMs);
				return true;
			case MediaPumpCommandKind.SET_QOS_VERSION:
				this.pump.setQosVersion(command.version);
				return true;
			case MediaPumpCommandKind.SET_CPU_PRESSURE:
				this.pump.setCpuPressure(command.pressure);
				return true;
			case MediaPumpCommandKind.SET_DOWNLINK_ESTIMATE:
				this.pump.setDownlinkEstimate(command.bps);
				return true;
			case MediaPumpCommandKind.APPLY_MEDIA_SINK_STATE:
				this.pump.applyMediaSinkState(command.payload);
				return true;
			case MediaPumpCommandKind.DAVE_CONTROL:
				this.postDAVEControlResult(command.requestId, () => this.pump.handleDAVEControl(command.message));
				return true;
			case MediaPumpCommandKind.DESTROY:
				this.pump.destroy();
				return true;
			case MediaPumpCommandKind.BEGIN_MOVE:
				this.pump.beginMove(command.request);
				return true;
			case MediaPumpCommandKind.BIND_MOVE:
				this.pump.bindMove(command.moveId, command);
				return true;
			case MediaPumpCommandKind.SWITCH_MOVE_SIGNALLING:
				this.pump.switchMoveSignalling(command.moveId, command.lastSeq);
				return true;
			case MediaPumpCommandKind.SWITCH_MOVE_TRACKS:
				this.pump.switchMoveTracks(command.moveId, command.tracks);
				return true;
			case MediaPumpCommandKind.CANCEL_MOVE:
				this.pump.cancelMove(command.moveId);
				return true;
			case MediaPumpCommandKind.SET_STANDBY:
				this.pump.setStandby(command.standby);
				return true;
			case MediaPumpCommandKind.SET_RECEIVE_ONLY:
				this.pump.setReceiveOnly(command.receiveOnly, command.generation);
				return true;
			default:
				return false;
		}
	}

	private dispatchRemoteMediaCommand(command: PumpCommand): boolean {
		switch (command.kind) {
			case MediaPumpCommandKind.RECOGNIZE_PARTICIPANTS:
				this.postParticipantStateResult(command.requestId, this.pump.recognizeParticipants(command.keys));
				return true;
			case MediaPumpCommandKind.FORGET_PARTICIPANT:
				this.postParticipantStateResult(command.requestId, this.pump.forgetParticipant(command.key));
				return true;
			case MediaPumpCommandKind.SET_PARTICIPANT_SSRCS:
				this.postParticipantStateResult(command.requestId, this.pump.setParticipantSsrcs(command.key, command.ssrcs));
				return true;
			case MediaPumpCommandKind.ATTACH_PLAYOUT_PORT:
				this.pump.attachPlayoutPort(command.port);
				return true;
			case MediaPumpCommandKind.DETACH_PLAYOUT_PORT:
				this.pump.detachPlayoutPort();
				return true;
			case MediaPumpCommandKind.ATTACH_REMOTE_AUDIO_PLAYOUT:
				this.pump.attachRemoteAudioPlayout(command);
				return true;
			case MediaPumpCommandKind.DETACH_REMOTE_AUDIO_PLAYOUT:
				this.pump.detachRemoteAudioPlayout(command.key, command.source);
				return true;
			case MediaPumpCommandKind.SET_REMOTE_AUDIO_MIX:
				this.pump.setRemoteAudioMix(command.key, command.source, {
					volume: command.volume,
					muted: command.muted,
					pan: command.pan,
				});
				return true;
			case MediaPumpCommandKind.ATTACH_REMOTE_VIDEO_SURFACE:
				this.pump.attachRemoteVideoSurface(command.surfaceId, command.key, command.source, command.surface);
				return true;
			case MediaPumpCommandKind.DETACH_REMOTE_VIDEO_SURFACE:
				this.pump.detachRemoteVideoSurface(command.surfaceId);
				return true;
			case MediaPumpCommandKind.DISPLAY_FRAME:
				this.pump.displayFrame(command.atEpochUs);
				return true;
			case MediaPumpCommandKind.DISPLAY_HIDDEN:
				this.pump.setDisplayHidden(command.hidden);
				return true;
			case MediaPumpCommandKind.SET_SELF_DEAF:
				this.pump.setSelfDeaf(command.deaf);
				return true;
			case MediaPumpCommandKind.SET_MEMBERS_EXPECTED:
				this.pump.setMembersExpected(command.expected);
				return true;
			default:
				return false;
		}
	}

	private dispatchLocalAudioCommand(command: PumpCommand): boolean {
		switch (command.kind) {
			case MediaPumpCommandKind.PUBLISH_MICROPHONE:
				this.pump.publishMicrophone(command);
				return true;
			case MediaPumpCommandKind.UNPUBLISH_MICROPHONE:
				this.pump.unpublishMicrophone();
				return true;
			case MediaPumpCommandKind.START_MIC_TEST:
				void this.pump.startMicTest(command);
				return true;
			case MediaPumpCommandKind.SET_MIC_TEST_MONITOR:
				this.pump.setMicTestMonitor(command.monitor, command.monitorGain);
				return true;
			case MediaPumpCommandKind.STOP_MIC_TEST:
				this.pump.stopMicTest(command.generation);
				return true;
			case MediaPumpCommandKind.SET_MIC_GATE:
				this.pump.setMicGate(command.gate);
				return true;
			case MediaPumpCommandKind.SET_AUDIO_DTX:
				this.pump.setAudioDtx(command.enabled);
				return true;
			case MediaPumpCommandKind.SET_NOISE_SUPPRESSION:
				this.pump.setNoiseSuppression(command.mode, command.generation);
				return true;
			case MediaPumpCommandKind.SET_APM_CONFIG:
				this.pump.setApmConfig(command.apm);
				return true;
			case MediaPumpCommandKind.SET_VAD_THRESHOLDS:
				this.pump.setVadThresholds(command.vad);
				return true;
			case MediaPumpCommandKind.SET_INPUT_GAIN:
				this.pump.setInputGain(command.gain);
				return true;
			case MediaPumpCommandKind.SET_MICROPHONE_PROCESSING_MODE:
				this.pump.setMicrophoneProcessingMode(command.mode);
				return true;
			case MediaPumpCommandKind.ATTACH_REFERENCE_PORT:
				this.pump.attachReferencePort(command.port, command.clock);
				return true;
			case MediaPumpCommandKind.SET_REFERENCE_CLOCK:
				this.pump.setReferenceClock(command.clock);
				return true;
			case MediaPumpCommandKind.SET_MICROPHONE_CLOCK:
				this.pump.setMicrophoneClock(command.generation, command.clockOffsetSeconds);
				return true;
			case MediaPumpCommandKind.DETACH_REFERENCE_PORT:
				this.pump.detachReferencePort();
				return true;
			case MediaPumpCommandKind.PUBLISH_SCREEN_AUDIO:
				this.pump.publishScreenAudio(command.generation, command.frames);
				return true;
			case MediaPumpCommandKind.UNPUBLISH_SCREEN_AUDIO:
				this.pump.unpublishScreenAudio();
				return true;
			case MediaPumpCommandKind.SET_SCREEN_AUDIO_MUTED:
				this.pump.setScreenAudioMuted(command.muted);
				return true;
			default:
				return false;
		}
	}

	private dispatchLocalVideoCommand(command: PumpCommand): boolean {
		switch (command.kind) {
			case MediaPumpCommandKind.PUBLISH_VIDEO:
				this.pump.publishVideo(command);
				return true;
			case MediaPumpCommandKind.UNPUBLISH_VIDEO:
				this.pump.unpublishVideo(command.source);
				return true;
			case MediaPumpCommandKind.RECONFIGURE_VIDEO:
				this.pump.reconfigureVideo(command);
				return true;
			default:
				return false;
		}
	}

	private postParticipantStateResult(requestId: number, error: string | null): void {
		this.eventSink.postMessage({kind: MediaPumpEventKind.PARTICIPANT_STATE_RESULT, requestId, error}, []);
	}

	private postDAVEControlResult(requestId: number, apply: () => void): void {
		try {
			apply();
			this.eventSink.postMessage({kind: MediaPumpEventKind.DAVE_CONTROL_RESULT, requestId, errorType: null}, []);
		} catch (error) {
			this.eventSink.postMessage(
				{kind: MediaPumpEventKind.DAVE_CONTROL_RESULT, requestId, errorType: getErrorDiagnosticType(error)},
				[],
			);
		}
	}
}

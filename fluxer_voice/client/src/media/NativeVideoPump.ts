// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND,
	type FluxerVoicePushEncodedVideo,
} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';
import {getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import type {LayerGrant, Micros, VideoTrack} from './core/ClientCoreBinding';
import type {AnimationFrameScheduler} from './DisplayFrameClock';
import {
	grantsWithLayerLimits,
	type LocalVideoEncoderFactory,
	type LocalVideoFrame,
	LocalVideoPublishing,
} from './LocalVideoPublishing';
import {
	MediaPumpCommandKind,
	MediaPumpEventKind,
	type MediaPumpWarningOperation,
	type PumpCommand,
	type PumpEncodeLimits,
	type PumpEncoderSettings,
	type PumpEvent,
	type PumpLocalLayerGrant,
	type PumpStreamDecodeDrops,
	type PumpStreamStats,
	type PumpVideoRenderStats,
	type PumpVideoSendStats,
	pumpEventTransfer,
} from './MediaPumpProtocol';
import type {TimeoutScheduler} from './PromiseTimeout';
import {type PressureObserverFactory, ReceiveBudgetPressure} from './ReceiveBudget';
import {closeRemoteVideoSurface, type RemoteVideoDecoderFactory, RemoteVideoDecoding} from './RemoteVideoDecoding';

export const NativeHostVideoEventKind = Object.freeze({
	REMOTE_VIDEO_ACCESS_UNIT: 'remoteVideoAccessUnit',
	REMOTE_VIDEO_PLAYOUT_DELAY: 'remoteVideoPlayoutDelay',
	LOCAL_VIDEO_TARGET_BITRATE: 'localVideoTargetBitrate',
	LOCAL_VIDEO_KEYFRAME_REQUEST: 'localVideoKeyframeRequest',
	LOCAL_VIDEO_GRANTS: 'localVideoGrants',
	LOCAL_VIDEO_ENCODE_LIMITS: 'localVideoEncodeLimits',
} as const);

export const NativeVideoGateKind = Object.freeze({
	REMOTE_VIDEO_REFUSED: 'remoteVideoRefused',
	REMOTE_VIDEO_RESTORED: 'remoteVideoRestored',
} as const);

export const NATIVE_SET_CAMERA_BACKUP_KIND = 'setCameraBackup';
export const NATIVE_DECODER_NEEDS_KEYFRAME_KIND = 'decoderNeedsKeyframe';
export const NATIVE_REPORT_REMOTE_VIDEO_DELAY_KIND = 'reportRemoteVideoDelay';
export const NATIVE_LOCAL_VIDEO_ENCODER_KIND = 'localVideoEncoder';
export const NATIVE_REMOTE_VIDEO_DECODED_KIND = 'remoteVideoDecoded';
export const NATIVE_REMOTE_VIDEO_DROPPED_KIND = 'remoteVideoDropped';

export const NativeVideoControlKind = Object.freeze({
	SET_LOCAL_GRANTS: 'setLocalGrants',
	COLLECT_STATS: 'collectStats',
} as const);

export const NativeVideoEventKind = Object.freeze({
	HOST: 'host',
	PUMP: 'pump',
	STATS: 'stats',
} as const);

export interface NativeRemoteVideoAccessUnit {
	readonly kind: typeof NativeHostVideoEventKind.REMOTE_VIDEO_ACCESS_UNIT;
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly codec: number;
	readonly data: Uint8Array;
	readonly keyframe: boolean;
	readonly rtpTimestamp: number;
}

export interface NativeRemoteVideoPlayoutDelay {
	readonly kind: typeof NativeHostVideoEventKind.REMOTE_VIDEO_PLAYOUT_DELAY;
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly minimumUs: number;
}

export interface NativeLocalVideoTargetBitrate {
	readonly kind: typeof NativeHostVideoEventKind.LOCAL_VIDEO_TARGET_BITRATE;
	readonly track: VideoTrack;
	readonly layer: number;
	readonly bps: number;
}

export interface NativeLocalVideoKeyframeRequest {
	readonly kind: typeof NativeHostVideoEventKind.LOCAL_VIDEO_KEYFRAME_REQUEST;
	readonly track: VideoTrack;
	readonly layer: number;
}

export interface NativeLocalVideoGrants {
	readonly kind: typeof NativeHostVideoEventKind.LOCAL_VIDEO_GRANTS;
	readonly track: VideoTrack;
	readonly grants: ReadonlyArray<PumpLocalLayerGrant>;
}

export interface NativeLocalVideoEncodeLimits {
	readonly kind: typeof NativeHostVideoEventKind.LOCAL_VIDEO_ENCODE_LIMITS;
	readonly track: VideoTrack;
	readonly limits: PumpEncodeLimits;
}

export type NativeHostVideoEvent =
	| NativeRemoteVideoAccessUnit
	| NativeRemoteVideoPlayoutDelay
	| NativeLocalVideoTargetBitrate
	| NativeLocalVideoKeyframeRequest
	| NativeLocalVideoGrants
	| NativeLocalVideoEncodeLimits;

export interface NativeRemoteVideoGate {
	readonly kind: (typeof NativeVideoGateKind)[keyof typeof NativeVideoGateKind];
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
}

export const NATIVE_VIDEO_PUMP_COMMAND_KINDS: ReadonlySet<PumpCommand['kind']> = new Set([
	MediaPumpCommandKind.SET_VIDEO_CODECS,
	MediaPumpCommandKind.PUBLISH_VIDEO,
	MediaPumpCommandKind.UNPUBLISH_VIDEO,
	MediaPumpCommandKind.RECONFIGURE_VIDEO,
	MediaPumpCommandKind.ATTACH_REMOTE_VIDEO_SURFACE,
	MediaPumpCommandKind.DETACH_REMOTE_VIDEO_SURFACE,
	MediaPumpCommandKind.DISPLAY_FRAME,
	MediaPumpCommandKind.DISPLAY_HIDDEN,
	MediaPumpCommandKind.SET_PARTICIPANT_SSRCS,
	MediaPumpCommandKind.FORGET_PARTICIPANT,
	MediaPumpCommandKind.SET_REMOTE_VIDEO_GRANT,
	MediaPumpCommandKind.DESTROY,
]);

export type NativeVideoPumpCommand = Extract<
	PumpCommand,
	{
		readonly kind:
			| typeof MediaPumpCommandKind.SET_VIDEO_CODECS
			| typeof MediaPumpCommandKind.PUBLISH_VIDEO
			| typeof MediaPumpCommandKind.UNPUBLISH_VIDEO
			| typeof MediaPumpCommandKind.RECONFIGURE_VIDEO
			| typeof MediaPumpCommandKind.ATTACH_REMOTE_VIDEO_SURFACE
			| typeof MediaPumpCommandKind.DETACH_REMOTE_VIDEO_SURFACE
			| typeof MediaPumpCommandKind.DISPLAY_FRAME
			| typeof MediaPumpCommandKind.DISPLAY_HIDDEN
			| typeof MediaPumpCommandKind.SET_PARTICIPANT_SSRCS
			| typeof MediaPumpCommandKind.FORGET_PARTICIPANT
			| typeof MediaPumpCommandKind.SET_REMOTE_VIDEO_GRANT
			| typeof MediaPumpCommandKind.DESTROY;
	}
>;

export type NativeVideoCommand =
	| NativeVideoPumpCommand
	| Extract<PumpEvent, {readonly kind: typeof MediaPumpEventKind.REMOTE_VIDEO_SINKS}>
	| NativeHostVideoEvent
	| NativeRemoteVideoGate
	| {readonly kind: typeof NativeVideoControlKind.SET_LOCAL_GRANTS; readonly grants: ReadonlyArray<LayerGrant>}
	| {
			readonly kind: typeof NativeVideoControlKind.COLLECT_STATS;
			readonly inbound: ReadonlyArray<PumpStreamStats>;
	  };

export interface NativeSetCameraBackup {
	readonly kind: typeof NATIVE_SET_CAMERA_BACKUP_KIND;
	readonly rung?: number;
}

export interface NativeDecoderNeedsKeyframe {
	readonly kind: typeof NATIVE_DECODER_NEEDS_KEYFRAME_KIND;
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
}

export interface NativeReportRemoteVideoDelay {
	readonly kind: typeof NATIVE_REPORT_REMOTE_VIDEO_DELAY_KIND;
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly delayUs: number;
}

export interface NativeLocalVideoEncoder {
	readonly kind: typeof NATIVE_LOCAL_VIDEO_ENCODER_KIND;
	readonly track: VideoTrack;
	readonly layer: number;
	readonly settings?: PumpEncoderSettings;
}

export interface NativeRemoteVideoDecoded {
	readonly kind: typeof NATIVE_REMOTE_VIDEO_DECODED_KIND;
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly width: number;
	readonly height: number;
	readonly decodeUs: number;
	readonly hardware: boolean;
}

export interface NativeRemoteVideoDropped {
	readonly kind: typeof NATIVE_REMOTE_VIDEO_DROPPED_KIND;
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly frames: number;
}

export type NativeHostVideoCommand =
	| FluxerVoicePushEncodedVideo
	| NativeSetCameraBackup
	| NativeDecoderNeedsKeyframe
	| NativeLocalVideoEncoder
	| NativeRemoteVideoDecoded
	| NativeRemoteVideoDropped
	| NativeReportRemoteVideoDelay;

export interface NativeVideoStats {
	videoEncodeDrops: number;
	videoRateDrops: number;
	remoteVideoDecodeDrops: number;
	remoteVideoPaintFailures: number;
	remoteVideoFramePortDrops: number;
	remoteVideoRenderDrops: number;
	remoteVideoKeyframeRequests: number;
}

export type NativeVideoEvent =
	| {readonly kind: typeof NativeVideoEventKind.HOST; readonly message: NativeHostVideoCommand}
	| {readonly kind: typeof NativeVideoEventKind.PUMP; readonly event: PumpEvent}
	| {
			readonly kind: typeof NativeVideoEventKind.STATS;
			readonly stats: NativeVideoStats;
			readonly decodeDrops: ReadonlyArray<PumpStreamDecodeDrops>;
			readonly videoRender: ReadonlyArray<PumpVideoRenderStats>;
			readonly videoSend: ReadonlyArray<PumpVideoSendStats>;
	  };

export interface NativeVideoEnvironment {
	readonly post: (event: NativeVideoEvent, transfer: Array<Transferable>) => void;
	readonly scheduler: TimeoutScheduler;
	readonly animationFrames?: AnimationFrameScheduler | null;
	readonly now: () => Micros;
	readonly epochOffsetMicros: Micros;
	readonly media: RemoteVideoDecoderFactory & LocalVideoEncoderFactory;
	readonly pressureObserverFactory?: PressureObserverFactory | null;
}

function remoteGateKey(key: ParticipantKey, track: VideoTrack): string {
	return `${key.userId}:${key.sessionId}:${track}`;
}

export function emptyNativeVideoStats(): NativeVideoStats {
	return {
		videoEncodeDrops: 0,
		videoRateDrops: 0,
		remoteVideoDecodeDrops: 0,
		remoteVideoPaintFailures: 0,
		remoteVideoFramePortDrops: 0,
		remoteVideoRenderDrops: 0,
		remoteVideoKeyframeRequests: 0,
	};
}

export class NativeVideoPump {
	private grants: ReadonlyArray<LayerGrant> | null = null;
	private destroyed = false;
	private readonly refused = new Set<string>();
	private readonly stats = emptyNativeVideoStats();
	private readonly remoteVideo: RemoteVideoDecoding;
	private readonly localVideo: LocalVideoPublishing;
	private readonly pressure: ReceiveBudgetPressure;

	constructor(private readonly env: NativeVideoEnvironment) {
		this.remoteVideo = new RemoteVideoDecoding({
			media: env.media,
			scheduler: env.scheduler,
			animationFrames: env.animationFrames ?? null,
			now: () => env.now(),
			epochOffsetMicros: env.epochOffsetMicros,
			stats: this.stats,
			post: (event) => this.postPump(event),
			warn: (operation, error) => this.warn(operation, error),
			requestKeyframe: (key, track) =>
				this.postHost(
					{
						kind: NATIVE_DECODER_NEEDS_KEYFRAME_KIND,
						key: {userId: key.userId, sessionId: key.sessionId},
						track,
					} satisfies NativeDecoderNeedsKeyframe,
					[],
				),
			decoded: (key, track, width, height, timing) => {
				this.postHost(
					{
						kind: NATIVE_REMOTE_VIDEO_DECODED_KIND,
						key: {userId: key.userId, sessionId: key.sessionId},
						track,
						width,
						height,
						decodeUs: Math.round(timing.decodeUs),
						hardware: timing.hardware,
					} satisfies NativeRemoteVideoDecoded,
					[],
				);
				return !this.refused.has(remoteGateKey(key, track));
			},
			dropped: (key, track, frames) =>
				this.postHost(
					{
						kind: NATIVE_REMOTE_VIDEO_DROPPED_KIND,
						key: {userId: key.userId, sessionId: key.sessionId},
						track,
						frames,
					} satisfies NativeRemoteVideoDropped,
					[],
				),
		});
		this.localVideo = new LocalVideoPublishing({
			media: env.media,
			now: () => env.now(),
			scheduler: env.scheduler,
			stats: this.stats,
			output: {
				grants: () => this.grants,
				pushVideoFrame: (frame) => this.pushVideoFrame(frame),
				setCameraBackup: (rung) =>
					this.postHost(
						(rung == null
							? {kind: NATIVE_SET_CAMERA_BACKUP_KIND}
							: {kind: NATIVE_SET_CAMERA_BACKUP_KIND, rung}) satisfies NativeSetCameraBackup,
						[],
					),
				videoPublished: () => {},
				encoderConfigured: (track, layer, settings) =>
					this.postHost(
						(settings == null
							? {kind: NATIVE_LOCAL_VIDEO_ENCODER_KIND, track, layer}
							: {kind: NATIVE_LOCAL_VIDEO_ENCODER_KIND, track, layer, settings}) satisfies NativeLocalVideoEncoder,
						[],
					),
			},
			post: (event) => this.postPump(event),
			warn: (operation, error) => this.warn(operation, error),
		});
		this.pressure = new ReceiveBudgetPressure(env.pressureObserverFactory ?? null, (pressure) =>
			this.localVideo.setCpuPressure(pressure),
		);
		this.pressure.start();
	}

	dispatch(command: NativeVideoCommand): void {
		switch (command.kind) {
			case NativeVideoControlKind.SET_LOCAL_GRANTS:
				if (!this.destroyed) {
					this.grants = command.grants;
				}
				return;
			case NativeVideoControlKind.COLLECT_STATS:
				this.reportPlayoutDelays();
				this.env.post(
					{
						kind: NativeVideoEventKind.STATS,
						stats: {...this.stats},
						decodeDrops: this.remoteVideo.streamDecodeDrops(),
						videoRender: this.remoteVideo.renderStats(command.inbound),
						videoSend: this.localVideo.sendStats(),
					},
					[],
				);
				return;
			case NativeHostVideoEventKind.REMOTE_VIDEO_ACCESS_UNIT:
				if (!this.destroyed) {
					this.remoteVideo.decode(command);
				}
				return;
			case NativeHostVideoEventKind.REMOTE_VIDEO_PLAYOUT_DELAY:
				if (!this.destroyed) {
					this.remoteVideo.setMinimumDelay(command.key, command.track, command.minimumUs);
				}
				return;
			case NativeHostVideoEventKind.LOCAL_VIDEO_TARGET_BITRATE:
				this.localVideo.applyTargetBitrate(command.track, command.layer, command.bps);
				return;
			case NativeHostVideoEventKind.LOCAL_VIDEO_KEYFRAME_REQUEST:
				this.localVideo.requestKeyframe(command.track, command.layer);
				return;
			case MediaPumpCommandKind.SET_VIDEO_CODECS:
				this.localVideo.setVideoCodecs(command.codecs);
				return;
			case MediaPumpCommandKind.PUBLISH_VIDEO:
				this.localVideo.publishVideo(command);
				return;
			case MediaPumpCommandKind.UNPUBLISH_VIDEO:
				this.localVideo.unpublishVideo(command.source);
				return;
			case MediaPumpCommandKind.RECONFIGURE_VIDEO:
				this.localVideo.reconfigureVideo(command);
				return;
			case MediaPumpCommandKind.ATTACH_REMOTE_VIDEO_SURFACE:
				if (this.destroyed) {
					closeRemoteVideoSurface(command.surface);
					throw new Error('Native video pump refuses surfaces after it is destroyed');
				}
				this.remoteVideo.attachSurface(command.surfaceId, command.key, command.source, command.surface);
				return;
			case MediaPumpCommandKind.DETACH_REMOTE_VIDEO_SURFACE:
				this.remoteVideo.detachSurface(command.surfaceId);
				return;
			case MediaPumpCommandKind.DISPLAY_FRAME:
				this.remoteVideo.mainThreadDisplayFrame(command.atEpochUs);
				return;
			case MediaPumpCommandKind.DISPLAY_HIDDEN:
				this.remoteVideo.setDisplayHidden(command.hidden);
				return;
			case MediaPumpCommandKind.SET_PARTICIPANT_SSRCS:
				this.remoteVideo.setParticipantSsrcs(command.key, command.ssrcs);
				return;
			case MediaPumpCommandKind.FORGET_PARTICIPANT:
				this.remoteVideo.releaseParticipant(command.key);
				return;
			case MediaPumpCommandKind.SET_REMOTE_VIDEO_GRANT:
				this.remoteVideo.setGranted(command.key, command.track, command.grant != null);
				return;
			case MediaPumpEventKind.REMOTE_VIDEO_SINKS:
				this.remoteVideo.setSinks(command.sinks);
				return;
			case NativeHostVideoEventKind.LOCAL_VIDEO_GRANTS:
				if (!this.destroyed) {
					this.grants = grantsWithLayerLimits(this.grants, command.track, command.grants);
					this.localVideo.setLayerLimits(command.track, command.grants);
				}
				return;
			case NativeHostVideoEventKind.LOCAL_VIDEO_ENCODE_LIMITS:
				this.localVideo.setEncodeLimits(command.track, command.limits);
				return;
			case NativeVideoGateKind.REMOTE_VIDEO_REFUSED:
				this.refused.add(remoteGateKey(command.key, command.track));
				return;
			case NativeVideoGateKind.REMOTE_VIDEO_RESTORED:
				this.refused.delete(remoteGateKey(command.key, command.track));
				return;
			case MediaPumpCommandKind.DESTROY:
				this.destroy();
				return;
		}
	}

	private destroy(): void {
		if (this.destroyed) {
			return;
		}
		this.destroyed = true;
		this.refused.clear();
		this.grants = null;
		this.pressure.stop();
		this.localVideo.destroy();
		this.remoteVideo.clear();
		void this.localVideo.readersRetired().then(() => this.postPump({kind: MediaPumpEventKind.DESTROYED}));
	}

	private reportPlayoutDelays(): void {
		if (this.destroyed) {
			return;
		}
		for (const video of this.remoteVideo.playoutDelays()) {
			this.postHost(
				{
					kind: NATIVE_REPORT_REMOTE_VIDEO_DELAY_KIND,
					key: {userId: video.key.userId, sessionId: video.key.sessionId},
					track: video.track,
					delayUs: video.delay,
				} satisfies NativeReportRemoteVideoDelay,
				[],
			);
		}
	}

	private pushVideoFrame(frame: LocalVideoFrame): void {
		const message: FluxerVoicePushEncodedVideo = {
			kind: FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND,
			data: frame.accessUnit,
			meta: {
				track: frame.track,
				layer: frame.layer,
				codec: frame.codec,
				keyframe: frame.keyframe,
				rtpTimestamp: frame.rtpTimestamp,
				generation: frame.generation,
				temporalId: frame.temporalId,
				temporalLayers: frame.temporalLayers,
			},
		};
		this.postHost(message, [frame.accessUnit.buffer]);
	}

	private postHost(message: NativeHostVideoCommand, transfer: Array<Transferable>): void {
		this.env.post({kind: NativeVideoEventKind.HOST, message}, transfer);
	}

	private postPump(event: PumpEvent): void {
		this.env.post({kind: NativeVideoEventKind.PUMP, event}, pumpEventTransfer(event));
	}

	private warn(operation: MediaPumpWarningOperation, error: unknown): void {
		this.postPump({
			kind: MediaPumpEventKind.MEDIA_WARNING,
			operation,
			errorType: getErrorDiagnosticType(error),
		});
	}
}

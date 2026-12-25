// SPDX-License-Identifier: AGPL-3.0-or-later

export type * from './core/ClientCoreBinding';
export {
	AudioSource,
	GroupFailure,
	MediaError,
	NsMode,
	ReferenceSource,
	SendError,
	TransmitBatch,
	TransmitKind,
	TransportEnd,
	TransportKind,
	VideoRtpCodec,
	VideoTrack,
} from './core/ClientCoreBinding';
export {
	DEFAULT_MICROPHONE_PUBLISH_OPTIONS,
	type FluxerVoiceDaveEvent,
	FluxerVoiceMediaConnectError,
	FluxerVoiceMediaPump,
	type FluxerVoiceMediaPumpEvents,
	type FluxerVoiceMediaPumpOptions,
	FluxerVoiceMediaPumpState,
	FluxerVoiceMediaPumpUnavailableError,
	FluxerVoiceMediaRequestError,
	type FluxerVoiceMicTestPlayout,
	type FluxerVoiceMicTestRequest,
	FluxerVoiceMicTestSupersededError,
	FluxerVoicePublicationSupersededError,
	FluxerVoicePublishSource,
	type FluxerVoiceVideoDecodeFailure,
	type MicrophonePublishOptions,
	type RemoteAudioPlayoutAttachment,
} from './FluxerVoiceMediaPump';
export type * from './MediaPumpProtocol';
export {
	MEDIA_PUMP_LOCAL_VIDEO_SPATIAL_LAYERS_MAX,
	MEDIA_PUMP_REMOTE_VIDEO_FRAMES_IN_FLIGHT_MAX,
	MediaPumpCommandKind,
	MediaPumpEventKind,
	MediaPumpWarningOperation,
	NATIVE_MEDIA_PUMP_CAPABILITIES,
	NoiseStageFailure,
	postPumpCommand,
	RemoteVideoFrameMessageKind,
	RemoteVideoSurfaceKind,
	WEB_MEDIA_PUMP_CAPABILITIES,
} from './MediaPumpProtocol';
export {
	createTrackProcessor,
	mediaStreamTrackProcessorSupported,
	type TrackProcessorReadable,
	type TrackProcessorSource,
	trackCaptureSupported,
	videoFrameCaptureSupported,
} from './MediaStreamTrackProcessorPolyfill';
export {
	createMediaWorker,
	MediaWorkerPrewarm,
	MediaWorkerPrewarmState,
	mediaWorkerPrewarm,
} from './MediaWorkerPrewarm';
export {
	buildVideoCodecAdvertisement,
	canonicalVideoCodec,
	type FluxerCodecAdvertisement,
	getEncodeSet,
	planVideoPublish,
	ScreenShareEncoderMode,
	type VideoPublishPlan,
	type VideoPublishPlanInput,
} from './ScreenShareCodecNegotiationCore';
export {attachTrackCaptureDelivery, createTrackCaptureNode, type TrackCaptureNodeOptions} from './TrackCaptureWorklet';
export {
	createBrowserAudioContext,
	VOICE_AUDIO_CONTEXT_IDLE_CLOSE_MS,
	VOICE_AUDIO_CONTEXT_IDLE_SUSPEND_MS,
	VOICE_AUDIO_CONTEXT_START_WAIT_MS,
	VOICE_INPUT_SAMPLE_RATE_HZ,
	type VoiceAudioContextFactory,
	type VoiceAudioContextLease,
	VoiceAudioDeviceWarmState,
	VoiceAudioDeviceWarmup,
	type VoiceAudioDeviceWarmupOptions,
	VoiceInputAudioContextPool,
	type VoiceInputAudioContextPoolOptions,
	type VoiceInputContexts,
	type VoiceInputSourceLease,
	VoiceOutputAudioContext,
	type VoiceOutputAudioContextOptions,
	whenAudioContextStarted,
} from './VoiceAudioContexts';
export {createVoicePlayoutNode, type VoicePlayoutHandle, type VoicePlayoutOptions} from './VoicePlayoutWorklet';
export {WEB_WORKER_CONNECT_TIMEOUT_MS, WebWorkerRequestSettlers} from './WebWorkerRequestSettlers';

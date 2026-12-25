// SPDX-License-Identifier: AGPL-3.0-or-later

export {
	EarlyMicrophone,
	type EarlyMicrophoneConnection,
	type EarlyMicrophoneContextHold,
	EarlyMicrophoneEnd,
	type EarlyMicrophoneSource,
} from './EarlyMicrophone';
export {type FluxerVoiceActiveRoomSource, whenRoomActive} from './FluxerVoiceActiveRoom';
export {
	FLUXER_VOICE_GATEWAY_ACK_FALLBACK_MS,
	FLUXER_VOICE_GATEWAY_VOICE_OPS_DRAIN_MS,
	FLUXER_VOICE_GATEWAY_VOICE_OPS_WINDOW_MS,
	type FluxerVoiceGatewayReach,
	FluxerVoiceGatewayWrites,
} from './FluxerVoiceGatewayWrites';
export {
	type FluxerVoiceEarlyOpenTarget,
	FluxerVoicePrewarmPolicy,
	type FluxerVoicePrewarmTarget,
	fluxerVoiceNativeDesktopAvailable,
	fluxerVoicePrewarmPolicy,
	type VoiceAudioDeviceWarmGate,
} from './FluxerVoicePrewarmPolicy';
export {
	continueFluxerVoiceRejoin,
	FLUXER_VOICE_REJOIN_API_ANSWERING_SPREAD_MS,
	FLUXER_VOICE_REJOIN_FIRST_DELAY_MS,
	FLUXER_VOICE_REJOIN_GATEWAY_PROBE_MS,
	FLUXER_VOICE_REJOIN_KEEP_WAIT_MS,
	FLUXER_VOICE_REJOIN_LATE_GRANT_MS,
	FLUXER_VOICE_REJOIN_MAX_DELAY_MS,
	FLUXER_VOICE_REJOIN_WINDOW_MS,
	type FluxerVoiceHeldScreen,
	type FluxerVoiceLostSession,
	FluxerVoiceRejoin,
	type FluxerVoiceRejoinAskOutcome,
	type FluxerVoiceRejoinAskSettled,
	type FluxerVoiceRejoinConnection,
	FluxerVoiceRejoinDriver,
	type FluxerVoiceRejoinPorts,
	type FluxerVoiceRejoinStep,
	type FluxerVoiceServerUpdateTarget,
	holdFluxerVoiceRejoinScreen,
} from './FluxerVoiceRejoin';
export {
	FLUXER_VOICE_STAGE_SWITCH_AUDIO_WAIT_MS,
	FLUXER_VOICE_STAGE_SWITCH_CONNECT_WAIT_MS,
	type FluxerVoiceStageJoin,
	FluxerVoiceStageListenerSwitch,
	type FluxerVoiceStagePorts,
	type FluxerVoiceStagePromotion,
	FluxerVoiceStagePublishGate,
	FluxerVoiceStageRole,
	FluxerVoiceStageSwitchEnd,
	type FluxerVoiceStageSwitchPorts,
	type FluxerVoiceStageVoiceState,
	fluxerVoiceStageJoin,
	fluxerVoiceStageRoleOf,
	isFluxerVoiceStageListenerSwitch,
} from './FluxerVoiceStage';
export {
	FLUXER_VOICE_WATCH_HOLD_MS,
	type FluxerVoiceChannelStream,
	type FluxerVoiceResumedWatch,
	type FluxerVoiceStreamOwner,
	FluxerVoiceWatchHold,
} from './FluxerVoiceWatchHold';
export {
	VOICE_CONNECT_TIMELINE_STEPS_MAX,
	type VoiceConnectClock,
	VoiceConnectStep,
	VoiceConnectTimeline,
	type VoiceConnectTimelineReconnect,
	type VoiceConnectTimelineSnapshot,
	type VoiceConnectTimelineStep,
	voiceConnectTimeline,
} from './VoiceConnectTimeline';
export {
	VOICE_MEDIA_STALL_REJOIN_MS,
	VOICE_MEDIA_STALL_REJOIN_RESET_MS,
	VOICE_PLAYOUT_STALL_MS,
	type VoiceMediaStallObservation,
	VoiceMediaStallRecovery,
	type VoicePlayoutObservation,
	VoicePlayoutStall,
	VoicePlayoutStallCause,
} from './VoiceMediaRecovery';
export {
	isCameraParticipantLimitReached,
	isCameraUserCapBlocked,
	isFluxerVoiceRoomByVoiceStates,
	isVoiceChannelFullForJoin,
	type VoiceCameraParticipantLimitInput,
	type VoiceCameraUserCapInput,
	type VoiceChannelCapacityInput,
	type VoiceRoomCapacityVoiceState,
} from './VoiceRoomCapacity';
export type {
	FluxerVoiceGatewayRefusal,
	FluxerVoiceJoinGate,
	FluxerVoiceJoinGateReason,
	FluxerVoicePreJoinDecision,
	FluxerVoiceTargetVoiceState,
} from './WebVoiceSupport';
export {
	awaitFluxerVoiceJoinGate,
	FLUXER_VOICE_DESKTOP_MIN_CHROMIUM,
	fluxerVoiceJoinGate,
	fluxerVoicePreJoinDecision,
	fluxerVoiceRefusalReason,
} from './WebVoiceSupport';

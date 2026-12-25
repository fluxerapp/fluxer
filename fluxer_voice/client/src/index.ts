// SPDX-License-Identifier: AGPL-3.0-or-later

export {
	MediaProtection,
	mediaProtectionForJoin,
	STAGE_DAVE_PROTOCOL_VERSION,
} from './media/core/ClientCoreBinding';
export {FluxerVoiceReceiveOnlyError} from './media/FluxerVoiceMediaPump';
export {
	capFluxerVoiceScreenFrameRate,
	EMPTY_FLUXER_VOICE_DISPLAY_RATE,
	FLUXER_VOICE_HIGH_FRAME_RATE,
	type FluxerVoiceCommittedScreenClamp,
	type FluxerVoiceDisplayRate,
	type FluxerVoiceScreenCodec,
	FluxerVoiceScreenEncoder,
	type FluxerVoiceScreenFrameRate,
	FluxerVoiceScreenRateBlock,
	type FluxerVoiceScreenRateOption,
	type FluxerVoiceScreenSize,
	fluxerVoiceScreenClampStale,
	fluxerVoiceScreenRateOptions,
	fluxerVoiceScreenRateProbeResult,
	fluxerVoiceScreenRateSelectable,
	fluxerVoiceSoftwareH264Clamped,
	probeFluxerVoiceScreenRate,
	retargetFluxerVoiceDisplayRate,
	sampleFluxerVoiceDisplayRate,
} from './policy/ScreenRatePolicy';
export {
	EngineDisconnectReason,
	type ParticipantKey,
	type SessionId,
	type SSRC,
	type UserId,
} from './protocol/MediaEngineTypes';
export type {FluxerVoiceSessionDiagnostics} from './session/FluxerVoiceSession';
export type {VoiceClientLogger, VoiceLogFields} from './signalling/VoiceClientLogger';
export {VoiceGatewayDisconnectDecision, VoiceGatewayFailureReason} from './signalling/VoiceGatewayDisconnectDecision';
export {isFatalVoiceCloseCode, VoiceGatewaySocket} from './signalling/VoiceGatewaySocket';
export type * from './signalling/VoiceGatewaySocketContracts';
export {VoiceHandshakePhase, VoiceSocketState} from './signalling/VoiceGatewaySocketContracts';
export {createBrowserVoiceGatewayFactory, type VoiceGatewayFactory} from './signalling/VoiceGatewaySocketFactory';

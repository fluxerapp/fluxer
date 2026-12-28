// SPDX-License-Identifier: AGPL-3.0-or-later

export const FluxerVoiceOutcome = Object.freeze({
	MEDIA_UNREACHABLE: 'mediaUnreachable',
	CSP_BLOCKED: 'cspBlocked',
	DAVE_CONTROL: 'daveControl',
	REMOVED: 'removed',
	OVER_LIMIT: 'overLimit',
	TOKEN_REJECTED: 'tokenRejected',
	SERVER_SHUTDOWN: 'serverShutdown',
	CHUNK_LOAD_FAILED: 'chunkLoadFailed',
	TRANSPORT_LOST: 'transportLost',
	CHANNEL_FULL: 'channelFull',
	ENGINE_UNAVAILABLE: 'engineUnavailable',
	VOICE_ENGINE_STOPPED: 'voiceEngineStopped',
	SESSION_EXPIRED: 'sessionExpired',
	MEDIA_STALLED: 'mediaStalled',
	STREAM_INGRESS_FULL: 'streamIngressFull',
	STREAM_QOS_LIMIT: 'streamQosLimit',
	DIRECT_UNAVAILABLE: 'directUnavailable',
	DIRECT_REQUIRED: 'directRequired',
} as const);

export type FluxerVoiceOutcome = (typeof FluxerVoiceOutcome)[keyof typeof FluxerVoiceOutcome];

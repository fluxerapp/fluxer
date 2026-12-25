// SPDX-License-Identifier: AGPL-3.0-or-later

export type SessionId = string;
export type UserId = string;
export type SSRC = number;

export const VOICE_MEDIA_SINK_WANTS_LAYERS_MAX = 256;

export interface ParticipantKey {
	readonly userId: UserId;
	readonly sessionId: SessionId;
}

export const EngineDisconnectReason = Object.freeze({
	TRANSPORT: 'transport',
	MEDIA_UNREACHABLE: 'mediaUnreachable',
	CSP_BLOCKED: 'cspBlocked',
	ERROR: 'error',
	CLOSED: 'closed',
	REJOIN_VIA_MAIN_GATEWAY: 'rejoinViaMainGateway',
	ENGINE_STOPPED: 'engineStopped',
} as const);

export type EngineDisconnectReason = (typeof EngineDisconnectReason)[keyof typeof EngineDisconnectReason];

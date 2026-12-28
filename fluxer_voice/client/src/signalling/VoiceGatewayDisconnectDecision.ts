// SPDX-License-Identifier: AGPL-3.0-or-later

import invariant from 'tiny-invariant';
import {EngineDisconnectReason} from '../protocol/MediaEngineTypes';
import {WebSocketCloseCode} from '../protocol/VoiceCloseCodes';
import {VoiceCloseCode} from '../protocol/VoiceOpcode.generated';

export const VoiceGatewayFailureReason = Object.freeze({
	MEDIA_UNREACHABLE: 'mediaUnreachable',
	SERVER_REJECTED: 'serverRejected',
	REMOVED_FROM_CHANNEL: 'removedFromChannel',
	SESSION_EXPIRED: 'sessionExpired',
	OVER_LIMIT: 'overLimit',
	CALL_ENDED: 'callEnded',
	TOKEN_REJECTED: 'tokenRejected',
	RATE_LIMITED: 'rateLimited',
	DESTINATION_MISSING: 'destinationMissing',
	PROTOCOL_REJECTED: 'protocolRejected',
	BAD_REQUEST: 'badRequest',
	DAVE_UNSUPPORTED: 'daveUnsupported',
	STREAM_INGRESS_FULL: 'streamIngressFull',
	STREAM_QOS_LIMIT: 'streamQosLimit',
	DIRECT_UNAVAILABLE: 'directUnavailable',
	DIRECT_REQUIRED: 'directRequired',
} as const);

const VoiceDisconnectedCloseReason = Object.freeze({
	OVER_LIMIT: 'over_limit',
	SESSION_EXPIRED: 'session_expired',
	MEDIA_UNREACHABLE: 'media_unreachable',
	INGRESS_FULL: 'ingress_full',
	QOS_LIMIT: 'qos_limit',
	DIRECT_UNAVAILABLE: 'direct_unavailable',
	DIRECT_REQUIRED: 'direct_required',
} as const);

export type VoiceGatewayFailureReason = (typeof VoiceGatewayFailureReason)[keyof typeof VoiceGatewayFailureReason];

export class VoiceGatewayDisconnectDecision {
	private static readonly MEDIA_UNREACHABLE = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.MEDIA_UNREACHABLE,
		null,
	);
	private static readonly SERVER_REJECTED = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.SERVER_REJECTED,
		null,
	);
	private static readonly PROTOCOL_REJECTED = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.PROTOCOL_REJECTED,
		null,
	);
	private static readonly BAD_REQUEST = new VoiceGatewayDisconnectDecision(VoiceGatewayFailureReason.BAD_REQUEST, null);
	private static readonly TOKEN_REJECTED = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.TOKEN_REJECTED,
		null,
	);
	private static readonly DESTINATION_MISSING = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.DESTINATION_MISSING,
		null,
	);
	private static readonly REMOVED_FROM_CHANNEL = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.REMOVED_FROM_CHANNEL,
		null,
	);
	private static readonly OVER_LIMIT = new VoiceGatewayDisconnectDecision(VoiceGatewayFailureReason.OVER_LIMIT, null);
	private static readonly SESSION_EXPIRED = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.SESSION_EXPIRED,
		null,
	);
	private static readonly DAVE_UNSUPPORTED = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.DAVE_UNSUPPORTED,
		null,
	);
	private static readonly RATE_LIMITED = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.RATE_LIMITED,
		null,
	);
	private static readonly STREAM_INGRESS_FULL = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.STREAM_INGRESS_FULL,
		null,
	);
	private static readonly STREAM_QOS_LIMIT = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.STREAM_QOS_LIMIT,
		null,
	);
	private static readonly DIRECT_UNAVAILABLE = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.DIRECT_UNAVAILABLE,
		null,
	);
	private static readonly DIRECT_REQUIRED = new VoiceGatewayDisconnectDecision(
		VoiceGatewayFailureReason.DIRECT_REQUIRED,
		null,
	);
	private static readonly CALL_ENDED = new VoiceGatewayDisconnectDecision(VoiceGatewayFailureReason.CALL_ENDED, null);
	private static readonly REJOIN_VIA_MAIN_GATEWAY = new VoiceGatewayDisconnectDecision(
		null,
		EngineDisconnectReason.REJOIN_VIA_MAIN_GATEWAY,
	);
	private static readonly CLOSED = new VoiceGatewayDisconnectDecision(null, EngineDisconnectReason.CLOSED);
	private static readonly TRANSPORT = new VoiceGatewayDisconnectDecision(null, EngineDisconnectReason.TRANSPORT);

	private constructor(
		readonly failureReason: VoiceGatewayFailureReason | null,
		readonly engineDisconnectReason: EngineDisconnectReason | null,
	) {
		if (failureReason == null) {
			invariant(engineDisconnectReason != null, 'Gateway disconnect decision must have one outcome');
		} else {
			invariant(engineDisconnectReason == null, 'Gateway disconnect decision must not have two outcomes');
		}
		Object.freeze(this);
	}

	static resolve(code: number, reason = ''): VoiceGatewayDisconnectDecision {
		switch (code) {
			case WebSocketCloseCode.CLIENT_RESUMABLE:
				return VoiceGatewayDisconnectDecision.SERVER_REJECTED;
			case VoiceCloseCode.UNKNOWN_OPCODE:
			case VoiceCloseCode.DECODE_ERROR:
			case VoiceCloseCode.UNKNOWN_PROTOCOL:
			case VoiceCloseCode.UNKNOWN_ENCRYPTION_MODE:
				return VoiceGatewayDisconnectDecision.PROTOCOL_REJECTED;
			case VoiceCloseCode.BAD_REQUEST:
				return VoiceGatewayDisconnectDecision.BAD_REQUEST;
			case VoiceCloseCode.NOT_AUTHENTICATED:
			case VoiceCloseCode.AUTHENTICATION_FAILED:
			case VoiceCloseCode.ALREADY_AUTHENTICATED:
				return VoiceGatewayDisconnectDecision.TOKEN_REJECTED;
			case VoiceCloseCode.SERVER_NOT_FOUND:
				return VoiceGatewayDisconnectDecision.DESTINATION_MISSING;
			case VoiceCloseCode.DISCONNECTED:
				return VoiceGatewayDisconnectDecision.resolveDisconnected(reason);
			case VoiceCloseCode.DAVE_REQUIRED:
				return VoiceGatewayDisconnectDecision.DAVE_UNSUPPORTED;
			case VoiceCloseCode.RATE_LIMITED:
				return VoiceGatewayDisconnectDecision.RATE_LIMITED;
			case VoiceCloseCode.DISCONNECTED_ALL:
				return VoiceGatewayDisconnectDecision.CALL_ENDED;
			case VoiceCloseCode.WEBRTC_CRASHED:
			case VoiceCloseCode.VOICE_SERVER_CRASHED:
			case VoiceCloseCode.SESSION_NO_LONGER_VALID:
			case VoiceCloseCode.VOICE_SESSION_MOVED:
			case VoiceCloseCode.ROOM_KIND_MISMATCH:
				return VoiceGatewayDisconnectDecision.REJOIN_VIA_MAIN_GATEWAY;
			case WebSocketCloseCode.NORMAL_CLOSURE:
				return VoiceGatewayDisconnectDecision.CLOSED;
			default:
				return VoiceGatewayDisconnectDecision.TRANSPORT;
		}
	}

	private static resolveDisconnected(reason: string): VoiceGatewayDisconnectDecision {
		switch (reason) {
			case VoiceDisconnectedCloseReason.OVER_LIMIT:
				return VoiceGatewayDisconnectDecision.OVER_LIMIT;
			case VoiceDisconnectedCloseReason.SESSION_EXPIRED:
				return VoiceGatewayDisconnectDecision.SESSION_EXPIRED;
			case VoiceDisconnectedCloseReason.MEDIA_UNREACHABLE:
				return VoiceGatewayDisconnectDecision.MEDIA_UNREACHABLE;
			case VoiceDisconnectedCloseReason.INGRESS_FULL:
				return VoiceGatewayDisconnectDecision.STREAM_INGRESS_FULL;
			case VoiceDisconnectedCloseReason.QOS_LIMIT:
				return VoiceGatewayDisconnectDecision.STREAM_QOS_LIMIT;
			case VoiceDisconnectedCloseReason.DIRECT_UNAVAILABLE:
				return VoiceGatewayDisconnectDecision.DIRECT_UNAVAILABLE;
			case VoiceDisconnectedCloseReason.DIRECT_REQUIRED:
				return VoiceGatewayDisconnectDecision.DIRECT_REQUIRED;
			default:
				return VoiceGatewayDisconnectDecision.REMOVED_FROM_CHANNEL;
		}
	}
}

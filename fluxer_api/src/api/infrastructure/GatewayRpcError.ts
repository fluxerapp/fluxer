// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {BadRequestError} from '@fluxer/errors/src/domains/core/BadRequestError';

export const GatewayRpcMethodErrorCodes = {
	OVERLOADED: 'overloaded',
	GUILD_OVERLOADED: 'guild_overloaded',
	INTERNAL_ERROR: 'internal_error',
	TIMEOUT: 'timeout',
	NO_RESPONDERS: 'no_responders',
	GUILD_NOT_FOUND: 'guild_not_found',
	FORBIDDEN: 'forbidden',
	CHANNEL_NOT_FOUND: 'channel_not_found',
	CHANNEL_NOT_VOICE: 'channel_not_voice',
	CALL_ALREADY_EXISTS: 'call_already_exists',
	CALL_NOT_FOUND: 'call_not_found',
	USER_NOT_IN_VOICE: 'user_not_in_voice',
	CONNECTION_NOT_FOUND: 'connection_not_found',
	MODERATOR_MISSING_CONNECT: 'moderator_missing_connect',
	TARGET_MISSING_CONNECT: 'target_missing_connect',
	INVALID_PARAMS: 'invalid_params',
	BATCH_TOO_LARGE: 'batch_too_large',
	UNKNOWN_METHOD: 'unknown_method',
	NOT_STAGE: 'not_stage',
	NOT_IN_CHANNEL: 'not_in_channel',
	SPEAKERS_FULL: 'speakers_full',
	QUEUE_FULL: 'queue_full',
	TIMED_OUT: 'timed_out',
	NOT_LIVE: 'not_live',
	STAGE_FULL: 'stage_full',
	STAGE_UNAVAILABLE: 'stage_unavailable',
	STAGE_CHANNELS_UNAVAILABLE: 'stage_channels_unavailable',
} as const;

export class GatewayRpcMethodError extends Error {
	readonly code: string;

	constructor(code: string) {
		super(code);
		this.name = 'GatewayRpcMethodError';
		this.code = code;
	}
}

export class GatewayRpcValidationError extends BadRequestError {
	constructor(gatewayCode: string) {
		super({code: APIErrorCodes.INVALID_FORM_BODY, message: gatewayCode});
		this.name = 'GatewayRpcValidationError';
	}
}

export function isGatewayValidationCode(code: string): boolean {
	return (
		code === GatewayRpcMethodErrorCodes.INVALID_PARAMS ||
		code.startsWith('validation_') ||
		code.endsWith('_validation_error')
	);
}

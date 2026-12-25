// SPDX-License-Identifier: AGPL-3.0-or-later

export const VOICE_GATEWAY_HEARTBEAT_INTERVAL_MS_MIN = 1_000;
export const VOICE_GATEWAY_HEARTBEAT_INTERVAL_MS_MAX = 60_000;

export class InvalidVoiceGatewayHeartbeatIntervalError extends Error {
	constructor() {
		super(
			`Voice gateway heartbeat interval must be a safe integer between ${VOICE_GATEWAY_HEARTBEAT_INTERVAL_MS_MIN} and ${VOICE_GATEWAY_HEARTBEAT_INTERVAL_MS_MAX} milliseconds`,
		);
		this.name = 'InvalidVoiceGatewayHeartbeatIntervalError';
	}
}

export function requireVoiceGatewayHeartbeatIntervalMs(value: unknown): number {
	if (typeof value !== 'number') {
		throw new InvalidVoiceGatewayHeartbeatIntervalError();
	}
	if (!Number.isSafeInteger(value)) {
		throw new InvalidVoiceGatewayHeartbeatIntervalError();
	}
	if (value < VOICE_GATEWAY_HEARTBEAT_INTERVAL_MS_MIN) {
		throw new InvalidVoiceGatewayHeartbeatIntervalError();
	}
	if (value > VOICE_GATEWAY_HEARTBEAT_INTERVAL_MS_MAX) {
		throw new InvalidVoiceGatewayHeartbeatIntervalError();
	}
	return value;
}

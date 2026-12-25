// SPDX-License-Identifier: AGPL-3.0-or-later

import {isRecord} from '@fluxer/record_utils/src/RecordGuards';

export const DISPATCH_FLUSH_DELAY_MS = 50;
export const DISPATCH_IDLE_TIMEOUT_MS = 1000;
export const DISPATCH_IDLE_RETRY_TIMEOUT_MS = 200;
const DISPATCH_IDLE_MIN_BUDGET_MS = 1000 / 60 / 8;

const IMMEDIATE_DISPATCH_TYPES = new Set(['READY', 'RESUMED', 'STAGE_INSTANCE_DELETE']);

const CRITICAL_DISPATCH_TYPES = new Set([
	'READY',
	'RESUMED',
	'VOICE_STATE_UPDATE',
	'VOICE_SERVER_UPDATE',
	'VOICE_API_AVAILABLE',
	'VOICE_SIGNAL',
	'VOICE_JOIN_QUEUED',
	'STAGE_INSTANCE_CREATE',
	'STAGE_INSTANCE_UPDATE',
	'STAGE_INSTANCE_DELETE',
	'CALL_CREATE',
	'CALL_UPDATE',
	'CALL_DELETE',
	'SESSIONS_REPLACE',
	'STREAM_CREATE',
	'STREAM_UPDATE',
	'STREAM_DELETE',
	'STREAM_SERVER_UPDATE',
	'VOICE_CHANNEL_EFFECT_SEND',
]);

export type GatewayDispatchFlushMode = 'immediate' | 'deferred';

export function selectGatewayDispatchFlushMode(
	dispatchType: string,
	data: unknown,
	sessionId: string | null,
): GatewayDispatchFlushMode {
	if (IMMEDIATE_DISPATCH_TYPES.has(dispatchType)) return 'immediate';
	return isOwnSessionVoiceState(dispatchType, data, sessionId) ? 'immediate' : 'deferred';
}

function isOwnSessionVoiceState(dispatchType: string, data: unknown, sessionId: string | null): boolean {
	return (
		dispatchType === 'VOICE_STATE_UPDATE' && sessionId !== null && isRecord(data) && data['session_id'] === sessionId
	);
}

export function isCriticalGatewayDispatch(dispatchType: string | null): boolean {
	return dispatchType != null && CRITICAL_DISPATCH_TYPES.has(dispatchType);
}

export function shouldSkipIdleWait(criticalWorkScheduled: boolean, idleCallbackSupported: boolean): boolean {
	return criticalWorkScheduled || !idleCallbackSupported;
}

export function shouldRetryIdleWait(didTimeout: boolean, timeRemainingMs: number): boolean {
	return !didTimeout && timeRemainingMs < DISPATCH_IDLE_MIN_BUDGET_MS;
}

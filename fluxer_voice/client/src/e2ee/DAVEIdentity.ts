// SPDX-License-Identifier: AGPL-3.0-or-later

import {requireVoiceSessionId} from '../signalling/VoiceIdentityInvariants';

const STATIC_CLIENT_SESSION_ID_PATTERN = /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/;

export function requireStoredStaticClientSessionId(value: unknown): string {
	if (typeof value !== 'string' || !STATIC_CLIENT_SESSION_ID_PATTERN.test(value)) {
		throw new Error('Stored DAVE static_client_session_id must use the canonical lowercase UUID form');
	}
	return value;
}

export function requireDAVEConnectionId(connectionId: string, userId: string): string {
	return requireVoiceSessionId(connectionId, userId, 'DAVE');
}

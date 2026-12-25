// SPDX-License-Identifier: AGPL-3.0-or-later

import invariant from 'tiny-invariant';

const VOICE_SESSION_ID_PATTERN = /^[a-z0-9-]{1,32}$/;

function voiceUserIdDiagnosticLabel(userId: string | null): string {
	if (userId == null) {
		return 'unknown';
	}
	return userId;
}

export function requireVoiceUserId(userId: string | null, context: string): string {
	invariant(typeof userId === 'string' && userId.length > 0, `${context} user id must be non-empty`);
	return userId;
}

export function requireVoiceSessionId(sessionId: string | null, userId: string | null, context: string): string {
	invariant(
		typeof sessionId === 'string' && sessionId.length > 0,
		`${context} session id missing for user=${voiceUserIdDiagnosticLabel(userId)}`,
	);
	invariant(
		VOICE_SESSION_ID_PATTERN.test(sessionId),
		`${context} session id must be 1 to 32 characters of [a-z0-9-] for user=${voiceUserIdDiagnosticLabel(userId)}`,
	);
	return sessionId;
}

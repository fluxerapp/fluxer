// SPDX-License-Identifier: AGPL-3.0-or-later

export const DAVEPeerVerificationState = Object.freeze({
	UNVERIFIED: 'unverified',
	VERIFIED: 'verified',
	KEY_CHANGED: 'keyChanged',
} as const);

export type DAVEPeerVerificationState = (typeof DAVEPeerVerificationState)[keyof typeof DAVEPeerVerificationState];

export const DAVEVerificationMessageId = Object.freeze({
	VERIFIED: 'dave.verification.verified',
	UNVERIFIED: 'dave.verification.unverified',
	KEY_CHANGED: 'dave.verification.key_changed',
	KEY_NOT_PUBLISHED: 'dave.verification.key_not_published',
	CONFIRM_MATCHING_CODE: 'dave.verification.confirm_matching_code',
	VERIFICATION_FAILED: 'dave.verification.verification_failed',
} as const);

export type DAVEVerificationMessageId = (typeof DAVEVerificationMessageId)[keyof typeof DAVEVerificationMessageId];

export function daveVerificationStateMessageId(state: DAVEPeerVerificationState): DAVEVerificationMessageId {
	if (state === DAVEPeerVerificationState.VERIFIED) {
		return DAVEVerificationMessageId.VERIFIED;
	}
	if (state === DAVEPeerVerificationState.KEY_CHANGED) {
		return DAVEVerificationMessageId.KEY_CHANGED;
	}
	if (state === DAVEPeerVerificationState.UNVERIFIED) {
		return DAVEVerificationMessageId.UNVERIFIED;
	}
	throw new Error(`Unknown media encryption peer verification state: ${state satisfies never}`);
}

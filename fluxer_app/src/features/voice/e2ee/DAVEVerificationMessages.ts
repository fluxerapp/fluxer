// SPDX-License-Identifier: AGPL-3.0-or-later

import type {DAVEVerificationMessageId} from '@fluxer/voice_client/e2ee';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

type ShownDAVEVerificationMessageId = Extract<
	DAVEVerificationMessageId,
	'dave.verification.verified' | 'dave.verification.confirm_matching_code' | 'dave.verification.verification_failed'
>;

const DAVE_VERIFICATION_MESSAGES: Readonly<Record<ShownDAVEVerificationMessageId, MessageDescriptor>> = {
	'dave.verification.verified': msg({
		message: 'Verified',
		comment:
			'Voice privacy status of a call member whose verification code you confirmed matches. Shown next to a check mark in the call privacy list and on the button of the verification window.',
	}),
	'dave.verification.confirm_matching_code': msg({
		message: 'Mark as verified',
		comment: 'Button that records that the verification code you compared with a call member matches.',
	}),
	'dave.verification.verification_failed': msg({
		message: "Couldn't save this verification. Try again.",
		comment: 'Error shown when marking a call member as verified could not be saved.',
	}),
};

export const VERIFIED_DESCRIPTOR = DAVE_VERIFICATION_MESSAGES['dave.verification.verified'];
export const MARK_AS_VERIFIED_DESCRIPTOR = DAVE_VERIFICATION_MESSAGES['dave.verification.confirm_matching_code'];
export const VERIFICATION_FAILED_DESCRIPTOR = DAVE_VERIFICATION_MESSAGES['dave.verification.verification_failed'];

export const PRIVACY_DESCRIPTOR = msg({
	message: 'Privacy',
	comment:
		'Tab in the voice connection details that shows the call privacy code, stream codes and the people you can verify.',
});

export const PRIVACY_CODE_DESCRIPTOR = msg({
	message: 'Privacy code',
	comment:
		'Label for the 30-digit code everyone in an end-to-end encrypted call sees, and the stream menu item that shows the code of one screen share. It changes when people join or leave.',
});

export const PRIVACY_CODE_HINT_DESCRIPTOR = msg({
	message: 'Everyone in the call sees the same code.',
	comment:
		'Hint under the call privacy code. People compare the code with each other to check that the call is end-to-end encrypted.',
});

export const SETTING_UP_ENCRYPTION_DESCRIPTOR = msg({
	message: 'Setting up encryption',
	comment: 'Shown on your own call while its end-to-end encryption keys are still being set up.',
});

export const END_TO_END_ENCRYPTED_DESCRIPTOR = msg({
	message: 'End-to-end encrypted',
	comment:
		'Short state of a voice call or channel whose audio, video and screen shares are end-to-end encrypted. Shown next to a lock.',
});

export const END_TO_END_ENCRYPTION_UNAVAILABLE_DESCRIPTOR = msg({
	message: "Someone here can't use end-to-end encryption.",
	comment:
		'Short state of a voice call or channel where at least one member, usually an outdated app or bot, cannot use end-to-end encryption. Shown next to an open lock.',
});

export const STREAMS_DESCRIPTOR = msg({
	message: 'Streams',
	comment: 'Heading of the screen share list in the call privacy panel. Each stream has its own privacy code.',
});

export const PEOPLE_DESCRIPTOR = msg({
	message: 'People',
	comment: 'Heading of the list of other call members in the call privacy panel, each with a Verify button.',
});

export const STREAM_WATCH_TO_SEE_CODE_DESCRIPTOR = msg({
	message: 'Watch to see the code',
	comment:
		"Shown in place of the privacy code of another member's screen share you are not watching. Only people watching a stream get its code.",
});

export const STREAM_NO_VIEWERS_DESCRIPTOR = msg({
	message: 'No viewers yet',
	comment: 'Shown in place of the privacy code of your own screen share while nobody watches it.',
});

export const STREAM_PREVIEW_NOT_E2EE_DESCRIPTOR = msg({
	message: "Preview images aren't end-to-end encrypted.",
	comment:
		'Shown once under the screen shares in the call privacy panel. The still preview image of a stream is uploaded outside the call encryption, so the stream privacy code does not cover it.',
});

export const COMPARE_CODE_WITH_DESCRIPTOR = msg({
	message: 'Compare these numbers with {displayName}.',
	comment:
		'First line of the verification window. displayName is the call member you compare the 45-digit code with, for example in person or over another app.',
});

export const VERIFICATION_ROTATION_NOTE_DESCRIPTOR = msg({
	message: 'The code changes every call unless you both use a saved identity.',
	comment:
		'Note under the 45-digit verification code. A saved identity is the opt-in device setting under Settings, Privacy and safety, Voice encryption.',
});

export const VERIFICATION_THIS_CALL_ONLY_DESCRIPTOR = msg({
	message: 'Verified for this call only.',
	comment:
		'Note in the verification window after you verified a call member while your device could not add its saved identity to your account, so the verification does not apply to later calls.',
});

export const VERIFY_ENCRYPTION_DESCRIPTOR = msg({
	message: 'Verify encryption',
	comment:
		'Menu item, button and window title that show the 45-digit verification code you compare with this call member.',
});

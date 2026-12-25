// SPDX-License-Identifier: AGPL-3.0-or-later

import i18n from '@app/app/I18n';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const SCREEN_SHARE_AUDIO_UNAVAILABLE_DESCRIPTOR = msg({
	message: 'Your screen share is live without audio.',
	comment:
		'Toast shown when a screen share starts or switches source but its audio could not be captured, so only the video is shared. A second sentence with the reason follows.',
	context: 'screen-share',
});
const SCREEN_SHARE_AUDIO_LOST_DESCRIPTOR = msg({
	message: 'Your screen share audio stopped. The video is still live.',
	comment:
		'Toast shown when the audio of a running screen share stops and could not be restarted. The video keeps going. A second sentence with the reason follows.',
	context: 'screen-share',
});
const SCREEN_SHARE_AUDIO_REASON_PERMISSION_DESCRIPTOR = msg({
	message: "Fluxer doesn't have permission to capture audio.",
	comment: 'Reason in a screen share audio toast: the operating system denied audio capture.',
	context: 'screen-share',
});
const SCREEN_SHARE_AUDIO_REASON_PIPEWIRE_DESCRIPTOR = msg({
	message: 'Sharing audio on Linux needs PipeWire.',
	comment: 'Reason in a screen share audio toast: the Linux system has no PipeWire audio server.',
	context: 'screen-share',
});
const SCREEN_SHARE_AUDIO_REASON_OS_DESCRIPTOR = msg({
	message: 'Sharing audio needs a newer version of your operating system.',
	comment: 'Reason in a screen share audio toast: the operating system is too old for audio capture.',
	context: 'screen-share',
});
const SCREEN_SHARE_AUDIO_REASON_APP_DESCRIPTOR = msg({
	message: "Fluxer couldn't find the audio of the shared app.",
	comment:
		'Reason in a screen share audio toast: the shared app window has no process whose audio can be captured, or that app closed.',
	context: 'screen-share',
});
const SCREEN_SHARE_AUDIO_REASON_SELF_DESCRIPTOR = msg({
	message: "Fluxer couldn't keep your call out of the shared audio.",
	comment:
		'Reason in a screen share audio toast: system audio capture could not exclude the voice call itself, so audio was left out to avoid an echo.',
	context: 'screen-share',
});
const SCREEN_SHARE_AUDIO_REASON_WHOLE_SCREEN_DESCRIPTOR = msg({
	message: "To share a whole screen's sound, use the desktop app.",
	comment:
		'Reason in a screen share audio toast on web: the browser would also capture the call itself when sharing an entire screen with audio, so the audio was left out.',
	context: 'screen-share',
});
const SCREEN_SHARE_AUDIO_REASON_UNSUPPORTED_DESCRIPTOR = msg({
	message: "Sharing audio isn't available on this device.",
	comment: 'Reason in a screen share audio toast: audio capture is not supported on this device or setup.',
	context: 'screen-share',
});
const SCREEN_SHARE_AUDIO_REASON_GENERIC_DESCRIPTOR = msg({
	message: 'Audio capture ran into an error.',
	comment: 'Reason in a screen share audio toast when no more specific reason is known.',
	context: 'screen-share',
});

const SCREEN_SHARE_AUDIO_TOAST_TIMEOUT_MS = 8000;

function reasonDescriptor(reason: string | null | undefined): MessageDescriptor {
	switch (reason) {
		case 'permission-denied':
			return SCREEN_SHARE_AUDIO_REASON_PERMISSION_DESCRIPTOR;
		case 'no-pipewire':
			return SCREEN_SHARE_AUDIO_REASON_PIPEWIRE_DESCRIPTOR;
		case 'os-version-too-old':
			return SCREEN_SHARE_AUDIO_REASON_OS_DESCRIPTOR;
		case 'target-pid-not-resolved':
		case 'source-is-not-window':
		case 'target-exited':
			return SCREEN_SHARE_AUDIO_REASON_APP_DESCRIPTOR;
		case 'system-audio-self-exclusion-unverified':
			return SCREEN_SHARE_AUDIO_REASON_SELF_DESCRIPTOR;
		case 'web-whole-screen-audio':
			return SCREEN_SHARE_AUDIO_REASON_WHOLE_SCREEN_DESCRIPTOR;
		case 'unsupported-platform':
		case 'addon-not-installed':
		case 'disabled-by-launch':
		case 'process-scope-unsupported':
		case 'electron-api-unavailable':
		case 'native-audio-api-unavailable':
			return SCREEN_SHARE_AUDIO_REASON_UNSUPPORTED_DESCRIPTOR;
		default:
			return SCREEN_SHARE_AUDIO_REASON_GENERIC_DESCRIPTOR;
	}
}

function showScreenShareAudioToast(lead: MessageDescriptor, reason: string | null | undefined): void {
	ToastCommands.createToast({
		type: 'error',
		children: `${i18n._(lead)} ${i18n._(reasonDescriptor(reason))}`,
		timeout: SCREEN_SHARE_AUDIO_TOAST_TIMEOUT_MS,
	});
}

export function showScreenShareAudioUnavailableToast(reason: string | null | undefined): void {
	showScreenShareAudioToast(SCREEN_SHARE_AUDIO_UNAVAILABLE_DESCRIPTOR, reason);
}

export function showScreenShareAudioLostToast(reason: string | null | undefined): void {
	showScreenShareAudioToast(SCREEN_SHARE_AUDIO_LOST_DESCRIPTOR, reason);
}

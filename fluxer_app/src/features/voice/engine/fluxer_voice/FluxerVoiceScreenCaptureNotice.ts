// SPDX-License-Identifier: AGPL-3.0-or-later

import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import type {NativeScreenCaptureNotice, NativeScreenShare} from '@fluxer/voice_client/livekit';
import {i18n, type MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const SCREEN_CAPTURE_NOTICE_TIMEOUT_MS = 10_000;

const FULLSCREEN_EXCLUSIVE_DESCRIPTOR = msg({
	message:
		'Your screen share froze because a game is running in exclusive fullscreen. Switch the game to borderless or windowed fullscreen.',
	comment:
		'Shown to the person sharing their screen when a game in exclusive fullscreen mode stops the screen share from getting new frames. Borderless and windowed fullscreen are display mode options in game settings.',
});

const WINDOW_MINIMIZED_DESCRIPTOR = msg({
	message: "The window you're sharing is minimized. Restore it so others can see it.",
	comment:
		'Shown to the person sharing a single window when that window is minimized, so viewers only see a still picture until the window is restored.',
});

function noticeDescriptor(notice: NativeScreenCaptureNotice): MessageDescriptor {
	switch (notice) {
		case 'fullscreenExclusiveStall':
			return FULLSCREEN_EXCLUSIVE_DESCRIPTOR;
		case 'windowMinimized':
			return WINDOW_MINIMIZED_DESCRIPTOR;
	}
}

export function watchFluxerVoiceScreenCaptureNotices(share: NativeScreenShare): void {
	let toastId: string | null = null;
	const show = (notice: NativeScreenCaptureNotice | null): void => {
		if (toastId !== null) {
			ToastCommands.destroyToast(toastId);
			toastId = null;
		}
		if (notice === null) return;
		toastId = ToastCommands.createToast({
			type: 'info',
			children: i18n._(noticeDescriptor(notice)),
			timeout: SCREEN_CAPTURE_NOTICE_TIMEOUT_MS,
		});
	};
	show(share.captureNotice);
	share.onCaptureNotice(show);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import GlobalShortcuts from '@app/features/input/state/GlobalShortcuts';
import Keybind from '@app/features/input/state/InputKeybind';
import {formatKeyCombo} from '@app/features/input/utils/KeybindUtils';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const PUSH_TO_TALK_ACTIONS = ['voice_push_to_talk', 'voice_push_to_talk_priority'] as const;

export const PUSH_TO_TALK_IS_ON_HOLD_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Push to talk is on. Hold {pushToTalkHint} to speak.',
	comment:
		'User-area voice status text shown when push-to-talk is active. The hint is the user-configured keybind label.',
});
const PUSH_TO_TALK_ON_WITHOUT_KEY_DESCRIPTOR = msg({
	message: 'Push-to-talk is on. Hold your push-to-talk key to speak.',
	comment:
		'Tooltip and screen reader label on the mic button when push-to-talk is on but the key has no name to show, for example when the Linux desktop assigns it.',
});

const PUSH_TO_TALK_REQUIRED_WITHOUT_KEY_DESCRIPTOR = msg({
	message: 'Push-to-talk is required in this channel. Set a push-to-talk key in Keybinds to speak.',
	comment:
		'Mic button label and toast when the channel does not allow voice activity and the member has no push-to-talk key, so the microphone stays off until they set one.',
});

export function isPushToTalkKeyMissing(): boolean {
	return isFluxerVoiceCaptureActive() && Keybind.isPushToTalkRequired() && !Keybind.hasPushToTalkKeybind();
}

export function showPushToTalkKeyMissing(i18n: I18n): void {
	ToastCommands.createToast({type: 'info', children: i18n._(PUSH_TO_TALK_REQUIRED_WITHOUT_KEY_DESCRIPTOR)});
}

export function getPushToTalkHint(i18n: I18n): string | null {
	for (const action of PUSH_TO_TALK_ACTIONS) {
		const trigger = GlobalShortcuts.getPortalTrigger(action);
		if (trigger) return trigger;
		const formatted = formatKeyCombo(i18n, Keybind.getByAction(action).combo);
		if (formatted) return formatted;
	}
	return null;
}

export function getPushToTalkWithoutKeyLabel(i18n: I18n): string {
	return i18n._(PUSH_TO_TALK_ON_WITHOUT_KEY_DESCRIPTOR);
}

export function getPushToTalkHoldLabel(i18n: I18n, descriptor: MessageDescriptor): string {
	if (isPushToTalkKeyMissing()) return i18n._(PUSH_TO_TALK_REQUIRED_WITHOUT_KEY_DESCRIPTOR);
	const pushToTalkHint = getPushToTalkHint(i18n);
	if (pushToTalkHint === null) return getPushToTalkWithoutKeyLabel(i18n);
	return i18n._(descriptor, {pushToTalkHint});
}

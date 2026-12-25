// SPDX-License-Identifier: AGPL-3.0-or-later

import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {i18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const PLAYOUT_STALLED_DESCRIPTOR = msg({
	message: 'Call audio stopped playing, so Fluxer restarted your output device.',
	comment:
		'Shown during a voice call when sound from the call stopped reaching the speakers or headphones and the app reopened the audio output device to fix it. The call itself keeps going.',
});

export function showVoicePlayoutStalled(): void {
	ToastCommands.createToast({type: 'info', children: i18n._(PLAYOUT_STALLED_DESCRIPTOR)});
}

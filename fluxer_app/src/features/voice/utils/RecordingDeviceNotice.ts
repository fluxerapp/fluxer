// SPDX-License-Identifier: AGPL-3.0-or-later

import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const RECORDING_DEVICE_FALLBACK_DESCRIPTOR = msg({
	message: "Your chosen microphone isn't available, so this recording uses the default microphone.",
	comment:
		'Toast shown when a voice message starts recording on the default microphone because the chosen one is missing.',
});

export function showRecordingDeviceFallback(i18n: I18n): void {
	ToastCommands.createToast({type: 'info', children: i18n._(RECORDING_DEVICE_FALLBACK_DESCRIPTOR)});
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import NoiseSuppressionAvailability from '@app/features/voice/utils/noise_suppression/NoiseSuppressionAvailability';
import {getDeepFilterSuspendedMessage} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionLabels';
import {i18n} from '@lingui/core';

export function noteFluxerVoiceNoiseFallback(owner: object, active: boolean): void {
	if (NoiseSuppressionAvailability.setDeepFilterSuspended(owner, active)) {
		ToastCommands.createToast({type: 'info', children: getDeepFilterSuspendedMessage(i18n)});
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import SoftwareEncoderWarning from '@app/features/voice/state/SoftwareEncoderWarning';
import type {ScreenShareEncoderMode} from '@app/features/voice/utils/CodecCapabilityDetector';
import type {FluxerVoiceScreenEncoderReport} from '@fluxer/voice_client/livekit';
import {i18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const SCREEN_ENCODE_FAILED_DESCRIPTOR = msg({
	message: "Your screen share stopped because your computer couldn't encode it. Try sharing again.",
	comment:
		'Shown to the person sharing their screen when every video encoder on their computer failed, so their screen share ended. The call itself keeps going.',
});

const CAMERA_ENCODE_FAILED_DESCRIPTOR = msg({
	message: "Your camera turned off because your computer couldn't encode its video. Try turning it on again.",
	comment:
		'Shown to the person using their camera in a call when every video encoder on their computer failed, so their camera turned off. The call itself keeps going.',
});

export function showFluxerVoiceLocalVideoEncodeFailed(source: 'camera' | 'screen'): void {
	ToastCommands.createToast({
		type: 'error',
		children: i18n._(source === 'screen' ? SCREEN_ENCODE_FAILED_DESCRIPTOR : CAMERA_ENCODE_FAILED_DESCRIPTOR),
	});
}

export function noteFluxerVoiceScreenEncoder(
	report: FluxerVoiceScreenEncoderReport,
	mode: ScreenShareEncoderMode,
	hardwareAvailable: boolean,
): void {
	if (report.hardware || mode === 'software' || !hardwareAvailable) return;
	SoftwareEncoderWarning.triggerWarning(report.codec, report.encoder);
}

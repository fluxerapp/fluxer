// SPDX-License-Identifier: AGPL-3.0-or-later

import {TURN_OFF_CAMERA_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import type {VoiceControlBarCameraLabel} from '@app/features/voice/components/VoiceControlBarStateMachine';
import {VOICE_CAMERA_USER_LIMIT_REACHED_DESCRIPTOR} from '@app/features/voice/engine/media_engine_facade/shared';
import {VOICE_TURN_ON_CAMERA_DESCRIPTOR} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {YOU_DON_T_HAVE_PERMISSION_TO_TURN_ON_DESCRIPTOR} from '@app/features/voice/utils/VoiceSharedMessageDescriptors';
import {VOICE_CHANNEL_CAMERA_USER_LIMIT} from '@fluxer/constants/src/LimitConstants';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const CAMERAS_DISABLED_LIMIT_DESCRIPTOR = msg({
	message: 'Cameras are off above {voiceChannelCameraUserLimit} participants',
	comment:
		'Tooltip in the voice control bar when cameras are disabled because the participant count exceeds the limit. {voiceChannelCameraUserLimit} is the configured threshold.',
});

export function getVoiceCameraControlLabel(i18n: I18n, label: VoiceControlBarCameraLabel): string {
	switch (label) {
		case 'noPermission':
			return i18n._(YOU_DON_T_HAVE_PERMISSION_TO_TURN_ON_DESCRIPTOR);
		case 'limitReached':
			return i18n._(CAMERAS_DISABLED_LIMIT_DESCRIPTOR, {voiceChannelCameraUserLimit: VOICE_CHANNEL_CAMERA_USER_LIMIT});
		case 'userCapReached':
			return i18n._(VOICE_CAMERA_USER_LIMIT_REACHED_DESCRIPTOR, {
				voiceChannelCameraUserLimit: VOICE_CHANNEL_CAMERA_USER_LIMIT,
			});
		case 'turnOff':
			return i18n._(TURN_OFF_CAMERA_DESCRIPTOR);
		case 'turnOn':
			return i18n._(VOICE_TURN_ON_CAMERA_DESCRIPTOR);
	}
}

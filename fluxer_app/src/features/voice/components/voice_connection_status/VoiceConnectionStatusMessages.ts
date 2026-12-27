// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceConnectionPanelFailedStatus} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const VOICE_CONNECTION_CONNECTING_DESCRIPTOR = msg({
	message: 'Connecting...',
	comment: 'Voice connection status while joining or reconnecting.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_RECONNECTING_DESCRIPTOR = msg({
	message: 'Reconnecting...',
	comment:
		'Voice connection panel status above the user area while the call is reconnecting after a drop. Trailing dots mean in progress.',
});

export const VOICE_CONNECTION_CONNECTED_DESCRIPTOR = msg({
	message: 'Voice connected',
	comment:
		'Voice connection panel status above the user area once audio can flow in the call. Shown in green. Keep it short, the panel is narrow.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_FAILED_DESCRIPTOR = msg({
	message: 'Connection failed',
	comment: 'Voice connection status when the most recent attempt to join the channel failed.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_NO_ROUTE_DESCRIPTOR = msg({
	message: 'No route',
	comment:
		'Voice connection panel status, shown in red, when the call could not connect because UDP traffic to the voice server seems blocked by the network. Matches the "No Route" status people know from other voice apps. Keep it short, the panel is narrow.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_UNAVAILABLE_DESCRIPTOR = msg({
	message: 'Voice unavailable',
	comment:
		'Voice connection panel status, shown in red, when the voice server for the call could not take it right now. Keep it short, the panel is narrow.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_STOPPED_DESCRIPTOR = msg({
	message: 'Voice stopped',
	comment:
		'Voice connection panel status, shown in red, when the voice engine on this device stopped during the call and the call ended. Keep it short, the panel is narrow.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_DISCONNECTED_DESCRIPTOR = msg({
	message: 'Disconnected',
	comment:
		'Voice connection panel status, shown in red, when the connection to the voice server kept dropping and the call ended. Keep it short, the panel is narrow.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_FAILED_STATUS_DESCRIPTORS: Readonly<
	Record<VoiceConnectionPanelFailedStatus, MessageDescriptor>
> = Object.freeze({
	failed: VOICE_CONNECTION_FAILED_DESCRIPTOR,
	noRoute: VOICE_CONNECTION_NO_ROUTE_DESCRIPTOR,
	unavailable: VOICE_CONNECTION_UNAVAILABLE_DESCRIPTOR,
	stopped: VOICE_CONNECTION_STOPPED_DESCRIPTOR,
	disconnected: VOICE_CONNECTION_DISCONNECTED_DESCRIPTOR,
});

export const SHOW_CALL_AVATARS_DESCRIPTOR = msg({
	message: 'Show call avatars',
	comment: 'Developer voice status menu option for displaying participant avatars.',
});

export const SHOW_CONNECTION_ID_DESCRIPTOR = msg({
	message: 'Show connection ID',
	comment: 'Developer voice status menu option for displaying the voice connection identifier.',
});

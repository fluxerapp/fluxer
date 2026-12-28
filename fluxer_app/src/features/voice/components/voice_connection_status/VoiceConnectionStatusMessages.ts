// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceConnectionPanelFailedStatus} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import type {FluxerVoiceDirectNotice, FluxerVoiceDirectSnapshot} from '@fluxer/voice_client/room';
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

export const VOICE_DIRECT_DESCRIPTOR = msg({
	message: 'Direct',
	comment:
		'Short status in a call on the new voice server when your voice and video go directly to the other person instead of through the voice server. Keep it short, it is shown as a small badge.',
	context: 'voice-direct-status',
});

export const VOICE_DIRECT_RELAY_DESCRIPTOR = msg({
	message: 'Direct through relay',
	comment:
		'Short status in a call when your voice and video go to the other person through a relay server that hides both IP addresses, still end-to-end encrypted. Keep it short, it is shown as a small badge.',
	context: 'voice-direct-status',
});

export const VOICE_DIRECT_HOSTED_DESCRIPTOR = msg({
	message: 'On the voice server',
	comment:
		'Short status in a call that could connect people directly but is going through the voice server right now. Keep it short, it is shown as a small badge.',
	context: 'voice-direct-status',
});

const VOICE_DIRECT_NOTICE_WEB_DESCRIPTOR = msg({
	message: 'Direct calls need the desktop app.',
	comment:
		'Explains why a call on the web app goes through the voice server: browsers cannot connect directly to other people.',
});

const VOICE_DIRECT_NOTICE_PEER_WEB_DESCRIPTOR = msg({
	message: 'The other person is on the web.',
	comment:
		'Explains why a call goes through the voice server: the other person uses the web app, which cannot connect directly.',
});

const VOICE_DIRECT_NOTICE_PEER_UNSUPPORTED_DESCRIPTOR = msg({
	message: "The other person's app can't connect directly.",
	comment:
		'Explains why a call goes through the voice server: the other person uses an app version without direct calls.',
});

const VOICE_DIRECT_NOTICE_DISABLED_DESCRIPTOR = msg({
	message: 'Direct calls are turned off right now.',
	comment: 'Explains why a call goes through the voice server: the service has turned direct calls off for now.',
});

const VOICE_DIRECT_NOTICE_THIRD_MEMBER_DESCRIPTOR = msg({
	message: 'Someone else is joining.',
	comment: 'Explains why a direct call moved back to the voice server: a third person is joining the call.',
});

const VOICE_DIRECT_NOTICE_FAILED_DESCRIPTOR = msg({
	message: "A direct connection couldn't be made. The app will try again.",
	comment: 'Explains why a call goes through the voice server: connecting directly to the other person did not work.',
});

const VOICE_DIRECT_NOTICE_LOST_DESCRIPTOR = msg({
	message: 'The direct connection dropped. The app will try again.',
	comment:
		'Explains why a call moved back to the voice server: the direct connection to the other person stopped working.',
});

const VOICE_DIRECT_NOTICE_MOVING_DESCRIPTOR = msg({
	message: 'The call is moving to another voice server.',
	comment:
		'Explains why a direct call moved back to the voice server for a moment: the call is being moved between servers.',
});

const VOICE_DIRECT_NOTICE_CONSENT_DESCRIPTOR = msg({
	message: 'Direct connection is off.',
	comment: 'Explains why a call goes through the voice server: you or the other person turned direct connection off.',
});

const VOICE_DIRECT_NOTICE_GRANT_DESCRIPTOR = msg({
	message: 'A moderator setting keeps this call on the voice server.',
	comment:
		'Explains why a call goes through the voice server: someone in the call was server muted, deafened or had video turned off by a moderator.',
});

export const VOICE_DIRECT_SCREEN_HOSTED_DESCRIPTOR = msg({
	message: 'Screen shares in this call go through the voice server.',
	comment:
		'Shown in a direct call when someone shares their screen: the screen share still goes through the voice server.',
});

export const VOICE_DIRECT_MESH_CONSENT_OFF_DESCRIPTOR = msg({
	message: "You won't hear anyone in this channel until you turn direct connection back on or leave.",
	comment:
		'Shown in a voice channel that connects everyone directly after you turned direct connection off. Nobody can reach you until you turn it back on or leave the channel.',
});

export const VOICE_DIRECT_UNREACHABLE_DESCRIPTOR = msg({
	message: "Can't reach {name} directly.",
	comment:
		'Shown in a voice channel that connects everyone directly when your app cannot reach one person, even through a relay. {name} is that person.',
});

export const VOICE_DIRECT_CONNECTION_LABEL_DESCRIPTOR = msg({
	message: 'Direct connection',
	comment:
		'Label of a switch in the call details. When on, your voice and video go directly to the other person when you are both on the desktop app.',
});

export const VOICE_DIRECT_CONNECTION_HINT_DESCRIPTOR = msg({
	message: 'The other person can see your IP address in a direct call unless you hide it.',
	comment: 'Description under the direct connection switch in the call details.',
});

export const VOICE_DIRECT_RELAY_ONLY_LABEL_DESCRIPTOR = msg({
	message: 'Hide my IP address in direct calls',
	comment:
		'Label of a switch in the call details. When on, direct calls go through a relay server so the other person never sees your IP address.',
});

export const VOICE_DIRECT_RELAY_ONLY_HINT_DESCRIPTOR = msg({
	message: 'Direct calls go through a relay server. This can add a little delay.',
	comment: 'Description under the switch that hides your IP address in direct calls.',
});

const VOICE_DIRECT_NOTICE_DESCRIPTORS: Readonly<Record<FluxerVoiceDirectNotice, MessageDescriptor>> = Object.freeze({
	web: VOICE_DIRECT_NOTICE_WEB_DESCRIPTOR,
	peer_web: VOICE_DIRECT_NOTICE_PEER_WEB_DESCRIPTOR,
	peer_unsupported: VOICE_DIRECT_NOTICE_PEER_UNSUPPORTED_DESCRIPTOR,
	disabled: VOICE_DIRECT_NOTICE_DISABLED_DESCRIPTOR,
	third_member: VOICE_DIRECT_NOTICE_THIRD_MEMBER_DESCRIPTOR,
	failed: VOICE_DIRECT_NOTICE_FAILED_DESCRIPTOR,
	lost: VOICE_DIRECT_NOTICE_LOST_DESCRIPTOR,
	moving: VOICE_DIRECT_NOTICE_MOVING_DESCRIPTOR,
	consent: VOICE_DIRECT_NOTICE_CONSENT_DESCRIPTOR,
	grant: VOICE_DIRECT_NOTICE_GRANT_DESCRIPTOR,
});

export function voiceDirectLabelDescriptor(snapshot: FluxerVoiceDirectSnapshot): MessageDescriptor {
	if (snapshot.mode === 'hosted' || snapshot.path === null) return VOICE_DIRECT_HOSTED_DESCRIPTOR;
	return snapshot.path === 'relay' ? VOICE_DIRECT_RELAY_DESCRIPTOR : VOICE_DIRECT_DESCRIPTOR;
}

export function voiceDirectNoticeDescriptor(snapshot: FluxerVoiceDirectSnapshot): MessageDescriptor | null {
	if (snapshot.mode === 'mesh' && !snapshot.consent) return VOICE_DIRECT_MESH_CONSENT_OFF_DESCRIPTOR;
	return snapshot.notice === null ? null : VOICE_DIRECT_NOTICE_DESCRIPTORS[snapshot.notice];
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	VoiceConnectionPanelFailure,
	VoiceConnectionQualityLevel,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import type {FluxerVoiceDirectNotice, FluxerVoiceDirectSnapshot} from '@fluxer/voice_client/room';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const VOICE_CONNECTION_CONNECTING_DESCRIPTOR = msg({
	message: 'Connecting...',
	comment: 'Voice connection status while joining or reconnecting.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_SECURING_DESCRIPTOR = msg({
	message: 'Securing...',
	comment:
		'Voice connection panel status above the user area while the call sets up end-to-end encryption keys, right before audio starts. Trailing dots mean in progress. Keep it short, the panel is narrow.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_MOVING_DESCRIPTOR = msg({
	message: 'Switching server...',
	comment:
		'Voice connection panel status above the user area while the call moves to another voice server. The person stays in the channel. Trailing dots mean in progress. Keep it short, the panel is narrow.',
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

export const VOICE_CONNECTION_POOR_DESCRIPTOR = msg({
	message: 'Poor connection',
	comment:
		'Voice connection panel status above the user area while the call is connected but audio is very late or much of it is lost. Shown in red. Keep it short, the panel is narrow.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_FAILED_DESCRIPTOR = msg({
	message: 'Connection failed',
	comment: 'Voice connection status when the most recent attempt to join the channel failed.',
	context: 'voice-connection-status',
});

export const VOICE_CONNECTION_MEDIA_UNREACHABLE_DESCRIPTOR = msg({
	message: 'Voice calls need UDP, and your network seems to block it.',
	comment:
		'Shown when a call could not connect because UDP traffic to the voice server seems blocked by the network. The app cannot detect this for sure, so keep the hedge ("seems"). UDP is a technical term, keep it as is.',
});

export const VOICE_CONNECTION_FAILURE_TITLES: Readonly<Record<VoiceConnectionPanelFailure, MessageDescriptor>> =
	Object.freeze({
		connectTimeout: msg({
			message: 'Timed out',
			comment:
				'Voice connection panel status, shown in red, when the voice server took too long to answer the join. Keep it short, the panel is narrow.',
			context: 'voice-connection-status',
		}),
		gatewayTimeout: msg({
			message: 'No reply',
			comment:
				'Voice connection panel status, shown in red, when Fluxer did not answer the request to join the call in time. Keep it short, the panel is narrow.',
			context: 'voice-connection-status',
		}),
		refused: msg({
			message: "Couldn't join",
			comment:
				'Voice connection panel status, shown in red, when the voice server turned down the request to join, for example because the channel is full. Keep it short, the panel is narrow.',
			context: 'voice-connection-status',
		}),
		mediaUnreachable: msg({
			message: 'No route',
			comment:
				'Voice connection panel status, shown in red, when the call could not connect because UDP traffic to the voice server seems blocked by the network. Matches the "No route" status people know from other voice apps. Keep it short, the panel is narrow.',
			context: 'voice-connection-status',
		}),
		engineUnavailable: msg({
			message: 'Voice unavailable',
			comment:
				'Voice connection panel status, shown in red, when the voice server for the call could not take it right now. Keep it short, the panel is narrow.',
			context: 'voice-connection-status',
		}),
		engineStopped: msg({
			message: 'Voice stopped',
			comment:
				'Voice connection panel status, shown in red, when the voice engine on this device stopped during the call and the call ended. Keep it short, the panel is narrow.',
			context: 'voice-connection-status',
		}),
		transportLost: msg({
			message: 'Disconnected',
			comment:
				'Voice connection panel status, shown in red, when the connection to the voice server kept dropping and the call ended. Keep it short, the panel is narrow.',
			context: 'voice-connection-status',
		}),
		audibleTimeout: msg({
			message: 'No audio',
			comment:
				'Voice connection panel status, shown in red, when the call connected but audio never started. Keep it short, the panel is narrow.',
			context: 'voice-connection-status',
		}),
		engine: msg({
			message: 'Voice error',
			comment:
				'Voice connection panel status, shown in red, when the voice engine hit an error while joining. Keep it short, the panel is narrow.',
			context: 'voice-connection-status',
		}),
		transport: VOICE_CONNECTION_FAILED_DESCRIPTOR,
	});

const CHECK_CONNECTION_ADVICE_DESCRIPTOR = msg({
	message: 'Check your internet connection, then try again.',
	comment:
		'Advice under the reason in the red callout of the voice connection details popout after a call failed. Tells the person what to do next. One or two short sentences.',
});

export const VOICE_CONNECTION_FAILURE_ADVICE: Readonly<Record<VoiceConnectionPanelFailure, MessageDescriptor>> =
	Object.freeze({
		connectTimeout: msg({
			message: 'The server may be busy. Wait a moment, then try again.',
			comment:
				'Advice under the reason in the red callout of the voice connection details popout after a call failed. Tells the person what to do next. One or two short sentences.',
		}),
		gatewayTimeout: CHECK_CONNECTION_ADVICE_DESCRIPTOR,
		refused: msg({
			message: 'The channel may be full, or it may need a newer version of Fluxer.',
			comment:
				'Advice under the reason in the red callout of the voice connection details popout after a call failed. Tells the person what to do next. One or two short sentences.',
		}),
		mediaUnreachable: msg({
			message: 'Voice calls need UDP. Try another network, or ask whoever runs this one to allow UDP.',
			comment:
				'Advice under the reason in the red callout of the voice connection details popout after a call failed. Tells the person what to do next. One or two short sentences.',
		}),
		engineUnavailable: msg({
			message: 'This usually clears up within a minute.',
			comment:
				'Advice under the reason in the red callout of the voice connection details popout after a call failed. Tells the person what to do next. One or two short sentences.',
		}),
		engineStopped: msg({
			message: 'Joining again restarts the voice engine.',
			comment:
				'Advice under the reason in the red callout of the voice connection details popout after a call failed. Tells the person what to do next. One or two short sentences.',
		}),
		transportLost: msg({
			message: 'Check your internet connection, then join again.',
			comment:
				'Advice under the reason in the red callout of the voice connection details popout after a call failed. Tells the person what to do next. One or two short sentences.',
		}),
		audibleTimeout: msg({
			message: 'Trying again usually fixes this.',
			comment:
				'Advice under the reason in the red callout of the voice connection details popout after a call failed. Tells the person what to do next. One or two short sentences.',
		}),
		engine: msg({
			message: 'Try again. If it keeps happening, copy the voice diagnostics for a bug report.',
			comment:
				'Advice under the reason in the red callout of the voice connection details popout after a call failed. Tells the person what to do next. One or two short sentences.',
		}),
		transport: CHECK_CONNECTION_ADVICE_DESCRIPTOR,
	});

export const VOICE_CONNECTION_FAILURE_LINES: Readonly<Record<VoiceConnectionPanelFailure, MessageDescriptor>> =
	Object.freeze({
		connectTimeout: msg({
			message: 'The voice server took too long to answer.',
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
		gatewayTimeout: msg({
			message: "Fluxer didn't reply to the join in time.",
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
		refused: msg({
			message: 'The voice server turned down the join.',
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
		mediaUnreachable: msg({
			message: 'Your network seems to block UDP.',
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
		engineUnavailable: msg({
			message: 'No voice server can take the call.',
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
		engineStopped: msg({
			message: 'The voice engine on this device stopped.',
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
		transportLost: msg({
			message: 'The connection kept dropping.',
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
		audibleTimeout: msg({
			message: 'Audio never started.',
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
		engine: msg({
			message: 'The voice engine hit an error.',
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
		transport: msg({
			message: "Fluxer couldn't reach the voice server.",
			comment:
				'Short reason next to the Try again button in the voice panel above the user area, under the red status. Two short lines at most, the panel is narrow.',
		}),
	});

export const VOICE_CONNECTION_QUALITY_TITLES: Readonly<Record<VoiceConnectionQualityLevel, MessageDescriptor>> =
	Object.freeze({
		4: msg({
			message: 'Excellent connection',
			comment: 'Headline of the voice connection details popout when audio arrives quickly and nothing is lost.',
		}),
		3: msg({
			message: 'Good connection',
			comment: 'Headline of the voice connection details popout when audio is a little slower than usual.',
		}),
		2: msg({
			message: 'Unstable connection',
			comment: 'Headline of the voice connection details popout when audio is late or some of it is lost.',
		}),
		1: VOICE_CONNECTION_POOR_DESCRIPTOR,
	});

export const MUTE_STREAM_AUDIO_DESCRIPTOR = msg({
	message: 'Mute stream audio',
	comment:
		'Button on your screen share row in the voice panel above the user area and in the voice connection details popout. Stops sending the sound of your share. Keep it short.',
});

export const UNMUTE_STREAM_AUDIO_DESCRIPTOR = msg({
	message: 'Unmute stream audio',
	comment:
		'Button on your screen share row in the voice panel above the user area and in the voice connection details popout. Sends the sound of your share again. Keep it short.',
});

export const STREAMING_ROW_TITLE_DESCRIPTOR = msg({
	message: 'Streaming',
	comment:
		'Title of the row that appears at the top of the voice panel above the user area while you share your screen. The shared window or screen is shown under it.',
	context: 'voice-connection-status',
});

export const STREAMING_ROW_SOURCE_AND_CAMERA_DESCRIPTOR = msg({
	message: '{sourceName} and camera',
	comment:
		'Shown under Streaming in the voice panel above the user area while you share your screen and your camera is on too. {sourceName} is the shared window title, or Your screen, or A window.',
});

export const STREAMING_ROW_YOUR_SCREEN_DESCRIPTOR = msg({
	message: 'Your screen',
	comment:
		'Shown under Streaming in the voice panel above the user area while you share a whole screen and its name is hidden.',
});

export const STREAMING_ROW_A_WINDOW_DESCRIPTOR = msg({
	message: 'A window',
	comment:
		'Shown under Streaming in the voice panel above the user area while you share one window and its title is hidden.',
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

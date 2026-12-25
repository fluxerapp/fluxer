// SPDX-License-Identifier: AGPL-3.0-or-later

import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import type {FluxerVoiceOwnStreamEndReason, FluxerVoiceStreamWatchEndReason} from '@fluxer/voice_client/livekit';
import {i18n, type MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const STREAM_NOT_SECURED_DESCRIPTOR = msg({
	message: "Couldn't secure this stream. Try watching again.",
	comment:
		'Shown when watching a screen share stops because its encryption could not be set up. A stream is a screen share someone in the call is sharing.',
});

const OWN_STREAM_CALL_FULL_DESCRIPTOR = msg({
	message: "Your screen share stopped because this call can't take more video right now. Try again in a few minutes.",
	comment:
		'Shown to the person sharing their screen when the voice service ends their screen share because the call has no room for more video. The call itself keeps going.',
});

const OWN_STREAM_NOT_SECURED_DESCRIPTOR = msg({
	message: "Your screen share stopped because it couldn't be encrypted. Try sharing again.",
	comment:
		'Shown to the person sharing their screen when their screen share ends because its end-to-end encryption could not be set up. The call itself keeps going.',
});

const OWN_STREAM_RESTART_FAILED_DESCRIPTOR = msg({
	message: "Your screen share stopped and couldn't restart. Try sharing again.",
	comment:
		'Shown to the person sharing their screen when their screen share ends because its encryption could not be started again after a problem. The call itself keeps going.',
});

function refusalDescriptor(reason: FluxerVoiceStreamWatchEndReason): MessageDescriptor | null {
	switch (reason) {
		case 'secure_failed':
			return STREAM_NOT_SECURED_DESCRIPTOR;
		case 'stream_ended':
			return null;
	}
}

function ownStreamEndDescriptor(reason: FluxerVoiceOwnStreamEndReason): MessageDescriptor | null {
	switch (reason) {
		case 'ingress_full':
			return OWN_STREAM_CALL_FULL_DESCRIPTOR;
		case 'secure_failed':
			return OWN_STREAM_NOT_SECURED_DESCRIPTOR;
		case 'restart_failed':
			return OWN_STREAM_RESTART_FAILED_DESCRIPTOR;
		case 'qos_limit':
			return null;
	}
}

export function showFluxerVoiceOwnStreamEnded(reason: FluxerVoiceOwnStreamEndReason): void {
	const descriptor = ownStreamEndDescriptor(reason);
	if (descriptor !== null) {
		ToastCommands.createToast({type: 'error', children: i18n._(descriptor)});
	}
}

export function showFluxerVoiceStreamWatchRefusal(reason: FluxerVoiceStreamWatchEndReason): void {
	const descriptor = refusalDescriptor(reason);
	if (descriptor !== null) {
		ToastCommands.createToast({type: 'error', children: i18n._(descriptor)});
	}
}

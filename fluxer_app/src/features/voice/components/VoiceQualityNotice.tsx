// SPDX-License-Identifier: AGPL-3.0-or-later

import {Nagbar} from '@app/features/app/components/layout/Nagbar';
import {NagbarContent} from '@app/features/app/components/layout/NagbarContent';
import {NAGBAR_TONES, NagbarToneKind} from '@app/features/app/components/layout/NagbarTones';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {
	activeFluxerVoiceQualityNotice,
	dismissActiveFluxerVoiceQualityNotice,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import type {FluxerVoiceQualityNotice} from '@fluxer/voice_client/livekit';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useEffect} from 'react';

const RESTORED_NOTICE_MS = 6000;

const ENTITLEMENT_DESCRIPTOR = msg({
	message: 'Your stream quality changed to match your plan.',
	comment:
		'Notice shown during a call when the voice service lowers the quality of your camera or screen share because of what your plan includes.',
});
const CHANNEL_DESCRIPTOR = msg({
	message: "Quality is limited by this channel's settings.",
	comment:
		'Notice shown during a call when the voice service lowers video or audio quality because of the settings of the voice channel you are in.',
});
const COMMUNITY_DESCRIPTOR = msg({
	message: "Quality is limited by this community's settings.",
	comment:
		'Notice shown during a call when the voice service lowers video or audio quality because of the settings of the community the call is in.',
});
const STAFF_DESCRIPTOR = msg({
	message: 'Quality for this call is limited by Fluxer staff.',
	comment: 'Notice shown during a call when Fluxer staff have limited the video or audio quality of the call.',
});
const NODE_BUSY_DESCRIPTOR = msg({
	message: "Fluxer's voice service is busy, so quality is lowered for now.",
	comment: 'Notice shown during a call when the voice server is under heavy load and lowers video quality for a while.',
});
const OVER_LIMIT_DESCRIPTOR = msg({
	message: 'Your video went over its quality limit and has been paused.',
	comment:
		'Notice shown to the person sharing video when the voice service paused or ended their camera or screen share because it kept sending more than it was allowed.',
});
const RESTORED_DESCRIPTOR = msg({
	message: 'Quality is back to normal.',
	comment: 'Notice shown during a call after an earlier quality limit was lifted.',
});

export function voiceQualityNoticeDescriptor(notice: FluxerVoiceQualityNotice): MessageDescriptor {
	switch (notice) {
		case 'entitlement':
			return ENTITLEMENT_DESCRIPTOR;
		case 'channel':
			return CHANNEL_DESCRIPTOR;
		case 'community':
			return COMMUNITY_DESCRIPTOR;
		case 'staff':
			return STAFF_DESCRIPTOR;
		case 'node_busy':
			return NODE_BUSY_DESCRIPTOR;
		case 'over_limit':
			return OVER_LIMIT_DESCRIPTOR;
		case 'restored':
			return RESTORED_DESCRIPTOR;
	}
}

export const VoiceQualityNotice = observer(() => {
	const {i18n} = useLingui();
	const notice = activeFluxerVoiceQualityNotice();
	const isMobile = MobileLayout.isMobileLayout();
	useEffect(() => {
		if (notice !== 'restored') return;
		const timer = setTimeout(dismissActiveFluxerVoiceQualityNotice, RESTORED_NOTICE_MS);
		return () => clearTimeout(timer);
	}, [notice]);
	if (notice === null) {
		return null;
	}
	const tone = NAGBAR_TONES[notice === 'restored' ? NagbarToneKind.VOICE : NagbarToneKind.ENCODER];
	return (
		<Nagbar
			isMobile={isMobile}
			backgroundColor={tone.backgroundColor}
			textColor={tone.textColor}
			dismissible
			onDismiss={dismissActiveFluxerVoiceQualityNotice}
			data-flx="voice.voice-quality-notice.nagbar"
		>
			<NagbarContent
				isMobile={isMobile}
				message={i18n._(voiceQualityNoticeDescriptor(notice))}
				onDismiss={dismissActiveFluxerVoiceQualityNotice}
				data-flx="voice.voice-quality-notice.content"
			/>
		</Nagbar>
	);
});

// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/channel/components/ChannelHeader.module.css';
import {VIDEO_CALL_DESCRIPTOR} from '@app/features/channel/components/channel_header/shared';
import {
	type CallButtonBlockState,
	CallButtonBlocks,
	useCallButtonBlock,
} from '@app/features/channel/components/channel_header_components/CallButtonBlock';
import {
	JOIN_VOICE_CALL_DESCRIPTOR,
	LEAVE_VOICE_CALL_DESCRIPTOR,
} from '@app/features/channel/components/channel_header_components/CallButtons';
import type {Channel} from '@app/features/channel/models/Channel';
import {isSystemDmChannel} from '@app/features/channel/utils/ChannelUtils';
import {TURN_OFF_CAMERA_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import type {User} from '@app/features/user/models/User';
import {accountGateReason, openAccountGateFlow} from '@app/features/user/utils/AccountGatePresentation';
import * as CallCommands from '@app/features/voice/commands/CallCommands';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import CallState from '@app/features/voice/state/CallState';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import * as CallUtils from '@app/features/voice/utils/CallUtils';
import {
	VOICE_CALL_DESCRIPTOR,
	VOICE_TURN_ON_CAMERA_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {PhoneIcon, VideoCameraIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

function canShowMobileCallButtons(channel: Channel, recipient: User | null | undefined): boolean {
	if (channel.isGroupDM()) return true;
	if (!channel.isDM()) return false;
	if (isSystemDmChannel(channel)) return false;
	return !(recipient?.bot || recipient?.system);
}

function isInCallFor(channelId: string): boolean {
	return VoiceRuntime.connected && VoiceRuntime.channelId === channelId;
}

async function startOrToggleMobileVoiceCall(
	i18n: I18n,
	channelId: string,
	callBlock: CallButtonBlockState,
	event: CallUtils.CallStartConfirmationEvent,
): Promise<void> {
	if (callBlock.block === CallButtonBlocks.ACCOUNT) {
		openAccountGateFlow(i18n, callBlock.gate);
		return;
	}
	if (isInCallFor(channelId)) {
		void CallCommands.leaveCall(channelId);
	} else if (CallState.hasActiveCall(channelId)) {
		CallCommands.joinCall(channelId, event.timeStamp);
	} else {
		await CallUtils.requestStartCall(i18n, channelId, CallUtils.getCallStartRequestOptions(event, {kind: 'voice'}));
	}
}

async function startOrToggleMobileVideoCall(
	i18n: I18n,
	channelId: string,
	callBlock: CallButtonBlockState,
	event: CallUtils.CallStartConfirmationEvent,
): Promise<void> {
	if (callBlock.block === CallButtonBlocks.ACCOUNT) {
		openAccountGateFlow(i18n, callBlock.gate);
		return;
	}
	if (isInCallFor(channelId)) {
		await VoiceRuntime.engine?.setCameraEnabled(!LocalVoiceState.getSelfVideo(), {
			deviceId: VoiceSettings.getVideoDeviceId(),
		});
	} else if (CallState.hasActiveCall(channelId)) {
		CallCommands.joinCall(channelId, event.timeStamp);
	} else {
		await CallUtils.requestStartCall(i18n, channelId, CallUtils.getCallStartRequestOptions(event, {kind: 'video'}));
	}
}

async function startOrLeaveMobileLiveKitCall(
	i18n: I18n,
	channelId: string,
	kind: 'voice' | 'video',
	event: CallUtils.CallStartConfirmationEvent,
): Promise<void> {
	if (isInCallFor(channelId)) {
		void CallCommands.leaveCall(channelId);
	} else if (CallState.hasActiveCall(channelId)) {
		CallCommands.joinCall(channelId);
	} else {
		await CallUtils.requestStartCall(i18n, channelId, CallUtils.getCallStartRequestOptions(event, {kind}));
	}
}

const LiveKitMobileCallButtons = observer(function LiveKitMobileCallButtons({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	if (!channel.isDM() && !channel.isGroupDM()) return null;
	return (
		<>
			<FocusRing offset={-2} data-flx="channel.channel-header.focus-ring--8">
				<button
					type="button"
					className={styles.iconButtonMobile}
					aria-label={i18n._(VOICE_CALL_DESCRIPTOR)}
					onClick={(event) => void startOrLeaveMobileLiveKitCall(i18n, channel.id, 'voice', event)}
					data-flx="channel.channel-header.icon-button-mobile.mobile-voice-call"
				>
					<PhoneIcon className={styles.buttonIconMobile} data-flx="channel.channel-header.button-icon-mobile--2" />
				</button>
			</FocusRing>
			<FocusRing offset={-2} data-flx="channel.channel-header.focus-ring--9">
				<button
					type="button"
					className={styles.iconButtonMobile}
					aria-label={i18n._(VIDEO_CALL_DESCRIPTOR)}
					onClick={(event) => void startOrLeaveMobileLiveKitCall(i18n, channel.id, 'video', event)}
					data-flx="channel.channel-header.icon-button-mobile.mobile-video-call"
				>
					<VideoCameraIcon
						className={styles.buttonIconMobile}
						data-flx="channel.channel-header.button-icon-mobile--3"
					/>
				</button>
			</FocusRing>
		</>
	);
});

const FluxerVoiceMobileCallButtons = observer(function FluxerVoiceMobileCallButtons({
	channel,
	recipient,
}: {
	channel: Channel;
	recipient: User | null | undefined;
}) {
	const {i18n} = useLingui();
	const callBlock = useCallButtonBlock(channel);
	if (!canShowMobileCallButtons(channel, recipient)) return null;
	const isInCall = isInCallFor(channel.id);
	const hasActiveCall = CallState.hasActiveCall(channel.id);
	const accountGateLabel =
		callBlock.block === CallButtonBlocks.ACCOUNT ? accountGateReason(i18n, callBlock.gate) : null;
	const selfVideo = isInCall && LocalVoiceState.getSelfVideo();
	let voiceLabel = accountGateLabel ?? i18n._(VOICE_CALL_DESCRIPTOR);
	if (isInCall) voiceLabel = i18n._(LEAVE_VOICE_CALL_DESCRIPTOR);
	else if (hasActiveCall) voiceLabel = i18n._(JOIN_VOICE_CALL_DESCRIPTOR);
	let videoLabel = accountGateLabel ?? i18n._(VIDEO_CALL_DESCRIPTOR);
	if (isInCall) videoLabel = selfVideo ? i18n._(TURN_OFF_CAMERA_DESCRIPTOR) : i18n._(VOICE_TURN_ON_CAMERA_DESCRIPTOR);
	return (
		<>
			<FocusRing offset={-2} data-flx="channel.channel-header.focus-ring--8">
				<button
					type="button"
					className={styles.iconButtonMobile}
					aria-label={voiceLabel}
					onClick={(event) => void startOrToggleMobileVoiceCall(i18n, channel.id, callBlock, event)}
					data-flx="channel.channel-header.icon-button-mobile.mobile-voice-call"
				>
					<PhoneIcon className={styles.buttonIconMobile} data-flx="channel.channel-header.button-icon-mobile--2" />
				</button>
			</FocusRing>
			<FocusRing offset={-2} data-flx="channel.channel-header.focus-ring--9">
				<button
					type="button"
					className={styles.iconButtonMobile}
					aria-label={videoLabel}
					aria-pressed={isInCall ? selfVideo : undefined}
					onClick={(event) => void startOrToggleMobileVideoCall(i18n, channel.id, callBlock, event)}
					data-flx="channel.channel-header.icon-button-mobile.mobile-video-call"
				>
					<VideoCameraIcon
						className={styles.buttonIconMobile}
						weight={selfVideo ? 'fill' : undefined}
						data-flx="channel.channel-header.button-icon-mobile--3"
					/>
				</button>
			</FocusRing>
		</>
	);
});

export const MobileCallButtons = observer(function MobileCallButtons({
	channel,
	recipient,
}: {
	channel: Channel;
	recipient: User | null | undefined;
}) {
	if (!isFluxerVoiceSwitchOn())
		return (
			<LiveKitMobileCallButtons
				channel={channel}
				data-flx="channel.channel-header-components.mobile-call-buttons.live-kit-mobile-call-buttons"
			/>
		);
	return (
		<FluxerVoiceMobileCallButtons
			channel={channel}
			recipient={recipient}
			data-flx="channel.channel-header-components.mobile-call-buttons.fluxer-voice-mobile-call-buttons"
		/>
	);
});

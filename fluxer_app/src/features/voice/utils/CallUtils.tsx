// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {showDmActionErrorModal} from '@app/features/app/components/alerts/DmActionErrorModal';
import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import * as PrivateChannelCommands from '@app/features/channel/commands/PrivateChannelCommands';
import Channels from '@app/features/channel/state/Channels';
import {isSystemDmChannel} from '@app/features/channel/utils/ChannelUtils';
import {
	START_VIDEO_CALL_DESCRIPTOR,
	START_VOICE_CALL_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import * as CallCommands from '@app/features/voice/commands/CallCommands';
import {CallNotRingableModal} from '@app/features/voice/components/alerts/CallNotRingableModal';
import {VoiceP2pConsentModal} from '@app/features/voice/components/alerts/VoiceP2pConsentModal';
import VoiceP2pConsent from '@app/features/voice/state/VoiceP2pConsent';
import VoiceP2pRollout from '@app/features/voice/state/VoiceP2pRollout';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const ARE_YOU_SURE_YOU_WANT_TO_START_A_DESCRIPTOR = msg({
	message: 'Start a video call?',
	comment: 'Confirm dialog body before starting a 1:1 video call.',
});
const ARE_YOU_SURE_YOU_WANT_TO_START_A_2_DESCRIPTOR = msg({
	message: 'Start a voice call?',
	comment: 'Confirm dialog body before starting a 1:1 voice call.',
});
const HOLD_SHIFT_TO_CALL_WITHOUT_RINGING_DESCRIPTOR = msg({
	message: 'Hold Shift when you click to skip this and call without ringing.',
	comment:
		'Second line of the confirm dialog before starting a DM call. Holding Shift while clicking the call button skips this dialog and starts the call without ringing the other people.',
});
const CALL_STARTED_WITHOUT_RINGING_DESCRIPTOR = msg({
	message: 'Call started without ringing',
	comment:
		'Toast after the user Shift-clicked a DM call button. The call started but nobody was rung. The others can still join it from the DM.',
});
const logger = new Logger('CallUtils');

export interface CallStartConfirmationOptions {
	silent?: boolean;
	kind?: 'voice' | 'video';
	showSilentCallTip?: boolean;
	inputTimeStamp?: number;
}

export interface CallStartConfirmationEvent {
	shiftKey?: boolean;
	timeStamp?: number;
}

export function getCallStartRequestOptions(
	event?: CallStartConfirmationEvent | null,
	options: Pick<CallStartConfirmationOptions, 'kind'> = {},
): CallStartConfirmationOptions {
	return {
		...options,
		silent: Boolean(event?.shiftKey),
		showSilentCallTip: true,
		inputTimeStamp: event?.timeStamp,
	};
}

async function checkAndStartCall(
	i18n: I18n,
	channelId: string,
	silent: boolean,
	inputTimeStamp?: number,
): Promise<boolean> {
	try {
		const {ringable} = await CallCommands.checkCallEligibility(channelId);
		if (!ringable) {
			ModalCommands.push(
				modal(() => <CallNotRingableModal data-flx="voice.call-utils.check-and-start-call.call-not-ringable-modal" />),
			);
			return false;
		}
		CallCommands.startCall(channelId, {silent, inputTimeStamp});
		if (silent) {
			ToastCommands.createToast({type: 'info', children: i18n._(CALL_STARTED_WITHOUT_RINGING_DESCRIPTOR)});
		}
		return true;
	} catch (error) {
		logger.error('Failed to check call eligibility:', error);
		return false;
	}
}

function canOfferP2pCall(channelId: string): boolean {
	if (!VoiceP2pRollout.enabled) return false;
	const channel = Channels.getChannel(channelId);
	return channel != null && channel.recipientIds.length + 1 <= VoiceP2pRollout.maxParticipants;
}

export async function requestStartCall(
	i18n: I18n,
	channelId: string,
	options: CallStartConfirmationOptions = {},
): Promise<void> {
	const channel = Channels.getChannel(channelId);
	if (channel && isSystemDmChannel(channel)) return;
	const {silent = false, kind = 'voice', showSilentCallTip = false, inputTimeStamp} = options;
	if (!silent && canOfferP2pCall(channelId)) {
		ModalCommands.push(
			modal(() => (
				<VoiceP2pConsentModal
					intent="start"
					allowStandard
					onP2p={async () => {
						VoiceP2pConsent.agree(channelId);
						if (!(await checkAndStartCall(i18n, channelId, false))) VoiceP2pConsent.revoke(channelId);
					}}
					onStandard={() => {
						VoiceP2pConsent.revoke(channelId);
						void checkAndStartCall(i18n, channelId, false);
					}}
					onCancel={() => {}}
					data-flx="voice.call-utils.request-start-call.voice-p2p-consent-modal"
				/>
			)),
		);
		return;
	}
	VoiceP2pConsent.revoke(channelId);
	if (silent || !Accessibility.confirmBeforeStartingCalls) {
		await checkAndStartCall(i18n, channelId, silent, inputTimeStamp);
		return;
	}
	const isVideoCall = kind === 'video';
	const getTitle = () => (isVideoCall ? i18n._(START_VIDEO_CALL_DESCRIPTOR) : i18n._(START_VOICE_CALL_DESCRIPTOR));
	const question = isVideoCall
		? i18n._(ARE_YOU_SURE_YOU_WANT_TO_START_A_DESCRIPTOR)
		: i18n._(ARE_YOU_SURE_YOU_WANT_TO_START_A_2_DESCRIPTOR);
	ModalCommands.push(
		modal(() => (
			<ConfirmModal
				title={getTitle()}
				description={
					showSilentCallTip ? (
						<>
							<p data-flx="voice.call-utils.request-start-call.question">{question}</p>
							<p data-flx="voice.call-utils.request-start-call.silent-call-tip">
								{i18n._(HOLD_SHIFT_TO_CALL_WITHOUT_RINGING_DESCRIPTOR)}
							</p>
						</>
					) : (
						question
					)
				}
				primaryText={getTitle()}
				primaryVariant="primary"
				onPrimary={async () => {
					await checkAndStartCall(i18n, channelId, false);
				}}
				data-flx="voice.call-utils.request-start-call.confirm-modal"
			/>
		)),
	);
}

export async function startCallWithUser(
	i18n: I18n,
	userId: string,
	options: CallStartConfirmationOptions = {},
): Promise<void> {
	try {
		const channelId = await PrivateChannelCommands.ensureDMChannel(userId);
		await requestStartCall(i18n, channelId, options);
	} catch (error) {
		logger.error('Failed to start call:', error);
		showDmActionErrorModal(error);
	}
}

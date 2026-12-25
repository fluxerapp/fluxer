// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {showGenericErrorModal} from '@app/features/app/components/alerts/GenericErrorModalCommands';
import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import Authentication from '@app/features/auth/state/Authentication';
import {ChannelAccessGateModal} from '@app/features/channel/components/modals/ChannelAccessGateModal';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import GuildMatureContentAgree, {MatureContentGateReason} from '@app/features/guild/state/GuildMatureContentAgree';
import Guilds from '@app/features/guild/state/Guilds';
import {SOMETHING_WENT_WRONG_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import GuildMembers from '@app/features/member/state/GuildMembers';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import Users from '@app/features/user/state/Users';
import {openAccountGateFlow} from '@app/features/user/utils/AccountGatePresentation';
import {canPerform} from '@app/features/user/utils/AccountGates';
import {confirmLeavingStageFor} from '@app/features/voice/commands/VoiceLeaveCommands';
import {VoiceChannelFullModal} from '@app/features/voice/components/alerts/VoiceChannelFullModal';
import {VoiceConnectionConfirmModal} from '@app/features/voice/components/alerts/VoiceConnectionConfirmModal';
import {VoiceP2pConsentModal} from '@app/features/voice/components/alerts/VoiceP2pConsentModal';
import {
	VOICE_CHANNEL_NO_LONGER_AVAILABLE_DESCRIPTOR,
	YOU_CAN_T_JOIN_WHILE_YOU_RE_ON_DESCRIPTOR,
} from '@app/features/voice/engine/media_engine_facade/shared';
import type {NormalizedVoiceState} from '@app/features/voice/engine/VoiceGatewayStateMachine';
import {isChannelP2p} from '@app/features/voice/state/ChannelP2pStatus';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import VoiceP2pConsent from '@app/features/voice/state/VoiceP2pConsent';
import VoiceP2pRollout from '@app/features/voice/state/VoiceP2pRollout';
import VoicePrompts from '@app/features/voice/state/VoicePrompts';
import {JOIN_STAGE_DESCRIPTOR} from '@app/features/voice/utils/StageMessageDescriptors';
import {voiceJoinOtherStates} from '@app/features/voice/utils/VoiceJoinOtherStates';
import {canJoinPastUserLimit} from '@app/features/voice/utils/VoiceUserLimit';
import {type TierGatedAction, TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {ME} from '@fluxer/constants/src/AppConstants';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {
	VOICE_CHANNEL_CAMERA_USER_LIMIT,
	VOICE_CHANNEL_CONNECTION_LIMIT_DEFAULT,
} from '@fluxer/constants/src/LimitConstants';
import {isVoiceChannelFullForJoin} from '@fluxer/voice_client/support';
import {i18n, type MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const JOIN_VOICE_CHANNEL_DESCRIPTOR = msg({
	message: 'Join voice channel',
	comment: 'Confirm dialog title shown before joining a voice channel from a context where confirmation is required.',
});
const ARE_YOU_SURE_YOU_WANT_TO_JOIN_THIS_DESCRIPTOR = msg({
	message: 'Join this voice channel?',
	comment: 'Confirm dialog body shown before joining a voice channel from a context where confirmation is required.',
});
const JOIN_THIS_STAGE_DESCRIPTOR = msg({
	message: 'Join this stage as a listener?',
	comment: 'Confirm dialog body shown before joining a stage channel from a context where confirmation is required.',
});

export type VoiceJoinPreflightStep =
	| 'leaveStage'
	| 'confirm'
	| 'p2pConsent'
	| 'multipleConnections'
	| 'switchedDevices';

export interface VoiceJoinPreflightVoiceStates {
	inChannel(guildId: string, channelId: string): Readonly<Record<string, NormalizedVoiceState>>;
	readonly connectionId: string | null;
}

export interface VoiceJoinPreflightRequest {
	readonly guildId: string | null;
	readonly channelId: string;
	readonly skipChannelGate: boolean;
	readonly confirm: boolean;
	readonly confirmStageLeave: boolean;
	readonly answered: ReadonlySet<VoiceJoinPreflightStep>;
	readonly ownStaleConnectionIds: ReadonlyArray<string>;
	readonly voiceStates: VoiceJoinPreflightVoiceStates;
	readonly onAnswered: (answered: ReadonlySet<VoiceJoinPreflightStep>, acceptedAt: number) => void;
	readonly onCancelled: () => void;
}

export type VoiceJoinPreflightDecision =
	| {readonly type: 'proceed'; readonly guildId: string | null}
	| {readonly type: 'prompted'}
	| {readonly type: 'refused'; readonly unavailableChannelId: string | null};

function voiceGateAction(channelType: number | undefined): TierGatedAction {
	if (channelType === ChannelTypes.DM) return TierGatedActions.CALL;
	if (channelType === ChannelTypes.GROUP_DM) return TierGatedActions.GROUP_CALL;
	return TierGatedActions.VOICE;
}

export function resolveVoiceJoinChannel(guildId: string | null, channelId: string): Channel | null {
	const channel = Channels.getChannel(channelId) ?? null;
	if (!channel) return null;
	if (channel.type === ChannelTypes.GUILD_VOICE || channel.type === ChannelTypes.GUILD_STAGE_VOICE) {
		if (guildId && channel.guildId !== guildId) return null;
		return channel;
	}
	if (guildId) return null;
	if (channel.type === ChannelTypes.DM || channel.type === ChannelTypes.GROUP_DM) return channel;
	return null;
}

function showPreflightError(message: MessageDescriptor, dataFlx: string): void {
	showGenericErrorModal({
		title: () => i18n._(SOMETHING_WENT_WRONG_DESCRIPTOR),
		message: () => i18n._(message),
		dataFlx,
	});
}

export function showVoiceAgeRestrictedNotice(guildId: string | null, channelId: string): void {
	ModalCommands.pushWithKey(
		modal(() => (
			<ChannelAccessGateModal
				channel={Channels.getChannel(channelId) ?? null}
				channelId={channelId}
				guildId={guildId}
				reason={MatureContentGateReason.MATURE_CONTENT_CHECK_REQUIRED}
				data-flx="voice.engine.voice-join-preflight.age-restricted-gate-modal"
			/>
		)),
		`voice-age-restricted:${channelId}`,
	);
}

export function showVoiceChannelFullModal(): void {
	ModalCommands.push(
		modal(() => (
			<VoiceChannelFullModal data-flx="voice.engine.voice-join-preflight.show-voice-channel-full-modal.voice-channel-full-modal" />
		)),
	);
}

function otherStates(
	voiceStates: VoiceJoinPreflightVoiceStates,
	guildId: string | null,
	channelId: string,
	ownStaleConnectionIds: ReadonlyArray<string>,
	switchedUserId: string | null = null,
): Array<NormalizedVoiceState> {
	return voiceJoinOtherStates(voiceStates.inChannel(guildId ?? ME, channelId), {
		localConnectionId: voiceStates.connectionId,
		ownStaleConnectionIds,
		switchedUserId,
	});
}

function isEmptyPinnedP2pChannel(
	voiceStates: VoiceJoinPreflightVoiceStates,
	guildId: string | null,
	channelId: string,
): boolean {
	return (
		VoiceP2pRollout.enabled &&
		guildId !== null &&
		Channels.getChannel(channelId)?.rtcP2p === true &&
		otherStates(voiceStates, guildId, channelId, []).length === 0
	);
}

export function p2pConsentIntent(
	voiceStates: VoiceJoinPreflightVoiceStates,
	guildId: string | null,
	channelId: string,
): 'start' | 'join' {
	return isEmptyPinnedP2pChannel(voiceStates, guildId, channelId) ? 'start' : 'join';
}

export function requestP2pConsent(
	channelId: string,
	intent: 'start' | 'join',
	onAgree: () => void,
	onCancel: () => void,
): boolean {
	if (VoiceP2pConsent.isAgreed(channelId)) return true;
	if (VoicePrompts.getSkipP2pJoinConfirm()) {
		VoiceP2pConsent.agree(channelId);
		return true;
	}
	ModalCommands.push(
		modal(() => (
			<VoiceP2pConsentModal
				intent={intent}
				allowStandard={false}
				onP2p={() => {
					VoiceP2pConsent.agree(channelId);
					onAgree();
				}}
				onCancel={onCancel}
				data-flx="voice.engine.voice-join-preflight.request-p2p-consent.voice-p2p-consent-modal"
			/>
		)),
	);
	return false;
}

function resolveVoiceConnectionLimit(guildId: string | null, channelId: string): number {
	if (!guildId) return VOICE_CHANNEL_CONNECTION_LIMIT_DEFAULT;
	return Channels.getChannel(channelId)?.voiceConnectionLimit ?? VOICE_CHANNEL_CONNECTION_LIMIT_DEFAULT;
}

function sendOwnDeviceDisconnect(guildId: string | null, connectionId: string): void {
	GatewaySessions.foregroundConnection.socket?.updateVoiceStateExplicit({
		guild_id: guildId,
		channel_id: null,
		self_mute: true,
		self_deaf: true,
		self_video: false,
		self_stream: false,
		viewer_stream_keys: [],
		connection_id: connectionId,
	});
}

function promptMultipleConnections(
	request: VoiceJoinPreflightRequest,
	guildId: string | null,
	ownOtherStates: ReadonlyArray<NormalizedVoiceState>,
	answer: () => void,
	answerSwitched: () => void,
): void {
	const connectionLimit = resolveVoiceConnectionLimit(guildId, request.channelId);
	ModalCommands.push(
		modal(() => (
			<VoiceConnectionConfirmModal
				guildId={guildId}
				channelId={request.channelId}
				allowJustJoin={ownOtherStates.length < connectionLimit}
				connectionLimit={connectionLimit}
				existingConnectionsCount={ownOtherStates.length}
				onSwitchDevice={async () => {
					for (const voiceState of ownOtherStates) {
						if (voiceState.connection_id) sendOwnDeviceDisconnect(guildId, voiceState.connection_id);
					}
					answerSwitched();
				}}
				onJustJoin={answer}
				onCancel={request.onCancelled}
				data-flx="voice.engine.voice-join-preflight.check-multiple-connections.voice-connection-confirm-modal"
			/>
		)),
	);
}

function isFullWithoutFluxerVoice(
	request: VoiceJoinPreflightRequest,
	guildId: string | null,
	voiceChannel: Channel,
	p2p: boolean,
): boolean {
	const limits: Array<number> = [];
	const userLimit = guildId ? voiceChannel.userLimit : undefined;
	if (userLimit && userLimit > 0) limits.push(userLimit);
	if (p2p) limits.push(VoiceP2pRollout.maxParticipants);
	if (limits.length === 0) return false;
	const currentUserId = Users.getCurrentUser()?.id;
	let count = 0;
	for (const voiceState of Object.values(request.voiceStates.inChannel(guildId ?? ME, request.channelId))) {
		if (voiceState.connection_id === request.voiceStates.connectionId) continue;
		if (guildId === null && voiceState.user_id === currentUserId) continue;
		count += 1;
	}
	return count >= Math.min(...limits);
}

export function confirmJoinWithoutFluxerVoice(channelId: string, join: () => void): void {
	const isStage = Channels.getChannel(channelId)?.isStage() === true;
	const joinLabel = i18n._(isStage ? JOIN_STAGE_DESCRIPTOR : JOIN_VOICE_CHANNEL_DESCRIPTOR);
	ModalCommands.push(
		modal(() => (
			<ConfirmModal
				title={joinLabel}
				description={i18n._(isStage ? JOIN_THIS_STAGE_DESCRIPTOR : ARE_YOU_SURE_YOU_WANT_TO_JOIN_THIS_DESCRIPTOR)}
				primaryText={joinLabel}
				primaryVariant="primary"
				onPrimary={() => {
					setTimeout(join, 0);
				}}
				data-flx="voice.use-pending-voice-connection.start-connection.confirm-modal"
			/>
		)),
	);
}

function promptConfirm(request: VoiceJoinPreflightRequest, answer: () => void): void {
	const isStage = Channels.getChannel(request.channelId)?.isStage() === true;
	const joinLabel = i18n._(isStage ? JOIN_STAGE_DESCRIPTOR : JOIN_VOICE_CHANNEL_DESCRIPTOR);
	ModalCommands.push(
		modal(() => (
			<ConfirmModal
				title={joinLabel}
				description={i18n._(isStage ? JOIN_THIS_STAGE_DESCRIPTOR : ARE_YOU_SURE_YOU_WANT_TO_JOIN_THIS_DESCRIPTOR)}
				primaryText={joinLabel}
				primaryVariant="primary"
				onPrimary={answer}
				onSecondary={request.onCancelled}
				data-flx="voice.engine.voice-join-preflight.confirm-modal"
			/>
		)),
	);
}

export function runVoiceJoinPreflight(request: VoiceJoinPreflightRequest): VoiceJoinPreflightDecision {
	const {channelId, answered, voiceStates} = request;
	const voiceChannel = resolveVoiceJoinChannel(request.guildId, channelId);
	if (voiceChannel === null) {
		showPreflightError(
			VOICE_CHANNEL_NO_LONGER_AVAILABLE_DESCRIPTOR,
			'voice.engine.voice-join-preflight.channel-unavailable-error-modal',
		);
		return {type: 'refused', unavailableChannelId: channelId};
	}
	const guildId = request.guildId ?? voiceChannel.guildId ?? null;
	const currentUserId = Authentication.currentUserId;
	const guild = guildId ? Guilds.getGuild(guildId) : null;
	if (guildId && currentUserId && GuildMembers.getMember(guildId, currentUserId)?.isTimedOut()) {
		showPreflightError(
			YOU_CAN_T_JOIN_WHILE_YOU_RE_ON_DESCRIPTOR,
			'voice.engine.voice-join-preflight.timed-out-error-modal',
		);
		return {type: 'refused', unavailableChannelId: null};
	}
	const voiceGate = canPerform(Users.getCurrentUser(), voiceGateAction(voiceChannel.type), {
		isGuildOwner: guild?.isOwner(currentUserId) ?? false,
	});
	if (!voiceGate.allowed) {
		openAccountGateFlow(i18n, {action: voiceGate.action, need: voiceGate.need});
		return {type: 'refused', unavailableChannelId: null};
	}
	if (!GatewaySessions.foregroundConnection.socket) return {type: 'refused', unavailableChannelId: null};
	const gateReason = GuildMatureContentAgree.getGateReason({channelId, guildId});
	if (gateReason === MatureContentGateReason.MATURE_CONTENT_CHECK_REQUIRED && request.skipChannelGate) {
		showVoiceAgeRestrictedNotice(guildId, channelId);
		return {type: 'refused', unavailableChannelId: null};
	}
	if (
		gateReason === MatureContentGateReason.MATURE_CONTENT_CHECK_REQUIRED ||
		(!request.skipChannelGate && gateReason !== MatureContentGateReason.NONE)
	) {
		NavigationCommands.selectChannel(guildId ?? undefined, channelId);
		return {type: 'refused', unavailableChannelId: null};
	}
	const others = otherStates(
		voiceStates,
		guildId,
		channelId,
		request.ownStaleConnectionIds,
		answered.has('switchedDevices') ? currentUserId : null,
	);
	const p2p = isChannelP2p(guildId, channelId);
	if (!isFluxerVoiceSwitchOn()) {
		if (!answered.has('multipleConnections') && isFullWithoutFluxerVoice(request, guildId, voiceChannel, p2p)) {
			showVoiceChannelFullModal();
			return {type: 'refused', unavailableChannelId: null};
		}
	} else if (
		isVoiceChannelFullForJoin({
			userLimit: guildId && !canJoinPastUserLimit(voiceChannel) ? (voiceChannel.userLimit ?? 0) : 0,
			p2pLimit: p2p ? VoiceP2pRollout.maxParticipants : null,
			cameraUserLimit: VOICE_CHANNEL_CAMERA_USER_LIMIT,
			currentUserId: Users.getCurrentUser()?.id ?? null,
			isDirectCall: guildId === null,
			isStage: voiceChannel.isStage(),
			others,
		})
	) {
		showVoiceChannelFullModal();
		return {type: 'refused', unavailableChannelId: null};
	}
	const answer =
		(...steps: Array<VoiceJoinPreflightStep>) =>
		() => {
			const next = new Set([...answered, ...steps]);
			const acceptedAt = performance.now();
			setTimeout(() => request.onAnswered(next, acceptedAt), 0);
		};
	if (!answered.has('p2pConsent') && (p2p || isEmptyPinnedP2pChannel(voiceStates, guildId, channelId))) {
		const intent = p2pConsentIntent(voiceStates, guildId, channelId);
		if (!requestP2pConsent(channelId, intent, answer('p2pConsent'), request.onCancelled)) {
			return {type: 'prompted'};
		}
	}
	if (!answered.has('multipleConnections') && currentUserId !== null) {
		const ownOtherStates = others.filter((voiceState) => voiceState.user_id === currentUserId);
		if (ownOtherStates.length > 0) {
			promptMultipleConnections(
				request,
				guildId,
				ownOtherStates,
				answer('multipleConnections'),
				answer('multipleConnections', 'switchedDevices'),
			);
			return {type: 'prompted'};
		}
	}
	if (request.confirm && guildId !== null && answered.size === 0 && Accessibility.confirmBeforeJoiningVoiceChannels) {
		promptConfirm(request, answer('confirm'));
		return {type: 'prompted'};
	}
	if (
		request.confirmStageLeave &&
		!answered.has('leaveStage') &&
		!confirmLeavingStageFor(channelId, answer('leaveStage'), request.onCancelled)
	) {
		return {type: 'prompted'};
	}
	return {type: 'proceed', guildId};
}

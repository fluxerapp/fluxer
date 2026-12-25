// SPDX-License-Identifier: AGPL-3.0-or-later

import Authentication from '@app/features/auth/state/Authentication';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import ModalState from '@app/features/ui/state/Modal';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import {
	LAST_STAGE_MODERATOR_LEAVE_MODAL_KEY,
	LastModeratorLeaveConfirm,
} from '@app/features/voice/components/stage/StageTopicModal';
import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import FluxerVoiceRollout from '@app/features/voice/state/FluxerVoiceRollout';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import StageChannels from '@app/features/voice/state/StageChannels';
import {canModerateStage, isStageSpeakerState} from '@app/features/voice/utils/StageUtils';
import {isStageModerator} from '@fluxer/constants/src/StageConstants';

const logger = new Logger('VoiceLeaveCommands');
let releaseConfirmWatch: (() => void) | null = null;

interface LeaveVoiceChannelOptions {
	revealWindow?: boolean;
	afterLeave?: () => void;
	fromLeaveButton?: boolean;
}

function isLastStageModeratorOnStage(channel: Channel, userId: string): boolean {
	if (!StageChannels.isLive(channel.id) || !canModerateStage(channel)) return false;
	const record = channel.toJSON();
	let self = false;
	for (const voiceState of Object.values(VoiceRuntime.getAllVoiceStatesInChannel(channel.guildId ?? '', channel.id))) {
		if (!voiceState.user_id || !isStageSpeakerState(voiceState)) continue;
		if (voiceState.user_id === userId) {
			self = true;
			continue;
		}
		if (isStageModerator(PermissionUtils.computePermissions(voiceState.user_id, record))) return false;
	}
	return self;
}

function connectedStageChannel(): Channel | null {
	const channelId = VoiceRuntime.channelId;
	if (channelId === null) return null;
	const channel = Channels.getChannel(channelId);
	return channel?.isStage() ? channel : null;
}

interface LastModeratorLeave {
	readonly channel: Channel;
	readonly userId: string;
	readonly leave: (onStage: boolean) => Promise<void> | void;
	readonly dismiss: () => void;
}

function watchConfirm(channelId: string, dismiss: () => void) {
	releaseConfirmWatch?.();
	let onChannel = true;
	let answering = false;
	const dismissUnanswered = () => {
		if (!answering) dismiss();
	};
	const disposers = [
		safeReaction(
			() => VoiceRuntime.channelId === channelId,
			(stillOnChannel) => {
				if (stillOnChannel) return;
				onChannel = false;
				release();
				ModalCommands.popWithKey(LAST_STAGE_MODERATOR_LEAVE_MODAL_KEY);
			},
		),
		safeReaction(
			() => ModalState.hasModal(LAST_STAGE_MODERATOR_LEAVE_MODAL_KEY),
			(open) => {
				if (!open) release();
			},
		),
	];
	function release(): void {
		for (const dispose of disposers) dispose();
		if (releaseConfirmWatch === release) releaseConfirmWatch = null;
		dismissUnanswered();
	}
	releaseConfirmWatch = release;
	return {
		onStage: () => onChannel && VoiceRuntime.channelId === channelId,
		answering: (value: boolean) => {
			answering = value;
			if (!value && releaseConfirmWatch !== release) dismissUnanswered();
		},
	};
}

function confirmLastModeratorLeave({channel, userId, leave, dismiss}: LastModeratorLeave): void {
	const watch = watchConfirm(channel.id, dismiss);
	const leaveStage = async () => {
		watch.answering(true);
		const onStage = watch.onStage();
		ModalCommands.popWithKey(LAST_STAGE_MODERATOR_LEAVE_MODAL_KEY);
		await leave(onStage);
	};
	const endStageAndLeave = async () => {
		watch.answering(true);
		const current = connectedStageChannel();
		try {
			if (watch.onStage() && current !== null && isLastStageModeratorOnStage(current, userId)) {
				await StageCommands.endStage(channel.id, {disconnectAll: true});
			}
		} catch (error) {
			watch.answering(false);
			throw error;
		}
		await leaveStage();
	};
	ModalCommands.pushWithKey(
		modal(() => (
			<LastModeratorLeaveConfirm
				leave={leaveStage}
				endStageAndLeave={endStageAndLeave}
				data-flx="voice.commands.voice-leave-commands.last-moderator-leave-confirm"
			/>
		)),
		LAST_STAGE_MODERATOR_LEAVE_MODAL_KEY,
	);
}

function lastModeratedStage(): {channel: Channel; userId: string} | null {
	const channel = connectedStageChannel();
	const userId = Authentication.currentUserId;
	if (channel === null || !userId || !isLastStageModeratorOnStage(channel, userId)) return null;
	return {channel, userId};
}

function confirmLastModeratorLeaveWithoutFluxerVoice(channel: Channel, leave: () => Promise<void>): void {
	ModalCommands.push(
		modal(() => (
			<LastModeratorLeaveConfirm
				leave={async () => {
					ModalCommands.pop();
					await leave();
				}}
				endStageAndLeave={async () => {
					await StageCommands.endStage(channel.id, {disconnectAll: canModerateStage(channel)});
					ModalCommands.pop();
					await leave();
				}}
				data-flx="voice.stage.stage-topic-modal.open-last-moderator-leave-confirm.confirm"
			/>
		)),
	);
}

export function confirmLeavingStageFor(targetChannelId: string, proceed: () => void, cancel: () => void): boolean {
	if (!isFluxerVoiceSwitchOn() || !FluxerVoiceRollout.enabled) return true;
	const stage = lastModeratedStage();
	if (stage === null || stage.channel.id === targetChannelId) return true;
	let settled = false;
	const settle = (outcome: () => void) => {
		if (settled) return;
		settled = true;
		outcome();
	};
	confirmLastModeratorLeave({
		...stage,
		leave: (onStage) => settle(onStage || VoiceRuntime.channelId === null ? proceed : cancel),
		dismiss: () => settle(cancel),
	});
	return false;
}

export function disconnectVoiceWithoutFluxerVoice(): Promise<void> {
	return VoiceRuntime.engine?.disconnectFromVoiceChannel('user') ?? Promise.resolve();
}

export function leaveVoiceChannelAsUser({
	revealWindow = false,
	afterLeave,
	fromLeaveButton = false,
}: LeaveVoiceChannelOptions = {}): void {
	if (VoiceRuntime.engine === null && VoiceRuntime.callSlot.phase === 'idle') return;
	const leave = async () => {
		try {
			await VoiceRuntime.leaveVoiceChannel();
		} catch (error) {
			logger.error('Failed to leave the voice channel', error);
			return;
		}
		afterLeave?.();
	};
	const fluxerVoice = isFluxerVoiceSwitchOn() && FluxerVoiceRollout.enabled;
	const stage = fluxerVoice || fromLeaveButton ? lastModeratedStage() : null;
	if (stage === null) {
		void leave();
		return;
	}
	if (!fluxerVoice) {
		confirmLastModeratorLeaveWithoutFluxerVoice(stage.channel, leave);
		return;
	}
	if (revealWindow && isFluxerVoiceCaptureActive()) getElectronAPI()?.windowShow?.();
	confirmLastModeratorLeave({
		...stage,
		leave: async (onStage) => {
			if (onStage) {
				await leave();
				return;
			}
			if (VoiceRuntime.channelId === null) afterLeave?.();
		},
		dismiss: () => {},
	});
}

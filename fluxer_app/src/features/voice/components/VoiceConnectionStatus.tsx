// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import Channels from '@app/features/channel/state/Channels';
import * as ChannelUtils from '@app/features/channel/utils/ChannelUtils';
import Guilds from '@app/features/guild/state/Guilds';
import Permission from '@app/features/permissions/state/Permission';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {leaveVoiceChannelAsUser} from '@app/features/voice/commands/VoiceLeaveCommands';
import {
	formatActiveScreenShareLabel,
	readActiveScreenShareLabel,
} from '@app/features/voice/components/ActiveScreenShareLabel';
import {LazyVoiceDetailsPopout} from '@app/features/voice/components/LazyVoiceComponents';
import {StageMusicToggle} from '@app/features/voice/components/stage/StageMusicToggle';
import {StageAcceptInviteButton} from '@app/features/voice/components/stage/StageRoleControls';
import styles from '@app/features/voice/components/VoiceConnectionStatus.module.css';
import {
	getAudioProcessingTooltip,
	isAudioProcessingActive,
} from '@app/features/voice/components/voice_connection_status/shared';
import {
	VoiceConnectionMediaRowPlaceholder,
	VoiceConnectionPanel,
	type VoiceConnectionPanelChannel,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanel';
import {selectVoiceConnectionPanelView} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import {isSameVoiceCallTarget, type VoiceCallTarget} from '@app/features/voice/engine/VoiceCallSlot';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {readEffectiveNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionRuntime';
import {IN_STAGE_STATUS_DESCRIPTOR} from '@app/features/voice/utils/StageMessageDescriptors';
import {isStageVideoAllowed} from '@app/features/voice/utils/VoicePermissionUtils';
import {getActiveVoiceProcessingMode} from '@app/features/voice/utils/VoiceProcessingProfile';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {VoiceConnectStep, voiceConnectTimeline} from '@fluxer/voice_client/support';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useCallback, useEffect} from 'react';

const LATENCY_HISTORY_SAMPLES = 30;

function resolveChannel(target: VoiceCallTarget): VoiceConnectionPanelChannel {
	const channel = Channels.getChannel(target.channelId);
	if (!channel) return {label: '', route: null};
	if (channel.isPrivate()) {
		return {label: ChannelUtils.getDMDisplayName(channel), route: Routes.dmChannel(channel.id)};
	}
	const channelName = channel.name?.trim() || ChannelUtils.getName(channel);
	const guild = target.guildId === null ? null : (Guilds.getGuild(target.guildId) ?? null);
	if (guild === null) return {label: channelName, route: null};
	return {label: `${channelName} / ${guild.name}`, route: Routes.guildChannel(guild.id, channel.id)};
}

function openAudioProcessingModal(): void {
	void import('@app/features/voice/components/voice_connection_status/AudioProcessingModal').then(
		({AudioProcessingModal}) => {
			ModalCommands.push(
				modal(() => (
					<AudioProcessingModal data-flx="voice.voice-connection-status.open-noise-suppression-modal.audio-processing-modal" />
				)),
			);
		},
	);
}

function preloadDetailsPopoutWhenIdle(): () => void {
	const preload = () => void LazyVoiceDetailsPopout.preload();
	if (typeof window.requestIdleCallback === 'function') {
		const handle = window.requestIdleCallback(preload);
		return () => window.cancelIdleCallback(handle);
	}
	const handle = window.setTimeout(preload, 0);
	return () => window.clearTimeout(handle);
}

function retry(): void {
	void VoiceRuntime.retryFailedVoiceConnection();
}

function dismiss(): void {
	VoiceRuntime.engine?.dismissFailedVoiceConnection();
}

const ResolvedVoiceConnectionStatus = observer(function ResolvedVoiceConnectionStatus({
	target,
}: {
	target: VoiceCallTarget;
}) {
	const {i18n} = useLingui();
	useVoiceRuntimeVersion();
	const engine = VoiceRuntime.engine;
	const presentation = VoiceRuntime.presentation;
	const view = selectVoiceConnectionPanelView({
		presentation,
		targetIsCurrent: isSameVoiceCallTarget(presentation.target, target),
		audible: VoiceRuntime.audibleInput,
	});
	const processingMode = getActiveVoiceProcessingMode(VoiceSettings);
	const noiseSuppressionBackend = readEffectiveNoiseSuppressionBackend();
	const processing = {
		active: isAudioProcessingActive(processingMode, noiseSuppressionBackend),
		label: getAudioProcessingTooltip(i18n, processingMode, noiseSuppressionBackend),
	};
	const MediaRow = VoiceRuntime.module?.LocalParticipantControls ?? null;
	const channel = Channels.getChannel(target.channelId);
	const stageChannel = channel?.isStage() ? channel : null;
	const voiceState = engine?.getCurrentUserVoiceState() ?? null;
	const stageRole =
		stageChannel === null
			? null
			: StageOptimisticRoles.roleOf(voiceState?.channel_id === stageChannel.id ? voiceState : null);
	const stageSpeaker = stageRole === 'speaker';
	const stageMedia =
		stageChannel === null
			? undefined
			: {
					speaker: stageSpeaker,
					canStream:
						stageSpeaker &&
						Permission.can(Permissions.STREAM, {channelId: stageChannel.id}) &&
						isStageVideoAllowed(stageChannel.guildId ?? '', stageChannel.id),
				};
	const stage =
		stageChannel === null
			? null
			: {
					statusLabel: i18n._(IN_STAGE_STATUS_DESCRIPTOR),
					speaker: stageSpeaker,
					acceptInvite:
						view.status === 'connected' && stageRole === 'invited' ? (
							<StageAcceptInviteButton
								channel={stageChannel}
								className={styles.controlButton}
								data-flx="voice.voice-connection-status.stage-accept-invite-button"
							/>
						) : null,
					music: (
						<StageMusicToggle
							className={styles.controlButton}
							iconClassName={styles.icon}
							data-flx="voice.voice-connection-status.stage-music-toggle"
						/>
					),
				};
	useEffect(() => preloadDetailsPopoutWhenIdle(), []);
	useEffect(() => voiceConnectTimeline.mark(VoiceConnectStep.PANEL_MOUNTED), [target.guildId, target.channelId]);
	const onOpenProcessing = useCallback(openAudioProcessingModal, []);
	const onDisconnect = useCallback(() => leaveVoiceChannelAsUser({fromLeaveButton: true}), []);
	return (
		<VoiceConnectionPanel
			view={view}
			latency={engine?.currentLatency ?? null}
			latencyHistory={engine?.latencyHistory.slice(-LATENCY_HISTORY_SAMPLES) ?? []}
			channel={resolveChannel(target)}
			processing={processing}
			streaming={formatActiveScreenShareLabel(i18n, readActiveScreenShareLabel())}
			stage={stage}
			mediaRow={
				MediaRow === null ? (
					<VoiceConnectionMediaRowPlaceholder data-flx="voice.voice-connection-status.media-row-placeholder" />
				) : (
					<MediaRow stage={stageMedia} data-flx="voice.voice-connection-status.local-participant-controls" />
				)
			}
			onOpenProcessing={onOpenProcessing}
			onDisconnect={onDisconnect}
			onRetry={retry}
			onDismiss={dismiss}
			data-flx="voice.voice-connection-status.voice-connection-panel"
		/>
	);
});

export const VoiceConnectionStatus = observer(() => {
	useVoiceRuntimeVersion();
	const target = VoiceRuntime.panelTarget;
	if (MobileLayout.enabled || target === null) return null;
	return <ResolvedVoiceConnectionStatus target={target} data-flx="voice.voice-connection-status.resolved" />;
});

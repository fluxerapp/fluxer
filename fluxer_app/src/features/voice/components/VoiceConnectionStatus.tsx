// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import Channels from '@app/features/channel/state/Channels';
import * as ChannelUtils from '@app/features/channel/utils/ChannelUtils';
import Guilds from '@app/features/guild/state/Guilds';
import Permission from '@app/features/permissions/state/Permission';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {leaveVoiceChannelAsUser} from '@app/features/voice/commands/VoiceLeaveCommands';
import {readActiveScreenShareLabel} from '@app/features/voice/components/ActiveScreenShareLabel';
import {stopActiveScreenShare} from '@app/features/voice/components/ActiveScreenShareMenu';
import {LazyVoiceDetailsPopout} from '@app/features/voice/components/LazyVoiceComponents';
import {SoundboardControlButton} from '@app/features/voice/components/soundboard/SoundboardControlButton';
import {StageMusicToggle} from '@app/features/voice/components/stage/StageMusicToggle';
import {StageAcceptInviteButton, StageHandButton} from '@app/features/voice/components/stage/StageRoleControls';
import styles from '@app/features/voice/components/VoiceConnectionStatus.module.css';
import {
	useVoiceParticipantAvatarEntries,
	VoiceParticipantSpeakingAvatarStack,
} from '@app/features/voice/components/VoiceParticipantAvatarList';
import {openAudioProcessingModal} from '@app/features/voice/components/voice_connection_status/AudioProcessingButton';
import {
	getAudioProcessingTooltip,
	isAudioProcessingActive,
} from '@app/features/voice/components/voice_connection_status/shared';
import {
	VoiceConnectionMediaRowPlaceholder,
	VoiceConnectionPanel,
	type VoiceConnectionPanelChannel,
	type VoiceConnectionPanelConnectionId,
	type VoiceConnectionPanelStreaming,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanel';
import {
	selectVoiceConnectionPanelView,
	type VoiceConnectionPanelView,
	type VoiceConnectionQuality,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import {openVoiceConnectionStatusContextMenu} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusContextMenu';
import {
	STREAMING_ROW_A_WINDOW_DESCRIPTOR,
	STREAMING_ROW_YOUR_SCREEN_DESCRIPTOR,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import {isSameVoiceCallTarget, type VoiceCallTarget} from '@app/features/voice/engine/VoiceCallSlot';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {useVoiceConnectionQualityHold} from '@app/features/voice/hooks/useVoiceConnectionQualityHold';
import {isSoundboardEnabled} from '@app/features/voice/state/SoundboardSwitch';
import {
	readLiveVoiceConnectionQuality,
	voiceQualityHoldKey,
} from '@app/features/voice/state/VoiceConnectionQualityHold';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {selectLocalStreams, toggleLocalStreamAudio} from '@app/features/voice/utils/LocalStreamAudio';
import {readEffectiveNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionRuntime';
import {isStageVideoAllowed} from '@app/features/voice/utils/VoicePermissionUtils';
import {selectVoicePrioritySpeaker} from '@app/features/voice/utils/VoicePrioritySpeaker';
import {getActiveVoiceProcessingMode} from '@app/features/voice/utils/VoiceProcessingProfile';
import {selectVoiceStageRole} from '@app/features/voice/utils/VoiceStageRole';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {VoiceConnectStep, voiceConnectTimeline} from '@fluxer/voice_client/support';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {ConfettiIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {cloneElement, useCallback, useEffect, useRef} from 'react';

const RAISE_HAND_ROLE = 'audience';
const LOWER_HAND_ROLE = 'requesting';

function resolveChannel(target: VoiceCallTarget): VoiceConnectionPanelChannel {
	const channel = Channels.getChannel(target.channelId);
	if (!channel) return {name: '', guild: null, route: null};
	if (channel.isPrivate()) {
		return {name: ChannelUtils.getDMDisplayName(channel), guild: null, route: Routes.dmChannel(channel.id)};
	}
	const name = channel.name?.trim() || ChannelUtils.getName(channel);
	const guild = target.guildId === null ? null : (Guilds.getGuild(target.guildId) ?? null);
	if (guild === null) return {name, guild: null, route: null};
	return {name, guild: guild.name, route: Routes.guildChannel(guild.id, channel.id)};
}

interface VoiceConnectionPanelRows {
	readonly connectionId: VoiceConnectionPanelConnectionId | null;
	readonly avatars: boolean;
}

function selectVoiceConnectionPanelRows(target: VoiceCallTarget): VoiceConnectionPanelRows {
	const current = isSameVoiceCallTarget(VoiceRuntime.presentation.target, target);
	const connectionId = current ? VoiceRuntime.connectionId : null;
	return {
		connectionId: VoiceSettings.showVoiceConnectionId
			? {
					id: connectionId || null,
					mobile: (current && VoiceRuntime.engine?.getCurrentUserVoiceState()?.is_mobile) ?? false,
				}
			: null,
		avatars: VoiceSettings.showVoiceConnectionAvatarStack,
	};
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

function streamSourceName(i18n: I18n): string {
	const label = readActiveScreenShareLabel();
	if (label?.kind === 'name') return label.name;
	if (label?.kind === 'window') return i18n._(STREAMING_ROW_A_WINDOW_DESCRIPTOR);
	return i18n._(STREAMING_ROW_YOUR_SCREEN_DESCRIPTOR);
}

function selectStreaming(i18n: I18n): VoiceConnectionPanelStreaming | null {
	const streams = selectLocalStreams();
	if (!streams.screen) return null;
	return {source: streamSourceName(i18n), camera: streams.camera, audio: streams.audio};
}

function stopStreaming(): void {
	void stopActiveScreenShare().catch(() => {});
}

function retry(): void {
	void VoiceRuntime.retryFailedVoiceConnection();
}

function dismiss(): void {
	VoiceRuntime.engine?.dismissFailedVoiceConnection();
}

function useShownQuality(
	channelId: string,
	view: VoiceConnectionPanelView,
	live: VoiceConnectionQuality | null,
): VoiceConnectionQuality | null {
	const lastRef = useRef<{channelId: string; quality: VoiceConnectionQuality} | null>(null);
	if (view.signal === 'live' && live !== null) lastRef.current = {channelId, quality: live};
	if (view.signal === 'live') return live;
	if (view.signal === 'idle') return null;
	return lastRef.current?.channelId === channelId ? lastRef.current.quality : null;
}

const ResolvedVoiceConnectionStatus = observer(function ResolvedVoiceConnectionStatus({
	target,
	leaving,
}: {
	target: VoiceCallTarget;
	leaving: boolean;
}) {
	const {i18n} = useLingui();
	useVoiceRuntimeVersion();
	useMediaEngineVersion();
	const presentation = VoiceRuntime.presentation;
	const targetIsCurrent = isSameVoiceCallTarget(presentation.target, target);
	const view = selectVoiceConnectionPanelView({presentation, targetIsCurrent, audible: VoiceRuntime.audibleInput});
	const liveQuality = useVoiceConnectionQualityHold(
		targetIsCurrent ? voiceQualityHoldKey(presentation.attemptId, target.channelId) : null,
		view.signal === 'live' ? readLiveVoiceConnectionQuality() : null,
		view.signal === 'live',
	);
	const quality = useShownQuality(target.channelId, view, liveQuality);
	const processingMode = getActiveVoiceProcessingMode(VoiceSettings);
	const noiseSuppressionBackend = readEffectiveNoiseSuppressionBackend();
	const processing = {
		active: isAudioProcessingActive(processingMode, noiseSuppressionBackend),
		label: getAudioProcessingTooltip(i18n, processingMode, noiseSuppressionBackend),
	};
	const MediaRow = VoiceRuntime.module?.LocalParticipantControls ?? null;
	const channel = Channels.getChannel(target.channelId);
	const stageChannel = channel?.isStage() ? channel : null;
	const stageRole = selectVoiceStageRole(target.channelId);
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
		stageChannel === null || stageRole === null
			? null
			: {
					role: stageRole,
					acceptInvite: (
						<StageAcceptInviteButton
							channel={stageChannel}
							className={styles.acceptButton}
							iconClassName={styles.acceptIcon}
							labelClassName={styles.buttonText}
							data-flx="voice.voice-connection-status.stage-accept-invite-button"
						/>
					),
					raiseHand: (
						<StageHandButton
							channel={stageChannel}
							role={RAISE_HAND_ROLE}
							className={styles.handButton}
							activeClassName={styles.handButtonRaised}
							iconClassName={styles.acceptIcon}
							labelClassName={styles.buttonText}
							data-flx="voice.voice-connection-status.stage-raise-hand-button"
						/>
					),
					lowerHand: (
						<StageHandButton
							channel={stageChannel}
							role={LOWER_HAND_ROLE}
							className={styles.handButton}
							activeClassName={styles.handButtonRaised}
							iconClassName={styles.acceptIcon}
							labelClassName={styles.buttonText}
							data-flx="voice.voice-connection-status.stage-lower-hand-button"
						/>
					),
					music: (
						<StageMusicToggle
							className={styles.mediaButton}
							activeClassName={styles.mediaButton}
							iconClassName={styles.mediaIcon}
							data-flx="voice.voice-connection-status.stage-music-toggle"
						/>
					),
				};
	useEffect(() => preloadDetailsPopoutWhenIdle(), []);
	useEffect(() => voiceConnectTimeline.mark(VoiceConnectStep.PANEL_MOUNTED), [target.guildId, target.channelId]);
	const avatarEntries = useVoiceParticipantAvatarEntries({guildId: target.guildId, channelId: target.channelId});
	const rows = selectVoiceConnectionPanelRows(target);
	const onContextMenu = useCallback(
		(event: React.MouseEvent<HTMLElement>) => openVoiceConnectionStatusContextMenu(event, i18n),
		[i18n],
	);
	const onOpenProcessing = useCallback(openAudioProcessingModal, []);
	const onDisconnect = useCallback(() => leaveVoiceChannelAsUser({fromLeaveButton: true}), []);
	const frozenRef = useRef<React.ReactElement<{leaving?: boolean}> | null>(null);
	if (leaving && frozenRef.current !== null) return cloneElement(frozenRef.current, {leaving: true});
	const panel = (
		<VoiceConnectionPanel
			view={view}
			quality={quality}
			prioritySpeaker={selectVoicePrioritySpeaker(target.channelId)}
			channel={resolveChannel(target)}
			processing={processing}
			stage={stage}
			connectionId={rows.connectionId}
			avatars={
				rows.avatars ? (
					<VoiceParticipantSpeakingAvatarStack
						entries={avatarEntries}
						guildId={target.guildId}
						channelId={target.channelId}
						size={32}
						maxVisible={4}
						deduplicateUsers
						data-flx="voice.voice-connection-status.voice-participant-speaking-avatar-stack"
					/>
				) : null
			}
			onContextMenu={onContextMenu}
			mediaRow={
				MediaRow === null ? (
					<VoiceConnectionMediaRowPlaceholder data-flx="voice.voice-connection-status.media-row-placeholder" />
				) : (
					<MediaRow stage={stageMedia} data-flx="voice.voice-connection-status.local-participant-controls" />
				)
			}
			streaming={selectStreaming(i18n)}
			onStopStreaming={stopStreaming}
			onToggleStreamAudio={toggleLocalStreamAudio}
			soundboard={
				!isSoundboardEnabled() ? null : (
					<SoundboardControlButton
						className={styles.mediaButton}
						activeClassName={styles.mediaOpen}
						iconClassName={styles.mediaIcon}
						icon={
							<ConfettiIcon
								weight="fill"
								className={styles.mediaIcon}
								data-flx="voice.voice-connection-status.soundboard-icon"
							/>
						}
						data-flx="voice.voice-connection-status.soundboard-button"
					/>
				)
			}
			onOpenProcessing={onOpenProcessing}
			onDisconnect={onDisconnect}
			onRetry={retry}
			onDismiss={dismiss}
			data-flx="voice.voice-connection-status.voice-connection-panel"
		/>
	);
	frozenRef.current = panel;
	return panel;
});

export const VoiceConnectionStatus = observer(({leaving = false}: {leaving?: boolean}) => {
	useVoiceRuntimeVersion();
	const target = VoiceRuntime.panelTarget;
	const lastTargetRef = useRef(target);
	if (target !== null) lastTargetRef.current = target;
	const shown = target ?? (leaving ? lastTargetRef.current : null);
	if (MobileLayout.enabled || shown === null) return null;
	return (
		<ResolvedVoiceConnectionStatus
			target={shown}
			leaving={target === null}
			data-flx="voice.voice-connection-status.resolved"
		/>
	);
});

// SPDX-License-Identifier: AGPL-3.0-or-later

import Users from '@app/features/user/state/Users';
import styles from '@app/features/voice/components/CompactVoiceCallView.module.css';
import type {CompactVoiceCallViewProps} from '@app/features/voice/components/compact_voice_call_view/shared';
import {useVoiceStageSurface} from '@app/features/voice/components/stage/useVoiceStageSurface';
import {voiceStageGridCell} from '@app/features/voice/components/stage/VoiceStageCells';
import {VoiceStageControlSlot} from '@app/features/voice/components/stage/VoiceStageControlSlot';
import {VoiceStageGrid} from '@app/features/voice/components/stage/VoiceStageGrid';
import {buildVoiceStageGridEntries} from '@app/features/voice/components/stage/VoiceStageGridEntries';
import {VoiceStageGridScroller} from '@app/features/voice/components/stage/VoiceStageGridScroller';
import {VoiceStageShell} from '@app/features/voice/components/stage/VoiceStageShell';
import {resolveVoiceStageView} from '@app/features/voice/components/stage/VoiceStageViewModel';
import {
	useVoiceParticipantAvatarEntries,
	VoiceParticipantWrappedAvatarList,
} from '@app/features/voice/components/VoiceParticipantAvatarList';
import {SELF_VOICE_MEMBER_KEY} from '@app/features/voice/engine/PendingSelfVoiceState';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useMemo, useRef} from 'react';

const NO_HIDDEN_KEYS: ReadonlySet<string> = new Set();

export const VoiceStageFrame = observer(function VoiceStageFrame({
	channel,
	className,
	hideHeader = false,
	hideControlBar = false,
	controlBar,
	avatarFallback,
	showAvatarFallback = true,
	audioOnly = false,
	fillHeight = false,
	reserveHeaderChrome = false,
	heightToggle,
	avatarFallbackFullBleed = false,
	stageSlot,
}: CompactVoiceCallViewProps) {
	const containerRef = useRef<HTMLElement>(null);
	const surface = useVoiceStageSurface(channel);
	const stageEnabled = stageSlot !== undefined;
	const {phase, stage, guildId} = surface;
	const view = resolveVoiceStageView({
		stageEnabled,
		stageChannel: channel.isStage(),
		mode: phase.mode,
		presentCount: surface.presentCount,
		hasAvatarFallback: avatarFallback != null,
		audioOnly,
		fillHeight,
		showAvatarFallback,
		hasRenderableCallMedia: false,
	});
	const participantAvatarEntries = useVoiceParticipantAvatarEntries({guildId, channelId: channel.id});
	const showNonVideoParticipants = VoiceSettings.showNonVideoParticipants;
	const cells = useMemo(
		() =>
			buildVoiceStageGridEntries({
				mode: stageEnabled ? phase.mode : 'live',
				stageEntries: stage.entries,
				trackEntries: [],
				hiddenStageKeys: NO_HIDDEN_KEYS,
				currentUserId: Users.currentUserId,
				localConnectionId: VoiceRuntime.connectionId,
				showNonVideoParticipants,
				speakerOrder: false,
			}).flatMap((entry) => (entry.kind === 'stage' ? [voiceStageGridCell(entry, guildId, channel.id)] : [])),
		[channel.id, guildId, phase.mode, showNonVideoParticipants, stage.entries, stageEnabled],
	);
	let content: React.ReactNode = null;
	if (view.shouldRenderCallLayout) {
		content = (
			<div
				className={clsx(
					styles.layoutHost,
					view.useFullHeightCallLayout && styles.layoutHostFullHeight,
					view.useFullHeightCallLayout && styles.layoutHostFullHeightGrid,
				)}
				data-flx="voice.stage.voice-stage-frame.layout-host"
			>
				<VoiceStageGridScroller
					compact={!view.useFullHeightCallLayout}
					wrapScreenShare={false}
					data-flx="voice.stage.voice-stage-frame.grid-scroller"
				>
					<VoiceStageGrid
						cells={cells}
						compact={!view.useFullHeightCallLayout}
						data-flx="voice.stage.voice-stage-frame.grid"
					/>
				</VoiceStageGridScroller>
			</div>
		);
	} else if (view.shouldShowAvatarFallback) {
		content = (
			<div
				className={clsx(styles.audioAvatarLayout, avatarFallbackFullBleed && styles.audioAvatarLayoutFullBleed)}
				data-flx="voice.stage.voice-stage-frame.audio-avatar-layout"
			>
				<div
					className={clsx(
						styles.audioAvatarLayoutInner,
						avatarFallbackFullBleed && styles.audioAvatarLayoutInnerFullBleed,
					)}
					data-flx="voice.stage.voice-stage-frame.audio-avatar-layout-inner"
				>
					{view.showEmptyState || (!stageEnabled && avatarFallback != null) ? (
						avatarFallback
					) : (
						<VoiceParticipantWrappedAvatarList
							entries={participantAvatarEntries}
							guildId={guildId}
							channelId={channel.id}
							className={styles.audioAvatarList}
							reservedKey={view.selfReserved ? SELF_VOICE_MEMBER_KEY : null}
							data-flx="voice.stage.voice-stage-frame.audio-avatar-list"
						/>
					)}
				</div>
			</div>
		);
	}
	let controlBarNode: React.ReactNode = null;
	if (!hideControlBar) {
		controlBarNode =
			stageSlot !== undefined ? (
				<VoiceStageControlSlot
					channelId={channel.id}
					mode={phase.mode}
					join={stageSlot.join}
					live={null}
					onDisconnect={surface.handleDisconnect}
					data-flx="voice.stage.voice-stage-frame.control-slot"
				/>
			) : (
				(controlBar ?? (
					<div data-voice-stage-control-pending data-flx="voice.stage.voice-stage-frame.control-pending" />
				))
			);
	}
	return (
		<VoiceStageShell
			heightKey={surface.heightKey}
			containerRef={containerRef}
			className={className}
			hideHeader={hideHeader}
			fillHeight={fillHeight}
			reserveHeaderChrome={reserveHeaderChrome}
			participantCount={surface.presentCount}
			ariaLabel={surface.ariaLabel}
			ariaBusy={phase.busy}
			stageMode={stageEnabled ? phase.mode : undefined}
			reconnecting={phase.status === 'reconnecting'}
			avatarMode={view.shouldShowAvatarFallback}
			forceHudVisible={view.shouldForceFloatingHudVisible}
			heightToggle={heightToggle}
			content={content}
			controlBar={controlBarNode}
			sectionProps={{'data-voice-stage-frame': 'true'} as React.HTMLAttributes<HTMLElement>}
			data-flx="voice.stage.voice-stage-frame.shell"
		/>
	);
});

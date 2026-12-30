// SPDX-License-Identifier: AGPL-3.0-or-later

import {TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Link} from '@app/features/platform/components/router/RouterReact';
import * as PopoutCommands from '@app/features/ui/commands/PopoutCommands';
import {FocusRingWrapper} from '@app/features/ui/components/FocusRingWrapper';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {FrozenRenderContext} from '@app/features/ui/hooks/useFrozenRender';
import {usePopout} from '@app/features/ui/hooks/usePopout';
import {type PresenceTrack, usePresenceMotion} from '@app/features/ui/hooks/usePresenceMotion';
import {useTextOverflow} from '@app/features/ui/hooks/useTextOverflow';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {STOP_STREAMING_DESCRIPTOR} from '@app/features/voice/components/ActiveScreenShareMenu';
import {LazyVoiceDetailsPopout} from '@app/features/voice/components/LazyVoiceComponents';
import styles from '@app/features/voice/components/VoiceConnectionStatus.module.css';
import {AudioProcessingButton} from '@app/features/voice/components/voice_connection_status/AudioProcessingButton';
import {
	createDwellClock,
	type DwellClock,
	useCrossfadeLayers,
	useDwellValue,
} from '@app/features/voice/components/voice_connection_status/shared';
import type {
	VoiceConnectionPanelView,
	VoiceConnectionQuality,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import {
	MUTE_STREAM_AUDIO_DESCRIPTOR,
	STREAMING_ROW_SOURCE_AND_CAMERA_DESCRIPTOR,
	STREAMING_ROW_TITLE_DESCRIPTOR,
	UNMUTE_STREAM_AUDIO_DESCRIPTOR,
	VOICE_CONNECTION_CONNECTED_DESCRIPTOR,
	VOICE_CONNECTION_CONNECTING_DESCRIPTOR,
	VOICE_CONNECTION_FAILURE_LINES,
	VOICE_CONNECTION_FAILURE_TITLES,
	VOICE_CONNECTION_MOVING_DESCRIPTOR,
	VOICE_CONNECTION_POOR_DESCRIPTOR,
	VOICE_CONNECTION_RECONNECTING_DESCRIPTOR,
	VOICE_CONNECTION_SECURING_DESCRIPTOR,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import type {LocalStreamAudioState} from '@app/features/voice/utils/LocalStreamAudio';
import {
	IN_STAGE_STATUS_DESCRIPTOR,
	STAGE_AUDIENCE_HEADING_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import type {StageRole} from '@app/features/voice/utils/StageUtils';
import {
	VOICE_DISCONNECT_DESCRIPTOR,
	VOICE_SHARE_SCREEN_DESCRIPTOR,
	VOICE_TURN_ON_CAMERA_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import type {VoicePrioritySpeakerState} from '@app/features/voice/utils/VoicePrioritySpeaker';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {
	ArrowClockwiseIcon,
	CameraSlashIcon,
	DesktopIcon,
	DeviceMobileIcon,
	MegaphoneSimpleIcon,
	MonitorArrowUpIcon,
	PhoneXIcon,
	SpeakerSimpleHighIcon,
	SpeakerSimpleSlashIcon,
	StopCircleIcon,
	WarningIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';
import {createContext, useCallback, useContext, useEffect, useLayoutEffect, useRef} from 'react';

const JUMP_TO_DESCRIPTOR = msg({
	message: 'Jump to {channelSourceLabel}',
	comment:
		'Tooltip / aria label on a button that jumps to the channel. {channelSourceLabel} is the channel or DM name.',
});
const PRIORITY_SPEAKER_ON_DESCRIPTOR = msg({
	message: 'Priority speaker on',
	comment:
		'Tooltip and screen reader label on the megaphone icon in the voice panel above the user area while you hold the priority speaker key. Other people sound quieter to everyone while you talk.',
	context: 'voice-connection-status',
});
const HAND_RAISED_DESCRIPTOR = msg({
	message: 'Hand raised',
	comment:
		'Status in the voice panel above the user area while you listen in a stage and asked to speak. Keep it short, the panel is narrow.',
	context: 'voice-connection-status',
});
const INVITED_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Invited to speak',
	comment:
		'Status in the voice panel above the user area while you listen in a stage and a moderator invited you to speak. Keep it short, the panel is narrow.',
	context: 'voice-connection-status',
});

const BAR_COUNT = 4;

export interface VoiceConnectionPanelStreaming {
	readonly source: string;
	readonly camera: boolean;
	readonly audio: LocalStreamAudioState;
}

export const STREAM_ROW_ENTER_MS = 260;
export const VoicePanelExtrasContext = createContext<(extras: string) => void>(() => {});

const STREAM_ROW_HEIGHT_CURVE = [0.4, 0, 0.2, 1] as const;
const STREAM_ROW_LEAVE_CURVE = [0.3, 0, 0.8, 0.15] as const;
const STREAM_ROW_FADE_CURVE = [0.2, 0, 0.38, 0.9] as const;

function panelRowMotion(height: string): ReadonlyArray<PresenceTrack> {
	return [
		{
			property: 'height',
			hidden: '0px',
			shown: height,
			enter: {duration: STREAM_ROW_ENTER_MS, curve: STREAM_ROW_HEIGHT_CURVE},
			leave: {duration: 200, curve: STREAM_ROW_HEIGHT_CURVE},
		},
		{
			property: 'opacity',
			hidden: '0',
			shown: '1',
			enter: {duration: 220, curve: STREAM_ROW_FADE_CURVE},
			leave: {duration: 120, curve: STREAM_ROW_LEAVE_CURVE},
		},
	];
}

const CONNECTION_ID_ROW_MOTION = panelRowMotion('var(--voice-connection-id-row-height)');
const AVATAR_ROW_MOTION = panelRowMotion('var(--voice-connection-avatar-row-height)');

const STREAM_ROW_MOTION: ReadonlyArray<PresenceTrack> = [
	{
		property: 'height',
		hidden: '0px',
		shown: 'var(--voice-stream-row-height)',
		enter: {duration: STREAM_ROW_ENTER_MS, curve: STREAM_ROW_HEIGHT_CURVE},
		leave: {duration: 200, curve: STREAM_ROW_HEIGHT_CURVE},
	},
	{
		property: 'opacity',
		hidden: '0',
		shown: '1',
		enter: {duration: 220, curve: STREAM_ROW_FADE_CURVE},
		leave: {duration: 120, curve: STREAM_ROW_LEAVE_CURVE},
	},
];

export type PanelTone = 'pending' | 'good' | 'fair' | 'weak' | 'poor' | 'failed';

const QUALITY_TONES: Record<VoiceConnectionQuality['level'], PanelTone> = {4: 'good', 3: 'fair', 2: 'weak', 1: 'poor'};

const STAGE_STATUS_DESCRIPTORS: Record<StageRole, MessageDescriptor> = {
	speaker: IN_STAGE_STATUS_DESCRIPTOR,
	audience: STAGE_AUDIENCE_HEADING_DESCRIPTOR,
	requesting: HAND_RAISED_DESCRIPTOR,
	invited: INVITED_TO_SPEAK_DESCRIPTOR,
};

const BASE_STATUS_LABELS: ReadonlyArray<readonly [string, MessageDescriptor, PanelTone]> = [
	['connecting', VOICE_CONNECTION_CONNECTING_DESCRIPTOR, 'pending'],
	['securing', VOICE_CONNECTION_SECURING_DESCRIPTOR, 'pending'],
	['moving', VOICE_CONNECTION_MOVING_DESCRIPTOR, 'pending'],
	['reconnecting', VOICE_CONNECTION_RECONNECTING_DESCRIPTOR, 'pending'],
	['connected', VOICE_CONNECTION_CONNECTED_DESCRIPTOR, 'good'],
	['poor', VOICE_CONNECTION_POOR_DESCRIPTOR, 'poor'],
	...Object.entries(VOICE_CONNECTION_FAILURE_TITLES).map(
		([failure, descriptor]) => [`failed.${failure}`, descriptor, 'failed'] as const,
	),
];

export interface VoiceConnectionPanelChannel {
	readonly name: string;
	readonly guild: string | null;
	readonly route: string | null;
}

export interface VoiceConnectionPanelStage {
	readonly role: StageRole;
	readonly acceptInvite: React.ReactNode;
	readonly raiseHand: React.ReactNode;
	readonly lowerHand: React.ReactNode;
	readonly music: React.ReactNode;
}

type MediaCellLayer = 'media' | 'invite' | 'raise' | 'lower';

function selectMediaCellLayer(role: StageRole | null): MediaCellLayer {
	switch (role) {
		case 'invited':
			return 'invite';
		case 'audience':
			return 'raise';
		case 'requesting':
			return 'lower';
		case 'speaker':
		case null:
			return 'media';
	}
}

function channelLabel(channel: VoiceConnectionPanelChannel): string {
	return channel.guild === null ? channel.name : `${channel.name} / ${channel.guild}`;
}

export interface VoiceConnectionPanelProcessing {
	readonly active: boolean;
	readonly label: string;
}

export interface VoiceConnectionPanelConnectionId {
	readonly id: string | null;
	readonly mobile: boolean;
}

interface VoiceConnectionPanelProps {
	readonly view: VoiceConnectionPanelView;
	readonly quality: VoiceConnectionQuality | null;
	readonly prioritySpeaker: VoicePrioritySpeakerState;
	readonly channel: VoiceConnectionPanelChannel;
	readonly processing: VoiceConnectionPanelProcessing;
	readonly mediaRow: React.ReactNode;
	readonly soundboard: React.ReactNode | null;
	readonly streaming: VoiceConnectionPanelStreaming | null;
	readonly onStopStreaming: () => void;
	readonly onToggleStreamAudio: () => void;
	readonly stage: VoiceConnectionPanelStage | null;
	readonly connectionId: VoiceConnectionPanelConnectionId | null;
	readonly avatars: React.ReactNode;
	readonly onContextMenu: (event: React.MouseEvent<HTMLElement>) => void;
	readonly onOpenProcessing: () => void;
	readonly onDisconnect: () => void;
	readonly onRetry: () => void;
	readonly onDismiss: () => void;
	readonly leaving?: boolean;
}

const DETAILS_POPOUT_ID = 'voice-details-popout';
const DETAILS_POPOUT_OFFSET_PX = 12;
const STREAM_ROW_HEIGHT_REM = 2.625;

function streamRowHeightPx(): number {
	const rootFontPx = Number.parseFloat(getComputedStyle(document.documentElement).fontSize);
	return Number.isFinite(rootFontPx) ? rootFontPx * STREAM_ROW_HEIGHT_REM : 0;
}

function preloadDetailsPopout(): void {
	void LazyVoiceDetailsPopout.preload();
}

export function selectTone(view: VoiceConnectionPanelView, quality: VoiceConnectionQuality | null): PanelTone {
	if (view.status === 'failed') return 'failed';
	if (view.status !== 'connected') return 'pending';
	return quality === null ? 'good' : QUALITY_TONES[quality.level];
}

type MetricKind = 'none' | 'ping' | 'loss';

function selectMetricKind(view: VoiceConnectionPanelView, quality: VoiceConnectionQuality | null): MetricKind {
	if (view.status !== 'connected' || quality === null || quality.pingMs === null) return 'none';
	return quality.level <= 2 && quality.cause === 'loss' ? 'loss' : 'ping';
}

function selectStatusKey(
	view: VoiceConnectionPanelView,
	quality: VoiceConnectionQuality | null,
	stageRole: StageRole | null,
): string {
	if (view.status === 'failed') return `failed.${view.failure ?? 'transport'}`;
	if (view.status !== 'connected') return view.status;
	if (quality?.level === 1) return 'poor';
	return stageRole === null ? 'connected' : `stage.${stageRole}`;
}

export function selectPanelDisplayKey(
	view: VoiceConnectionPanelView,
	quality: VoiceConnectionQuality | null,
	stageRole: StageRole | null,
): string {
	return [
		selectStatusKey(view, quality, stageRole),
		selectTone(view, quality),
		view.signal,
		view.buttons,
		selectMetricKind(view, quality),
	].join('|');
}

export interface VoicePanelDisplay {
	readonly view: VoiceConnectionPanelView;
	readonly quality: VoiceConnectionQuality | null;
	readonly stageRole: StageRole | null;
}

export const VOICE_PANEL_DWELL_CLOCK: DwellClock<VoicePanelDisplay> = createDwellClock();

export function VoiceConnectionPanel({
	view: liveView,
	quality: liveQuality,
	prioritySpeaker,
	channel,
	processing,
	mediaRow,
	soundboard,
	streaming,
	onStopStreaming,
	onToggleStreamAudio,
	stage,
	connectionId,
	avatars,
	onContextMenu,
	onOpenProcessing,
	onDisconnect,
	onRetry,
	onDismiss,
	leaving = false,
}: VoiceConnectionPanelProps) {
	const {i18n} = useLingui();
	const {openProps: detailsPopoutProps} = usePopout(DETAILS_POPOUT_ID);
	const isStreaming = streaming !== null;
	const hasConnectionIdRow = connectionId !== null;
	const hasAvatarRow = avatars !== null;
	const reportExtras = useContext(VoicePanelExtrasContext);
	useEffect(() => {
		if (leaving || isStreaming) PopoutCommands.close(DETAILS_POPOUT_ID);
	}, [leaving, isStreaming]);
	useLayoutEffect(
		() => reportExtras(`${isStreaming}|${hasConnectionIdRow}|${hasAvatarRow}`),
		[isStreaming, hasConnectionIdRow, hasAvatarRow, reportExtras],
	);
	useEffect(
		() => () => {
			VOICE_PANEL_DWELL_CLOCK.shown = null;
		},
		[],
	);
	const liveStageRole = stage?.role ?? null;
	const shown = useDwellValue(
		selectPanelDisplayKey(liveView, liveQuality, liveStageRole),
		{view: liveView, quality: liveQuality, stageRole: liveStageRole},
		VOICE_PANEL_DWELL_CLOCK,
	);
	const {view, quality, stageRole} = shown.value;
	const tone = selectTone(view, quality);
	const statusKey = selectStatusKey(view, quality, stageRole);
	const labels: Array<readonly [string, string, PanelTone]> = BASE_STATUS_LABELS.map(
		([key, descriptor, labelTone]) => [key, i18n._(descriptor), labelTone] as const,
	);
	for (const [role, descriptor] of Object.entries(STAGE_STATUS_DESCRIPTORS)) {
		labels.push([`stage.${role}`, i18n._(descriptor), 'good']);
	}
	const statusText = labels.find(([key]) => key === statusKey)?.[1] ?? '';
	const failed = view.buttons === 'failed';
	const failureLine = view.failure === null ? '' : i18n._(VOICE_CONNECTION_FAILURE_LINES[view.failure]);
	const priorityActive = prioritySpeaker === 'active' && view.status === 'connected';
	let priorityState: 'available' | 'active' | undefined;
	if (prioritySpeaker !== 'none') priorityState = priorityActive ? 'active' : 'available';
	const statusName = [
		statusText,
		channelLabel(channel),
		failureLine,
		priorityActive ? i18n._(PRIORITY_SPEAKER_ON_DESCRIPTOR) : '',
	]
		.filter((part) => part.length > 0)
		.join(', ');
	const mediaLayer = selectMediaCellLayer(stageRole);
	const stageLayers = useCrossfadeLayers(stage === null ? 'none' : 'stage', stage);
	const shownStage = stage ?? stageLayers.find((layer) => layer.key === 'stage')?.value ?? null;
	const renderDetails = useCallback(
		({onClose}: {onClose: () => void}) => (
			<LazyVoiceDetailsPopout
				onClose={onClose}
				data-flx="voice.voice-connection-status.voice-connection-panel.voice-details-popout"
			/>
		),
		[],
	);
	const disconnectLabel = i18n._(VOICE_DISCONNECT_DESCRIPTOR);
	const showExtra = soundboard !== null || shownStage !== null;
	return (
		<div
			className={styles.panelStack}
			data-voice-streaming={isStreaming || undefined}
			data-voice-connection-id={hasConnectionIdRow || undefined}
			data-voice-avatars={hasAvatarRow || undefined}
			data-flx="voice.voice-connection-status.voice-connection-panel.stack"
		>
			<StreamingRow
				streaming={streaming}
				onStop={onStopStreaming}
				onToggleAudio={onToggleStreamAudio}
				data-flx="voice.voice-connection-status.voice-connection-panel.streaming-row"
			/>
			<div
				className={styles.panel}
				data-status={view.status}
				data-tone={tone}
				inert={leaving}
				data-flx="voice.voice-connection-status.voice-connection-panel.container"
			>
				<div className={styles.info} data-flx="voice.voice-connection-status.voice-connection-panel.info">
					<div className={styles.statusRow} data-flx="voice.voice-connection-status.voice-connection-panel.status-row">
						<Popout
							{...detailsPopoutProps}
							position="top"
							offsetMainAxis={DETAILS_POPOUT_OFFSET_PX + (streaming === null ? 0 : streamRowHeightPx())}
							animationType="rise"
							render={renderDetails}
							data-flx="voice.voice-connection-status.voice-connection-panel.details-popout"
						>
							<FocusRingWrapper
								focusRingOffset={-2}
								data-flx="voice.voice-connection-status.voice-connection-panel.status-focus-ring"
							>
								<button
									type="button"
									className={styles.statusButton}
									data-priority={priorityState}
									aria-label={statusName}
									aria-haspopup="dialog"
									disabled={leaving}
									onContextMenu={onContextMenu}
									onPointerEnter={preloadDetailsPopout}
									onFocus={preloadDetailsPopout}
									data-flx="voice.voice-connection-status.voice-connection-panel.status-button"
								>
									<SignalGlyph
										view={view}
										quality={quality}
										data-flx="voice.voice-connection-status.voice-connection-panel.signal-glyph"
									/>
									<span
										className={styles.statusStack}
										aria-hidden="true"
										data-flx="voice.voice-connection-status.voice-connection-panel.status-stack"
									>
										{labels.map(([key, text, labelTone]) => (
											<span
												key={key}
												className={styles.statusLabel}
												data-tone={labelTone}
												data-active={key === statusKey || undefined}
												data-flx="voice.voice-connection-status.voice-connection-panel.status-label"
											>
												<span
													className={styles.statusLabelText}
													data-flx="voice.voice-connection-status.voice-connection-panel.status-label-text"
												>
													{text}
												</span>
												<span
													className={styles.priorityGlyph}
													data-flx="voice.voice-connection-status.voice-connection-panel.priority-glyph"
												>
													<MegaphoneSimpleIcon
														weight="fill"
														className={styles.priorityIcon}
														data-flx="voice.voice-connection-status.voice-connection-panel.priority-icon"
													/>
												</span>
											</span>
										))}
									</span>
								</button>
							</FocusRingWrapper>
						</Popout>
					</div>
					<ChannelLine
						channel={channel}
						onContextMenu={onContextMenu}
						data-flx="voice.voice-connection-status.voice-connection-panel.channel-line"
					/>
					<div
						className={styles.headerActions}
						data-flx="voice.voice-connection-status.voice-connection-panel.header-actions"
					>
						<AudioProcessingButton
							active={processing.active}
							label={processing.label}
							onClick={onOpenProcessing}
							pressed={processing.active}
							data-flx="voice.voice-connection-status.voice-connection-panel.audio-processing-button"
						/>
						<PanelIconButton
							label={disconnectLabel}
							onClick={failed ? onDismiss : onDisconnect}
							className={styles.disconnectButton}
							icon={
								<PhoneXIcon
									weight="fill"
									className={styles.icon}
									data-flx="voice.voice-connection-status.voice-connection-panel.disconnect-icon"
								/>
							}
							slot="disconnect"
							data-flx="voice.voice-connection-status.voice-connection-panel.panel-icon-button.disconnect"
						/>
					</div>
				</div>
				<FrozenRenderContext.Provider value={leaving}>
					<div className={styles.actions} data-flx="voice.voice-connection-status.voice-connection-panel.actions">
						<div
							className={clsx(styles.actionLayer, styles.callActions)}
							data-active={!failed || undefined}
							inert={failed}
							data-flx="voice.voice-connection-status.voice-connection-panel.call-actions"
						>
							<div
								className={styles.mediaLayer}
								data-active={mediaLayer === 'media' || undefined}
								inert={mediaLayer !== 'media'}
								data-flx="voice.voice-connection-status.voice-connection-panel.media-row"
							>
								{mediaRow}
								{showExtra && (
									<div
										className={styles.extraCell}
										data-flx="voice.voice-connection-status.voice-connection-panel.extra-cell"
									>
										{soundboard !== null && (
											<div
												className={styles.extraLayer}
												data-active={stage === null || undefined}
												inert={stage !== null}
												data-flx="voice.voice-connection-status.voice-connection-panel.soundboard-layer"
											>
												{soundboard}
											</div>
										)}
										{shownStage !== null && (
											<div
												className={styles.extraLayer}
												data-active={stage !== null || undefined}
												inert={stage === null}
												data-flx="voice.voice-connection-status.voice-connection-panel.music-layer"
											>
												{shownStage.music}
											</div>
										)}
									</div>
								)}
							</div>
							{shownStage !== null && (
								<div
									className={styles.mediaLayer}
									data-active={mediaLayer === 'invite' || undefined}
									inert={mediaLayer !== 'invite'}
									data-flx="voice.voice-connection-status.voice-connection-panel.invite-layer"
								>
									{shownStage.acceptInvite}
								</div>
							)}
							{shownStage !== null && (
								<div
									className={styles.mediaLayer}
									data-active={mediaLayer === 'raise' || undefined}
									inert={mediaLayer !== 'raise'}
									data-flx="voice.voice-connection-status.voice-connection-panel.raise-hand-layer"
								>
									{shownStage.raiseHand}
								</div>
							)}
							{shownStage !== null && (
								<div
									className={styles.mediaLayer}
									data-active={mediaLayer === 'lower' || undefined}
									inert={mediaLayer !== 'lower'}
									data-flx="voice.voice-connection-status.voice-connection-panel.lower-hand-layer"
								>
									{shownStage.lowerHand}
								</div>
							)}
						</div>
						<div
							className={styles.actionLayer}
							data-active={failed || undefined}
							inert={!failed}
							data-flx="voice.voice-connection-status.voice-connection-panel.failed-actions"
						>
							<FailureLine
								failure={view.failure}
								data-flx="voice.voice-connection-status.voice-connection-panel.failure-line"
							/>
							<FocusRing offset={-2} data-flx="voice.voice-connection-status.voice-connection-panel.retry-focus-ring">
								<button
									type="button"
									className={styles.retryButton}
									onClick={onRetry}
									aria-label={i18n._(TRY_AGAIN_DESCRIPTOR)}
									data-flx="voice.voice-connection-status.voice-connection-panel.retry-button"
								>
									<ArrowClockwiseIcon
										weight="bold"
										className={styles.retryIcon}
										data-flx="voice.voice-connection-status.voice-connection-panel.retry-icon"
									/>
									<span
										className={styles.buttonText}
										data-flx="voice.voice-connection-status.voice-connection-panel.retry-text"
									>
										{i18n._(TRY_AGAIN_DESCRIPTOR)}
									</span>
								</button>
							</FocusRing>
						</div>
					</div>
				</FrozenRenderContext.Provider>
			</div>
			<PanelRow
				content={
					connectionId === null ? null : (
						<ConnectionIdRow
							connectionId={connectionId}
							data-flx="voice.voice-connection-status.voice-connection-panel.connection-id"
						/>
					)
				}
				motion={CONNECTION_ID_ROW_MOTION}
				kind="connection-id"
				data-flx="voice.voice-connection-status.voice-connection-panel.connection-id-panel-row"
			/>
			<PanelRow
				content={
					avatars === null ? null : (
						<div
							className={styles.avatarRow}
							data-flx="voice.voice-connection-status.voice-connection-panel.avatar-row"
						>
							{avatars}
						</div>
					)
				}
				motion={AVATAR_ROW_MOTION}
				kind="avatars"
				data-flx="voice.voice-connection-status.voice-connection-panel.avatar-panel-row"
			/>
		</div>
	);
}

function PanelRow({
	content,
	motion,
	kind,
}: {
	content: React.ReactNode | null;
	motion: ReadonlyArray<PresenceTrack>;
	kind: 'connection-id' | 'avatars';
}) {
	const ref = useRef<HTMLDivElement | null>(null);
	const lastRef = useRef(content);
	if (content !== null) lastRef.current = content;
	const mounted = usePresenceMotion(ref, content !== null, motion);
	if (!mounted) return null;
	return (
		<div
			ref={ref}
			className={styles.panelRow}
			data-row={kind}
			data-leaving={content === null || undefined}
			inert={content === null}
			data-flx={`voice.voice-connection-status.voice-connection-panel.panel-row.${kind}`}
		>
			<div
				className={styles.panelRowInner}
				data-flx="voice.voice-connection-status.voice-connection-panel.panel-row-inner"
			>
				{content ?? lastRef.current}
			</div>
		</div>
	);
}

function StreamingRow({
	streaming,
	onStop,
	onToggleAudio,
}: {
	streaming: VoiceConnectionPanelStreaming | null;
	onStop: () => void;
	onToggleAudio: () => void;
}) {
	const {i18n} = useLingui();
	const ref = useRef<HTMLDivElement | null>(null);
	const lastRef = useRef<VoiceConnectionPanelStreaming | null>(streaming);
	if (streaming !== null) lastRef.current = streaming;
	const mounted = usePresenceMotion(ref, streaming !== null, STREAM_ROW_MOTION);
	const shown = streaming ?? lastRef.current;
	let detail = '';
	if (shown !== null) {
		detail = shown.camera
			? i18n._(STREAMING_ROW_SOURCE_AND_CAMERA_DESCRIPTOR, {sourceName: shown.source})
			: shown.source;
	}
	const detailLayers = useCrossfadeLayers(detail, detail);
	if (!mounted || shown === null) return null;
	const title = i18n._(STREAMING_ROW_TITLE_DESCRIPTOR);
	const muted = shown.audio === 'muted';
	const audioLabel = i18n._(muted ? UNMUTE_STREAM_AUDIO_DESCRIPTOR : MUTE_STREAM_AUDIO_DESCRIPTOR);
	const stopLabel = i18n._(STOP_STREAMING_DESCRIPTOR);
	return (
		<div
			ref={ref}
			className={styles.streamRow}
			data-leaving={streaming === null || undefined}
			inert={streaming === null}
			role="group"
			aria-label={`${title}, ${detail}`}
			data-flx="voice.voice-connection-status.voice-connection-panel.stream-row"
		>
			<div
				className={styles.streamRowInner}
				data-flx="voice.voice-connection-status.voice-connection-panel.stream-row-inner"
			>
				<span
					className={styles.streamIcon}
					aria-hidden="true"
					data-flx="voice.voice-connection-status.voice-connection-panel.stream-icon"
				>
					<MonitorArrowUpIcon
						weight="fill"
						className={styles.icon}
						data-flx="voice.voice-connection-status.voice-connection-panel.stream-icon-glyph"
					/>
				</span>
				<span
					className={styles.streamText}
					aria-hidden="true"
					data-flx="voice.voice-connection-status.voice-connection-panel.stream-text"
				>
					<span
						className={styles.streamTitle}
						data-flx="voice.voice-connection-status.voice-connection-panel.stream-title"
					>
						{title}
					</span>
					<span
						className={styles.streamDetail}
						data-flx="voice.voice-connection-status.voice-connection-panel.stream-detail"
					>
						{detailLayers.map((layer) => (
							<bdi
								key={layer.key}
								className={styles.channelLayer}
								data-active={layer.active || undefined}
								data-flx="voice.voice-connection-status.voice-connection-panel.stream-detail-layer"
							>
								{layer.value}
							</bdi>
						))}
					</span>
				</span>
				{shown.audio !== 'none' && (
					<Tooltip
						text={audioLabel}
						data-flx="voice.voice-connection-status.voice-connection-panel.stream-audio-tooltip"
					>
						<FocusRing
							offset={-2}
							data-flx="voice.voice-connection-status.voice-connection-panel.stream-audio-focus-ring"
						>
							<button
								type="button"
								className={styles.controlButton}
								onClick={onToggleAudio}
								aria-label={audioLabel}
								aria-pressed={muted}
								data-flx="voice.voice-connection-status.voice-connection-panel.stream-audio-button"
							>
								<span
									className={styles.iconSwap}
									data-flx="voice.voice-connection-status.voice-connection-panel.stream-audio-icons"
								>
									<SpeakerSimpleHighIcon
										weight="fill"
										className={styles.icon}
										data-active={!muted || undefined}
										data-flx="voice.voice-connection-status.voice-connection-panel.stream-audio-on"
									/>
									<SpeakerSimpleSlashIcon
										weight="fill"
										className={styles.icon}
										data-active={muted || undefined}
										data-flx="voice.voice-connection-status.voice-connection-panel.stream-audio-off"
									/>
								</span>
							</button>
						</FocusRing>
					</Tooltip>
				)}
				<Tooltip text={stopLabel} data-flx="voice.voice-connection-status.voice-connection-panel.stream-stop-tooltip">
					<FocusRing offset={-2} data-flx="voice.voice-connection-status.voice-connection-panel.stream-stop-focus-ring">
						<button
							type="button"
							className={styles.disconnectButton}
							onClick={onStop}
							aria-label={stopLabel}
							data-flx="voice.voice-connection-status.voice-connection-panel.stream-stop-button"
						>
							<StopCircleIcon
								weight="fill"
								className={styles.icon}
								data-flx="voice.voice-connection-status.voice-connection-panel.stream-stop-icon"
							/>
						</button>
					</FocusRing>
				</Tooltip>
			</div>
		</div>
	);
}

function SignalGlyph({view, quality}: {view: VoiceConnectionPanelView; quality: VoiceConnectionQuality | null}) {
	const lit = view.signal === 'live' || view.signal === 'stale' ? (quality?.level ?? BAR_COUNT) : 0;
	return (
		<span
			className={styles.signal}
			data-signal={view.signal}
			aria-hidden="true"
			data-flx="voice.voice-connection-status.voice-connection-panel.signal"
		>
			<span className={styles.signalBars} data-flx="voice.voice-connection-status.voice-connection-panel.signal-bars">
				{Array.from({length: BAR_COUNT}, (_, index) => (
					<span
						key={index}
						className={styles.signalBar}
						data-lit={index < lit || undefined}
						data-flx="voice.voice-connection-status.voice-connection-panel.signal-bar"
					/>
				))}
			</span>
			<WarningIcon
				weight="fill"
				className={styles.signalFailedIcon}
				data-flx="voice.voice-connection-status.voice-connection-panel.signal-failed-icon"
			/>
		</span>
	);
}

function FailureLine({failure}: {failure: VoiceConnectionPanelView['failure']}) {
	const {i18n} = useLingui();
	const layers = useCrossfadeLayers(
		failure ?? '',
		failure === null ? '' : i18n._(VOICE_CONNECTION_FAILURE_LINES[failure]),
	);
	return (
		<span
			className={styles.failureLine}
			aria-hidden="true"
			data-flx="voice.voice-connection-status.voice-connection-panel.failure-line"
		>
			{layers.map((layer) => (
				<span
					key={layer.key}
					className={styles.failureLayer}
					data-active={layer.active || undefined}
					data-flx="voice.voice-connection-status.voice-connection-panel.failure-layer"
				>
					{layer.value}
				</span>
			))}
		</span>
	);
}

export function QualityTile({
	view,
	quality,
	className,
}: {
	view: VoiceConnectionPanelView;
	quality: VoiceConnectionQuality | null;
	className?: string;
}) {
	const lit = view.signal === 'live' || view.signal === 'stale' ? (quality?.level ?? 0) : 0;
	return (
		<span
			className={clsx(styles.tile, className)}
			data-signal={view.signal}
			data-level={lit}
			data-tone={selectTone(view, quality)}
			aria-hidden="true"
			data-flx="voice.voice-connection-status.voice-connection-panel.tile"
		>
			<span className={styles.bars} data-flx="voice.voice-connection-status.voice-connection-panel.bars">
				{Array.from({length: BAR_COUNT}, (_, index) => (
					<span
						key={index}
						className={styles.bar}
						data-lit={index < lit || undefined}
						data-flx="voice.voice-connection-status.voice-connection-panel.bar"
					/>
				))}
			</span>
			<WarningIcon
				weight="fill"
				className={styles.tileFailedIcon}
				data-flx="voice.voice-connection-status.voice-connection-panel.tile-failed-icon"
			/>
		</span>
	);
}

function ChannelText({channel}: {channel: VoiceConnectionPanelChannel}) {
	if (channel.guild === null)
		return <bdi data-flx="voice.voice-connection-status.voice-connection-panel.channel-name">{channel.name}</bdi>;
	return (
		<>
			<bdi data-flx="voice.voice-connection-status.voice-connection-panel.channel-name">{channel.name}</bdi>
			{' / '}
			<bdi data-flx="voice.voice-connection-status.voice-connection-panel.guild-name">{channel.guild}</bdi>
		</>
	);
}

function ChannelLayers({
	channel,
	activeRef,
}: {
	channel: VoiceConnectionPanelChannel;
	activeRef: React.RefObject<HTMLSpanElement | null>;
}) {
	const layers = useCrossfadeLayers(channelLabel(channel), channel);
	return layers.map((layer) => (
		<span
			key={layer.key}
			ref={layer.active ? activeRef : undefined}
			className={styles.channelLayer}
			data-active={layer.active || undefined}
			aria-hidden={!layer.active || undefined}
			data-flx="voice.voice-connection-status.voice-connection-panel.channel-layer"
		>
			<ChannelText channel={layer.value} data-flx="voice.voice-connection-status.voice-connection-panel.channel-text" />
		</span>
	));
}

function ConnectionIdRow({connectionId}: {connectionId: VoiceConnectionPanelConnectionId}) {
	const Icon = connectionId.mobile ? DeviceMobileIcon : DesktopIcon;
	return (
		<div
			className={styles.connectionIdRow}
			data-active={connectionId.id !== null || undefined}
			data-flx="voice.voice-connection-status.voice-connection-panel.connection-id-row"
		>
			<Icon
				weight="bold"
				className={styles.connectionIdIcon}
				data-flx="voice.voice-connection-status.voice-connection-panel.connection-id-icon"
			/>
			<Tooltip
				text={connectionId.id ?? ''}
				position="top"
				align="center"
				data-flx="voice.voice-connection-status.voice-connection-panel.connection-id-tooltip"
			>
				<span
					className={styles.connectionIdValue}
					data-flx="voice.voice-connection-status.voice-connection-panel.connection-id-value"
				>
					{connectionId.id}
				</span>
			</Tooltip>
		</div>
	);
}

function ChannelLine({
	channel,
	onContextMenu,
}: {
	channel: VoiceConnectionPanelChannel;
	onContextMenu: (event: React.MouseEvent<HTMLElement>) => void;
}) {
	const {i18n} = useLingui();
	const label = channelLabel(channel);
	const activeRef = useRef<HTMLSpanElement | null>(null);
	const overflowing = useTextOverflow(activeRef, {content: label});
	const className = styles.channelLine;
	const layers = (
		<ChannelLayers
			channel={channel}
			activeRef={activeRef}
			data-flx="voice.voice-connection-status.voice-connection-panel.channel-layers"
		/>
	);
	if (channel.route === null) {
		return (
			<Tooltip
				text={overflowing ? label : ''}
				data-flx="voice.voice-connection-status.voice-connection-panel.channel-line-tooltip"
			>
				<span className={className} data-flx="voice.voice-connection-status.voice-connection-panel.channel-line">
					{layers}
				</span>
			</Tooltip>
		);
	}
	return (
		<Tooltip
			text={overflowing ? label : ''}
			data-flx="voice.voice-connection-status.voice-connection-panel.channel-link-tooltip"
		>
			<FocusRing offset={-2} data-flx="voice.voice-connection-status.voice-connection-panel.channel-focus-ring">
				<Link
					to={channel.route}
					className={clsx(className, styles.channelLink)}
					aria-label={i18n._(JUMP_TO_DESCRIPTOR, {channelSourceLabel: label})}
					onContextMenu={onContextMenu}
					data-flx="voice.voice-connection-status.voice-connection-panel.channel-line"
				>
					{layers}
				</Link>
			</FocusRing>
		</Tooltip>
	);
}

interface PanelIconButtonProps {
	readonly label: string;
	readonly onClick: () => void;
	readonly icon: React.ReactNode;
	readonly className: string;
	readonly slot: 'disconnect';
}

function PanelIconButton({label, onClick, icon, className, slot}: PanelIconButtonProps) {
	return (
		<Tooltip text={label} data-flx={`voice.voice-connection-status.voice-connection-panel.${slot}-tooltip`}>
			<FocusRing offset={-2} data-flx={`voice.voice-connection-status.voice-connection-panel.${slot}-focus-ring`}>
				<button
					type="button"
					className={className}
					onClick={onClick}
					aria-label={label}
					data-flx={`voice.voice-connection-status.voice-connection-panel.${slot}-button`}
				>
					{icon}
				</button>
			</FocusRing>
		</Tooltip>
	);
}

export function VoiceConnectionMediaRowPlaceholder() {
	const {i18n} = useLingui();
	return (
		<>
			<button
				type="button"
				className={styles.mediaButton}
				disabled
				aria-label={i18n._(VOICE_TURN_ON_CAMERA_DESCRIPTOR)}
				data-flx="voice.voice-connection-status.voice-connection-panel.placeholder.media-button.camera"
			>
				<CameraSlashIcon
					weight="fill"
					className={styles.mediaIcon}
					data-flx="voice.voice-connection-status.voice-connection-panel.voice-connection-media-row-placeholder.media-icon"
				/>
			</button>
			<button
				type="button"
				className={styles.mediaButton}
				disabled
				aria-label={i18n._(VOICE_SHARE_SCREEN_DESCRIPTOR)}
				data-flx="voice.voice-connection-status.voice-connection-panel.placeholder.media-button.screen-share"
			>
				<MonitorArrowUpIcon
					weight="fill"
					className={styles.mediaIcon}
					data-flx="voice.voice-connection-status.voice-connection-panel.voice-connection-media-row-placeholder.media-icon--2"
				/>
			</button>
		</>
	);
}

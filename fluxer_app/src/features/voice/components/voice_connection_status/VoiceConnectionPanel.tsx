// SPDX-License-Identifier: AGPL-3.0-or-later

import {Link} from '@app/features/platform/components/router/RouterReact';
import {FocusRingWrapper} from '@app/features/ui/components/FocusRingWrapper';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {usePopout} from '@app/features/ui/hooks/usePopout';
import {useTextOverflow} from '@app/features/ui/hooks/useTextOverflow';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {LazyVoiceDetailsPopout} from '@app/features/voice/components/LazyVoiceComponents';
import {SignalStrengthIcon} from '@app/features/voice/components/SignalStrengthIcon';
import styles from '@app/features/voice/components/VoiceConnectionStatus.module.css';
import {AudioProcessingButton} from '@app/features/voice/components/voice_connection_status/AudioProcessingButton';
import type {
	VoiceConnectionPanelLock,
	VoiceConnectionPanelStatus,
	VoiceConnectionPanelView,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import {
	VOICE_CONNECTION_CONNECTED_DESCRIPTOR,
	VOICE_CONNECTION_CONNECTING_DESCRIPTOR,
	VOICE_CONNECTION_FAILED_STATUS_DESCRIPTORS,
	VOICE_CONNECTION_RECONNECTING_DESCRIPTOR,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import {
	END_TO_END_ENCRYPTED_DESCRIPTOR,
	END_TO_END_ENCRYPTION_UNAVAILABLE_DESCRIPTOR,
} from '@app/features/voice/e2ee/DAVEVerificationMessages';
import type {LatencySignalSample} from '@app/features/voice/utils/VoiceLatencySignal';
import {
	VOICE_DISCONNECT_DESCRIPTOR,
	VOICE_SHARE_SCREEN_DESCRIPTOR,
	VOICE_TURN_ON_CAMERA_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {
	ArrowClockwiseIcon,
	CameraSlashIcon,
	DesktopIcon,
	DeviceMobileIcon,
	LockSimpleIcon,
	LockSimpleOpenIcon,
	MonitorPlayIcon,
	PhoneXIcon,
	XIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';
import {useCallback, useRef} from 'react';

const RETRY_DESCRIPTOR = msg({
	message: 'Try again',
	comment: 'Button that retries connecting to the voice channel after a failed attempt.',
	context: 'voice-connection-status',
});
const DISMISS_DESCRIPTOR = msg({
	message: 'Dismiss',
	comment: 'Button that dismisses the failed voice connection status banner.',
	context: 'voice-connection-status',
});
const PING_MS_DESCRIPTOR = msg({
	message: 'Ping: {currentLatency}ms',
	comment: 'Compact latency badge on the voice control bar. {currentLatency} is an integer millisecond count.',
});
const JUMP_TO_DESCRIPTOR = msg({
	message: 'Jump to {channelSourceLabel}',
	comment:
		'Tooltip / aria label on a button that jumps to the channel. {channelSourceLabel} is the channel or DM name.',
});

const STATUS_DESCRIPTORS = {
	quiet: null,
	connecting: VOICE_CONNECTION_CONNECTING_DESCRIPTOR,
	connected: VOICE_CONNECTION_CONNECTED_DESCRIPTOR,
	reconnecting: VOICE_CONNECTION_RECONNECTING_DESCRIPTOR,
	...VOICE_CONNECTION_FAILED_STATUS_DESCRIPTORS,
} as const satisfies Record<VoiceConnectionPanelStatus, unknown>;

const STATUS_CLASS_NAMES: Record<VoiceConnectionPanelStatus, string | null> = {
	quiet: null,
	connecting: styles.statusConnecting,
	connected: styles.statusConnected,
	reconnecting: styles.statusConnecting,
	failed: styles.statusFailed,
	noRoute: styles.statusFailed,
	unavailable: styles.statusFailed,
	stopped: styles.statusFailed,
	disconnected: styles.statusFailed,
};

export interface VoiceConnectionPanelChannel {
	readonly label: string;
	readonly route: string | null;
}

export interface VoiceConnectionPanelStage {
	readonly statusLabel: string;
	readonly speaker: boolean;
	readonly acceptInvite: React.ReactNode;
	readonly music: React.ReactNode;
}

export interface VoiceConnectionPanelProcessing {
	readonly active: boolean;
	readonly label: string;
}

export interface VoiceConnectionPanelConnectionId {
	readonly id: string;
	readonly mobile: boolean;
}

interface VoiceConnectionPanelProps {
	readonly view: VoiceConnectionPanelView;
	readonly latency: number | null;
	readonly latencyHistory: ReadonlyArray<LatencySignalSample>;
	readonly channel: VoiceConnectionPanelChannel;
	readonly processing: VoiceConnectionPanelProcessing;
	readonly mediaRow: React.ReactNode;
	readonly streaming: string | null;
	readonly directLine?: string | null;
	readonly stage: VoiceConnectionPanelStage | null;
	readonly connectionId: VoiceConnectionPanelConnectionId | null;
	readonly avatars: React.ReactNode;
	readonly onContextMenu: (event: React.MouseEvent<HTMLElement>) => void;
	readonly onOpenProcessing: () => void;
	readonly onDisconnect: () => void;
	readonly onRetry: () => void;
	readonly onDismiss: () => void;
}

function preloadDetailsPopout(): void {
	void LazyVoiceDetailsPopout.preload();
}

export function VoiceConnectionPanel({
	view,
	latency,
	latencyHistory,
	channel,
	processing,
	mediaRow,
	streaming,
	directLine = null,
	stage,
	connectionId,
	avatars,
	onContextMenu,
	onOpenProcessing,
	onDisconnect,
	onRetry,
	onDismiss,
}: VoiceConnectionPanelProps) {
	const {i18n} = useLingui();
	const {openProps: detailsPopoutProps} = usePopout('voice-details-popout');
	const statusDescriptor = STATUS_DESCRIPTORS[view.status];
	let statusText = statusDescriptor === null ? '' : i18n._(statusDescriptor);
	if (view.status === 'connected' && stage !== null) statusText = stage.statusLabel;
	const processingReserved = stage !== null && !stage.speaker;
	const statusName = [statusText, channel.label].filter((part) => part.length > 0).join(', ');
	const streamingRef = useRef<HTMLSpanElement | null>(null);
	const streamingOverflowing = useTextOverflow(streamingRef, {content: streaming ?? ''});
	const pingLabel =
		view.signal === 'live' && latency !== null ? i18n._(PING_MS_DESCRIPTOR, {currentLatency: latency}) : '';
	const renderDetails = useCallback(
		({onClose}: {onClose: () => void}) => (
			<LazyVoiceDetailsPopout
				onClose={onClose}
				data-flx="voice.voice-connection-status.voice-connection-panel.voice-details-popout"
			/>
		),
		[],
	);
	let primaryControl: React.ReactNode;
	if (view.buttons === 'failed') {
		primaryControl = (
			<PanelIconButton
				label={i18n._(RETRY_DESCRIPTOR)}
				onClick={onRetry}
				icon={
					<ArrowClockwiseIcon
						weight="bold"
						className={styles.icon}
						data-flx="voice.voice-connection-status.voice-connection-panel.icon"
					/>
				}
				slot="primary"
				data-flx="voice.voice-connection-status.voice-connection-panel.panel-icon-button.retry"
			/>
		);
	} else if (stage?.acceptInvite) {
		primaryControl = stage.acceptInvite;
	} else {
		primaryControl = (
			<span
				className={clsx(styles.controlSlot, processingReserved && styles.controlReserved)}
				aria-hidden={processingReserved ? true : undefined}
				data-flx="voice.voice-connection-status.voice-connection-panel.processing-slot"
			>
				<AudioProcessingButton
					active={processing.active}
					label={processing.label}
					onClick={onOpenProcessing}
					pressed={processing.active}
					data-flx="voice.voice-connection-status.voice-connection-panel.audio-processing-button"
				/>
			</span>
		);
	}
	return (
		<div
			className={clsx(styles.voiceConnectionContainer, stage !== null && styles.voiceConnectionContainerStage)}
			data-status={view.status}
			data-flx="voice.voice-connection-status.voice-connection-panel.container"
		>
			<div className={styles.headerRow} data-flx="voice.voice-connection-status.voice-connection-panel.header-row">
				<Tooltip text={pingLabel} data-flx="voice.voice-connection-status.voice-connection-panel.signal-tooltip">
					<div
						className={styles.signalSlot}
						data-flx="voice.voice-connection-status.voice-connection-panel.signal-slot"
					>
						<SignalStrengthIcon
							latency={view.signal === 'live' ? latency : null}
							latencyHistory={view.signal === 'live' ? latencyHistory : undefined}
							failed={view.signal === 'failed'}
							size={16}
							data-flx="voice.voice-connection-status.voice-connection-panel.signal-strength-icon"
						/>
					</div>
				</Tooltip>
				<div className={styles.textBlock} data-flx="voice.voice-connection-status.voice-connection-panel.text-block">
					<Popout
						{...detailsPopoutProps}
						position="top"
						offsetMainAxis={16}
						render={renderDetails}
						data-flx="voice.voice-connection-status.voice-connection-panel.details-popout"
					>
						<FocusRingWrapper
							focusRingOffset={-2}
							data-flx="voice.voice-connection-status.voice-connection-panel.status-focus-ring"
						>
							<button
								type="button"
								className={clsx(styles.statusButton, STATUS_CLASS_NAMES[view.status])}
								aria-label={statusName}
								aria-haspopup="dialog"
								onContextMenu={onContextMenu}
								onPointerEnter={preloadDetailsPopout}
								onFocus={preloadDetailsPopout}
								data-flx="voice.voice-connection-status.voice-connection-panel.status-button"
							>
								{statusText}
							</button>
						</FocusRingWrapper>
					</Popout>
					<ChannelLine
						channel={channel}
						onContextMenu={onContextMenu}
						data-flx="voice.voice-connection-status.voice-connection-panel.channel-line"
					/>
				</div>
				<LockSlot lock={view.lock} data-flx="voice.voice-connection-status.voice-connection-panel.lock-slot" />
				{primaryControl}
				{stage?.music}
				{view.buttons === 'failed' ? (
					<PanelIconButton
						label={i18n._(DISMISS_DESCRIPTOR)}
						onClick={onDismiss}
						icon={
							<XIcon
								weight="bold"
								className={styles.icon}
								data-flx="voice.voice-connection-status.voice-connection-panel.icon--2"
							/>
						}
						slot="secondary"
						data-flx="voice.voice-connection-status.voice-connection-panel.panel-icon-button.dismiss"
					/>
				) : (
					<PanelIconButton
						label={i18n._(VOICE_DISCONNECT_DESCRIPTOR)}
						onClick={onDisconnect}
						icon={
							<PhoneXIcon
								weight="fill"
								className={styles.icon}
								data-flx="voice.voice-connection-status.voice-connection-panel.icon--3"
							/>
						}
						slot="secondary"
						data-flx="voice.voice-connection-status.voice-connection-panel.panel-icon-button.disconnect"
					/>
				)}
			</div>
			{connectionId !== null && (
				<ConnectionIdRow
					connectionId={connectionId}
					data-flx="voice.voice-connection-status.voice-connection-panel.connection-id-row"
				/>
			)}
			{avatars !== null && (
				<div className={styles.avatarRow} data-flx="voice.voice-connection-status.voice-connection-panel.avatar-row">
					{avatars}
				</div>
			)}
			{streaming !== null && (
				<Tooltip
					text={streamingOverflowing ? streaming : ''}
					data-flx="voice.voice-connection-status.voice-connection-panel.streaming-line-tooltip"
				>
					<span
						ref={streamingRef}
						className={styles.streamingLine}
						data-flx="voice.voice-connection-status.voice-connection-panel.streaming-line"
					>
						{streaming}
					</span>
				</Tooltip>
			)}
			{directLine !== null && (
				<span
					className={styles.streamingLine}
					role="status"
					data-flx="voice.voice-connection-status.voice-connection-panel.direct-line"
				>
					{directLine}
				</span>
			)}
			<div className={styles.mediaSection} data-flx="voice.voice-connection-status.voice-connection-panel.media-row">
				{mediaRow}
			</div>
		</div>
	);
}

function ConnectionIdRow({connectionId}: {connectionId: VoiceConnectionPanelConnectionId}) {
	const Icon = connectionId.mobile ? DeviceMobileIcon : DesktopIcon;
	return (
		<div
			className={styles.connectionIdRow}
			data-flx="voice.voice-connection-status.voice-connection-panel.connection-id-row"
		>
			<Icon
				weight="bold"
				className={styles.connectionIdIcon}
				data-flx="voice.voice-connection-status.voice-connection-panel.connection-id-icon"
			/>
			<Tooltip
				text={connectionId.id}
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
	const labelRef = useRef<HTMLSpanElement | null>(null);
	const linkRef = useRef<HTMLAnchorElement | null>(null);
	const labelOverflowing = useTextOverflow(labelRef, {content: channel.label});
	const linkOverflowing = useTextOverflow(linkRef, {content: channel.label});
	if (channel.route === null) {
		return (
			<Tooltip
				text={labelOverflowing ? channel.label : ''}
				data-flx="voice.voice-connection-status.voice-connection-panel.channel-line-tooltip"
			>
				<span
					ref={labelRef}
					className={styles.channelSourceLink}
					data-flx="voice.voice-connection-status.voice-connection-panel.channel-line"
				>
					{channel.label}
				</span>
			</Tooltip>
		);
	}
	return (
		<Tooltip
			text={linkOverflowing ? channel.label : ''}
			data-flx="voice.voice-connection-status.voice-connection-panel.channel-link-tooltip"
		>
			<FocusRing offset={-2} data-flx="voice.voice-connection-status.voice-connection-panel.channel-focus-ring">
				<Link
					ref={linkRef}
					to={channel.route}
					className={styles.channelSourceLink}
					aria-label={i18n._(JUMP_TO_DESCRIPTOR, {channelSourceLabel: channel.label})}
					onContextMenu={onContextMenu}
					data-flx="voice.voice-connection-status.voice-connection-panel.channel-line"
				>
					{channel.label}
				</Link>
			</FocusRing>
		</Tooltip>
	);
}

function LockSlot({lock}: {lock: VoiceConnectionPanelLock}) {
	const {i18n} = useLingui();
	if (lock === 'none') {
		return (
			<span
				className={styles.lockSlot}
				aria-hidden="true"
				data-flx="voice.voice-connection-status.voice-connection-panel.lock-slot"
			/>
		);
	}
	const label = i18n._(
		lock === 'encrypted' ? END_TO_END_ENCRYPTED_DESCRIPTOR : END_TO_END_ENCRYPTION_UNAVAILABLE_DESCRIPTOR,
	);
	const Icon = lock === 'encrypted' ? LockSimpleIcon : LockSimpleOpenIcon;
	return (
		<Tooltip text={label} data-flx="voice.voice-connection-status.voice-connection-panel.lock-tooltip">
			<span
				className={clsx(styles.lockSlot, lock === 'encrypted' ? styles.lockEncrypted : styles.lockUnavailable)}
				role="img"
				aria-label={label}
				data-flx="voice.voice-connection-status.voice-connection-panel.lock-slot"
			>
				<Icon
					weight="fill"
					className={styles.panelLockIcon}
					data-flx="voice.voice-connection-status.voice-connection-panel.lock-slot.panel-lock-icon"
				/>
			</span>
		</Tooltip>
	);
}

interface PanelIconButtonProps {
	readonly label: string;
	readonly onClick: () => void;
	readonly icon: React.ReactNode;
	readonly slot: 'primary' | 'secondary';
}

function PanelIconButton({label, onClick, icon, slot}: PanelIconButtonProps) {
	return (
		<Tooltip text={label} data-flx={`voice.voice-connection-status.voice-connection-panel.${slot}-tooltip`}>
			<FocusRing offset={-2} data-flx={`voice.voice-connection-status.voice-connection-panel.${slot}-focus-ring`}>
				<button
					type="button"
					className={styles.controlButton}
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
				data-flx="voice.voice-connection-status.voice-connection-panel.camera-placeholder"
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
				data-flx="voice.voice-connection-status.voice-connection-panel.screen-placeholder"
			>
				<MonitorPlayIcon
					weight="fill"
					className={styles.mediaIcon}
					data-flx="voice.voice-connection-status.voice-connection-panel.voice-connection-media-row-placeholder.media-icon--2"
				/>
			</button>
		</>
	);
}

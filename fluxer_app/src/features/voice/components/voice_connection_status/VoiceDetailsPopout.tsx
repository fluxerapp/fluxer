// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	BACK_DESCRIPTOR,
	CLOSE_DESCRIPTOR,
	COPIED_DESCRIPTOR,
	TRY_AGAIN_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {getPushToTalkHint} from '@app/features/input/utils/PushToTalkHint';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as PopoutCommands from '@app/features/ui/commands/PopoutCommands';
import {HeadphonesSlashIcon} from '@app/features/ui/components/icons/HeadphonesSlashIcon';
import {Scroller} from '@app/features/ui/components/Scroller';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {usePrefersReducedMotion} from '@app/features/ui/hooks/usePrefersReducedMotion';
import {useScrollEdgeHint} from '@app/features/ui/hooks/useScrollEdgeHint';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {writeVoiceDiagnosticsToClipboard} from '@app/features/voice/commands/VoiceDiagnosticsCommands';
import {
	formatActiveScreenShareLabel,
	readActiveScreenShareLabel,
} from '@app/features/voice/components/ActiveScreenShareLabel';
import {withVoiceRoomScope} from '@app/features/voice/components/VoiceRoomScope';
import {openAudioProcessingModal} from '@app/features/voice/components/voice_connection_status/AudioProcessingButton';
import {
	formatMilliseconds,
	getAudioProcessingDetail,
	useDwellValue,
} from '@app/features/voice/components/voice_connection_status/shared';
import {VoiceConnectionCard} from '@app/features/voice/components/voice_connection_status/VoiceConnectionCard';
import {
	selectPanelDisplayKey,
	selectTone,
	VOICE_PANEL_DWELL_CLOCK,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanel';
import {selectVoiceConnectionPanelView} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import {
	MUTE_STREAM_AUDIO_DESCRIPTOR,
	UNMUTE_STREAM_AUDIO_DESCRIPTOR,
	voiceDirectLabelDescriptor,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import styles from '@app/features/voice/components/voice_connection_status/VoiceDetailsPopout.module.css';
import {VoiceDirectControls} from '@app/features/voice/components/voice_connection_status/VoiceDirectControls';
import {VoiceHealthSummary} from '@app/features/voice/components/voice_connection_status/VoiceHealthSummary';
import {VoicePrivacySection} from '@app/features/voice/components/voice_connection_status/VoicePrivacySection';
import {
	QUALITY_TAB_DESCRIPTOR,
	VoiceQualityTab,
} from '@app/features/voice/components/voice_connection_status/VoiceQualityTab';
import {
	END_TO_END_ENCRYPTED_DESCRIPTOR,
	PRIVACY_DESCRIPTOR,
	SETTING_UP_ENCRYPTION_DESCRIPTOR,
} from '@app/features/voice/e2ee/DAVEVerificationMessages';
import {
	activeFluxerVoiceQualityLimits,
	fluxerVoicePrivacy,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import {isPushToTalkActiveFromAppState} from '@app/features/voice/engine/VoiceAudioControls';
import {isSameVoiceCallTarget} from '@app/features/voice/engine/VoiceCallSlot';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {useFluxerVoiceDirect, useFluxerVoicePrivacySnapshot} from '@app/features/voice/hooks/useFluxerVoicePrivacy';
import {useVoiceConnectionQualityHold} from '@app/features/voice/hooks/useVoiceConnectionQualityHold';
import VoiceCallRegions from '@app/features/voice/state/VoiceCallRegions';
import {
	readLiveVoiceConnectionQuality,
	voiceQualityHoldKey,
} from '@app/features/voice/state/VoiceConnectionQualityHold';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {
	type LocalStreamAudioState,
	type LocalStreams,
	selectLocalStreams,
	toggleLocalStreamAudio,
} from '@app/features/voice/utils/LocalStreamAudio';
import {readEffectiveNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionRuntime';
import {collectVoiceCallDiagnostics} from '@app/features/voice/utils/VoiceCallDiagnostics';
import {
	getVoiceDeafenedByModeratorsStatusLabel,
	VOICE_MUTED_BY_MODERATORS_DESCRIPTOR,
	VOICE_SHARE_SCREEN_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {selectVoicePrioritySpeaker} from '@app/features/voice/utils/VoicePrioritySpeaker';
import {getActiveVoiceProcessingMode} from '@app/features/voice/utils/VoiceProcessingProfile';
import {selectVoiceStageRole} from '@app/features/voice/utils/VoiceStageRole';
import type {ParticipantKey} from '@fluxer/voice_client';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg, plural} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {
	ArrowClockwiseIcon,
	CameraIcon,
	CaretLeftIcon,
	CaretRightIcon,
	CheckIcon,
	CopyIcon,
	GaugeIcon,
	KeyboardIcon,
	LockSimpleIcon,
	LockSimpleOpenIcon,
	MegaphoneSimpleIcon,
	MicrophoneIcon,
	MicrophoneSlashIcon,
	MonitorArrowUpIcon,
	ShieldCheckIcon,
	SpeakerSimpleHighIcon,
	SpeakerSimpleSlashIcon,
	WaveformIcon,
	XIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {cloneElement, useEffect, useLayoutEffect, useRef, useState} from 'react';

const logger = new Logger('VoiceDetailsPopout');

const AUDIO_SECTION_DESCRIPTOR = msg({
	message: 'Audio',
	comment:
		'Section heading in the voice connection details popout. Holds the microphone processing and input mode rows.',
});
const AUDIO_PROCESSING_DESCRIPTOR = msg({
	message: 'Audio processing',
	comment:
		'Row in the voice connection details popout that opens the microphone processing options, such as noise suppression. The current profile is shown under it.',
});
const PUSH_TO_TALK_DESCRIPTOR = msg({
	message: 'Push to talk',
	comment:
		'Row in the voice connection details popout when your microphone only sends while you hold the push to talk key.',
});
const PUSH_TO_TALK_HOLD_DESCRIPTOR = msg({
	message: 'Hold {pushToTalkHint} to talk',
	comment:
		'Shown under the Push to talk row in the voice connection details popout. {pushToTalkHint} is the key the person set, such as F or Ctrl+Space.',
});
const PUSH_TO_TALK_HOLD_ANY_KEY_DESCRIPTOR = msg({
	message: 'Hold your push to talk key to talk',
	comment:
		'Shown under the Push to talk row in the voice connection details popout when the key has no name to show, for example when the desktop assigns it.',
});
const ALONE_DETAIL_DESCRIPTOR = msg({
	message: 'No one else is here yet',
	comment:
		'Detail under the end-to-end encrypted row in the voice connection details popout while you are the only one in the call.',
});
const E2EE_OFF_DESCRIPTOR = msg({
	message: 'Not end-to-end encrypted',
	comment:
		'Row in the voice connection details popout when someone in the call cannot use end-to-end encryption. Opens the privacy view with the details. Keep it short.',
});
const VOICE_ACTIVITY_DESCRIPTOR = msg({
	message: 'Voice activity',
	comment: 'Row in the voice connection details popout when your microphone sends whenever it hears you speak.',
});
const VOICE_ACTIVITY_DETAIL_DESCRIPTOR = msg({
	message: 'Sends when you speak',
	comment: 'Shown under the Voice activity row in the voice connection details popout. Keep it short.',
});
const QUALITY_LIMITS_DESCRIPTOR = msg({
	message: 'Video quality limits',
	comment:
		'Row in the voice connection details popout that opens the video and audio quality the voice service allows right now.',
});
const SELF_MUTED_DETAIL_DESCRIPTOR = msg({
	message: 'Your microphone is muted',
	comment:
		'Shown under the input mode row in the voice connection details popout while you muted yourself, so nothing is sent. Keep it short.',
});
const SELF_DEAFENED_DETAIL_DESCRIPTOR = msg({
	message: 'You are deafened and muted',
	comment:
		'Shown under the input mode row in the voice connection details popout while you deafened yourself, so you hear nothing and send nothing. Keep it short.',
});
const MODERATOR_MUTED_DETAIL_DESCRIPTOR = msg({
	message: 'Others cannot hear you until a moderator unmutes you',
	comment: 'Shown under the Muted by moderators row in the voice connection details popout. Keep it short.',
});
const MODERATOR_DEAFENED_DETAIL_DESCRIPTOR = msg({
	message: 'You cannot hear or speak until a moderator lets you',
	comment: 'Shown under the deafened by moderators row in the voice connection details popout. Keep it short.',
});
const PRIORITY_SPEAKER_DESCRIPTOR = msg({
	message: 'Priority speaker',
	comment:
		'Row in the voice connection details popout when you may use priority speaker. While you hold its key, other people sound quieter to everyone.',
});
const PRIORITY_SPEAKER_ACTIVE_DESCRIPTOR = msg({
	message: 'On, other people sound quieter',
	comment:
		'Shown under the Priority speaker row in the voice connection details popout while you hold the priority speaker key. Keep it short.',
});
const PRIORITY_SPEAKER_AVAILABLE_DESCRIPTOR = msg({
	message: 'Hold your priority speaker key to talk over others',
	comment:
		'Shown under the Priority speaker row in the voice connection details popout when you may use priority speaker but are not holding its key. Keep it short.',
});
const STREAMS_SECTION_DESCRIPTOR = msg({
	message: 'Your streams',
	comment:
		'Section heading in the voice connection details popout. Lists what you share in the call right now, such as your screen and your camera.',
});
const CAMERA_ROW_DESCRIPTOR = msg({
	message: 'Camera',
	comment: 'Row in the voice connection details popout while your camera is on in the call.',
});
const CAMERA_ON_DETAIL_DESCRIPTOR = msg({
	message: 'Everyone in the call can see you',
	comment: 'Shown under the Camera row in the voice connection details popout while your camera is on. Keep it short.',
});
const STREAM_AUDIO_SHARED_DESCRIPTOR = msg({
	message: 'Sharing audio',
	comment:
		'Shown under your screen share row in the voice connection details popout when the share includes its sound. Keep it short.',
});
const STREAM_AUDIO_MUTED_DESCRIPTOR = msg({
	message: 'Audio muted',
	comment:
		'Shown under your screen share row in the voice connection details popout when the share has sound but you muted it for everyone. Keep it short.',
});
const STREAM_AUDIO_NONE_DESCRIPTOR = msg({
	message: 'No audio',
	comment:
		'Shown under your screen share row in the voice connection details popout when the share has no sound. Keep it short.',
	context: 'voice-details-stream-audio',
});
const COPY_VOICE_DIAGNOSTICS_DESCRIPTOR = msg({
	message: 'Copy voice diagnostics',
	comment:
		'Button in the voice connection details popout. Copies every connection detail as JSON for a bug report or support request.',
});

type DetailsView = 'main' | 'privacy' | 'quality';

const VIEW_EXIT_MS = 200;
const REDUCED_EXIT_MS = 120;
const COPIED_FEEDBACK_MS = 2000;

function retry(): void {
	void VoiceRuntime.retryFailedVoiceConnection();
}

async function copyDiagnostics(): Promise<void> {
	try {
		await writeVoiceDiagnosticsToClipboard();
	} catch (error) {
		logger.warn('Failed to copy voice diagnostics', error);
		throw error;
	}
}

function usePresence(shown: boolean): {readonly mounted: boolean; readonly enter: boolean} {
	const reducedMotion = usePrefersReducedMotion();
	const [mounted, setMounted] = useState(shown);
	const [enter, setEnter] = useState(false);
	if (shown && !mounted) {
		setMounted(true);
		setEnter(true);
	}
	useEffect(() => {
		if (shown || !mounted) return;
		const timer = window.setTimeout(() => setMounted(false), reducedMotion ? REDUCED_EXIT_MS : VIEW_EXIT_MS);
		return () => window.clearTimeout(timer);
	}, [shown, mounted, reducedMotion]);
	return {mounted: shown || mounted, enter};
}

function useCopyDiagnostics(): {readonly copied: boolean; readonly copy: () => void} {
	const [copied, setCopied] = useState(false);
	const busyRef = useRef(false);
	const resetRef = useRef<number | null>(null);
	useEffect(
		() => () => {
			if (resetRef.current !== null) window.clearTimeout(resetRef.current);
		},
		[],
	);
	const copy = () => {
		if (busyRef.current) return;
		busyRef.current = true;
		copyDiagnostics().then(
			() => {
				busyRef.current = false;
				setCopied(true);
				if (resetRef.current !== null) window.clearTimeout(resetRef.current);
				resetRef.current = window.setTimeout(() => setCopied(false), COPIED_FEEDBACK_MS);
			},
			() => {
				busyRef.current = false;
			},
		);
	};
	return {copied, copy};
}

function CopyDiagnosticsButton({i18n, copied, onCopy}: {i18n: I18n; copied: boolean; onCopy: () => void}) {
	const label = i18n._(copied ? COPIED_DESCRIPTOR : COPY_VOICE_DIAGNOSTICS_DESCRIPTOR);
	return (
		<Tooltip text={label} data-flx="voice.voice-details-popout.copy-tooltip">
			<FocusRing offset={-2} data-flx="voice.voice-details-popout.copy-focus-ring">
				<button
					type="button"
					className={styles.iconButton}
					onClick={onCopy}
					aria-label={label}
					data-copied={copied || undefined}
					data-flx="voice.voice-details-popout.copy-diagnostics"
				>
					<CopyIcon
						weight="bold"
						className={styles.iconButtonGlyph}
						data-active={!copied || undefined}
						data-flx="voice.voice-details-popout.copy-icon"
					/>
					<CheckIcon
						weight="bold"
						className={clsx(styles.iconButtonGlyph, styles.copiedGlyph)}
						data-active={copied || undefined}
						data-flx="voice.voice-details-popout.copied-icon"
					/>
				</button>
			</FocusRing>
		</Tooltip>
	);
}

function FailureAction({
	i18n,
	retry: showRetry,
	copied,
	onCopy,
}: {
	i18n: I18n;
	retry: boolean;
	copied: boolean;
	onCopy: () => void;
}) {
	if (showRetry) {
		return (
			<FocusRing offset={-2} data-flx="voice.voice-details-popout.retry-focus-ring">
				<button
					type="button"
					className={styles.calloutButton}
					data-primary={true}
					onClick={retry}
					data-flx="voice.voice-details-popout.retry"
				>
					<ArrowClockwiseIcon
						weight="bold"
						className={styles.calloutIcon}
						data-flx="voice.voice-details-popout.retry-icon"
					/>
					{i18n._(TRY_AGAIN_DESCRIPTOR)}
				</button>
			</FocusRing>
		);
	}
	return (
		<FocusRing offset={-2} data-flx="voice.voice-details-popout.callout-copy-focus-ring">
			<button
				type="button"
				className={styles.calloutButton}
				onClick={onCopy}
				data-copied={copied || undefined}
				data-flx="voice.voice-details-popout.callout-copy"
			>
				<span className={styles.calloutIconSwap} data-flx="voice.voice-details-popout.callout-copy-icons">
					<CopyIcon
						weight="bold"
						className={styles.calloutIcon}
						data-active={!copied || undefined}
						data-flx="voice.voice-details-popout.callout-copy-icon"
					/>
					<CheckIcon
						weight="bold"
						className={clsx(styles.calloutIcon, styles.copiedGlyph)}
						data-active={copied || undefined}
						data-flx="voice.voice-details-popout.callout-copied-icon"
					/>
				</span>
				{i18n._(copied ? COPIED_DESCRIPTOR : COPY_VOICE_DIAGNOSTICS_DESCRIPTOR)}
			</button>
		</FocusRing>
	);
}

interface RowProps {
	readonly icon: React.ReactNode;
	readonly label: string;
	readonly detail: string | null;
	readonly tone?: 'good' | 'warning' | null;
	readonly onClick?: () => void;
	readonly action?: React.ReactNode;
	readonly kind: string;
}

function Row({icon, label, detail, tone = null, onClick, action, kind}: RowProps) {
	const content = (
		<>
			<span className={styles.rowIcon} data-tone={tone ?? undefined} data-flx="voice.voice-details-popout.row-icon">
				{icon}
			</span>
			<span className={styles.rowText} data-flx="voice.voice-details-popout.row-text">
				<span className={styles.rowLabel} data-flx="voice.voice-details-popout.row-label">
					{label}
				</span>
				{detail !== null && (
					<span className={styles.rowDetail} data-flx="voice.voice-details-popout.row-detail">
						{detail}
					</span>
				)}
			</span>
			{action}
			{onClick !== undefined && (
				<CaretRightIcon
					weight="bold"
					className={styles.rowChevron}
					aria-hidden="true"
					data-flx="voice.voice-details-popout.row-chevron"
				/>
			)}
		</>
	);
	if (onClick === undefined) {
		return (
			<div className={styles.row} data-flx={`voice.voice-details-popout.row.${kind}`}>
				{content}
			</div>
		);
	}
	return (
		<FocusRing offset={-2} data-flx={`voice.voice-details-popout.row-focus-ring.${kind}`}>
			<button
				type="button"
				className={clsx(styles.row, styles.rowButton)}
				onClick={onClick}
				data-flx={`voice.voice-details-popout.row.${kind}`}
			>
				{content}
			</button>
		</FocusRing>
	);
}

function SubviewHeader({title, onBack, i18n}: {title: string; onBack: () => void; i18n: I18n}) {
	return (
		<div className={styles.subviewHeader} data-flx="voice.voice-details-popout.subview-header">
			<FocusRing offset={-2} data-flx="voice.voice-details-popout.back-focus-ring">
				<button
					type="button"
					className={styles.backButton}
					onClick={onBack}
					aria-label={i18n._(BACK_DESCRIPTOR)}
					data-flx="voice.voice-details-popout.back"
				>
					<CaretLeftIcon weight="bold" className={styles.backIcon} data-flx="voice.voice-details-popout.back-icon" />
					<span className={styles.subviewTitle} data-flx="voice.voice-details-popout.subview-title">
						{title}
					</span>
				</button>
			</FocusRing>
		</div>
	);
}

function StreamAudioToggle({i18n, muted}: {i18n: I18n; muted: boolean}) {
	const label = i18n._(muted ? UNMUTE_STREAM_AUDIO_DESCRIPTOR : MUTE_STREAM_AUDIO_DESCRIPTOR);
	return (
		<Tooltip text={label} data-flx="voice.voice-details-popout.stream-audio-tooltip">
			<FocusRing offset={-2} data-flx="voice.voice-details-popout.stream-audio-focus-ring">
				<button
					type="button"
					className={styles.iconButton}
					onClick={toggleLocalStreamAudio}
					aria-label={label}
					aria-pressed={muted}
					data-flx="voice.voice-details-popout.stream-audio-toggle"
				>
					<SpeakerSimpleHighIcon
						weight="fill"
						className={styles.iconButtonGlyph}
						data-active={!muted || undefined}
						data-flx="voice.voice-details-popout.stream-audio-on-icon"
					/>
					<SpeakerSimpleSlashIcon
						weight="fill"
						className={styles.iconButtonGlyph}
						data-active={muted || undefined}
						data-flx="voice.voice-details-popout.stream-audio-off-icon"
					/>
				</button>
			</FocusRing>
		</Tooltip>
	);
}

const STREAM_AUDIO_DETAILS: Record<LocalStreamAudioState, MessageDescriptor> = {
	shared: STREAM_AUDIO_SHARED_DESCRIPTOR,
	muted: STREAM_AUDIO_MUTED_DESCRIPTOR,
	none: STREAM_AUDIO_NONE_DESCRIPTOR,
};

function StreamRowPresence({shown, children}: {shown: boolean; children: React.ReactNode}) {
	const presence = usePresence(shown);
	const lastRef = useRef<React.ReactNode>(children);
	if (shown) lastRef.current = children;
	if (!presence.mounted) return null;
	return (
		<div
			className={styles.presence}
			data-enter={presence.enter || undefined}
			data-leaving={!shown || undefined}
			inert={!shown}
			data-flx="voice.voice-details-popout.stream-row-presence"
		>
			<div className={styles.presenceBody} data-flx="voice.voice-details-popout.stream-row-body">
				{shown ? children : lastRef.current}
			</div>
		</div>
	);
}

function StreamsCard({i18n, streams}: {i18n: I18n; streams: LocalStreams}) {
	const screenLabel = streams.screen ? formatActiveScreenShareLabel(i18n, readActiveScreenShareLabel()) : null;
	return (
		<section className={styles.card} data-flx="voice.voice-details-popout.streams-card">
			<div className={styles.cardHead} data-flx="voice.voice-details-popout.streams-head">
				<h3 className={styles.cardTitle} data-flx="voice.voice-details-popout.streams-title">
					{i18n._(STREAMS_SECTION_DESCRIPTOR)}
				</h3>
			</div>
			<div className={styles.rows} data-flx="voice.voice-details-popout.streams-rows">
				<StreamRowPresence shown={streams.screen} data-flx="voice.voice-details-popout.screen-presence">
					<Row
						icon={<MonitorArrowUpIcon weight="fill" data-flx="voice.voice-details-popout.screen-icon" />}
						label={screenLabel ?? i18n._(VOICE_SHARE_SCREEN_DESCRIPTOR)}
						detail={i18n._(STREAM_AUDIO_DETAILS[streams.audio])}
						tone="good"
						action={
							streams.audio === 'none' ? undefined : (
								<StreamAudioToggle
									i18n={i18n}
									muted={streams.audio === 'muted'}
									data-flx="voice.voice-details-popout.stream-audio"
								/>
							)
						}
						kind="screen"
						data-flx="voice.voice-details-popout.screen-row"
					/>
				</StreamRowPresence>
				<StreamRowPresence shown={streams.camera} data-flx="voice.voice-details-popout.camera-presence">
					<Row
						icon={<CameraIcon weight="fill" data-flx="voice.voice-details-popout.camera-icon" />}
						label={i18n._(CAMERA_ROW_DESCRIPTOR)}
						detail={i18n._(CAMERA_ON_DETAIL_DESCRIPTOR)}
						tone="good"
						kind="camera"
						data-flx="voice.voice-details-popout.camera-row"
					/>
				</StreamRowPresence>
			</div>
		</section>
	);
}

interface VoiceDetailsPopoutProps {
	onClose?: () => void;
	hideHeader?: boolean;
	openOnPrivacy?: boolean;
	focusStream?: ParticipantKey | null;
}

const VoiceDetailsPopoutUnscoped = observer((props: VoiceDetailsPopoutProps) => {
	const {onClose, hideHeader = false, openOnPrivacy = false, focusStream = null} = props;
	const {i18n} = useLingui();
	useMediaEngineVersion();
	const [selectedView, setSelectedView] = useState<DetailsView>(openOnPrivacy ? 'privacy' : 'main');
	const privacy = fluxerVoicePrivacy(VoiceRuntime.room);
	const snapshot = useFluxerVoicePrivacySnapshot(privacy);
	const qualityLimits = activeFluxerVoiceQualityLimits();
	const call = collectVoiceCallDiagnostics();
	if ((selectedView === 'privacy' && privacy === null) || (selectedView === 'quality' && qualityLimits === null)) {
		setSelectedView('main');
	}
	const view: DetailsView =
		(selectedView === 'privacy' && privacy === null) || (selectedView === 'quality' && qualityLimits === null)
			? 'main'
			: selectedView;
	const privacyMounted = usePresence(view === 'privacy').mounted;
	const qualityMounted = usePresence(view === 'quality').mounted;
	const mainViewRef = useRef<HTMLDivElement | null>(null);
	useScrollEdgeHint(mainViewRef);
	const lastPrivacyRef = useRef(privacy);
	if (privacy !== null) lastPrivacyRef.current = privacy;
	const lastQualityLimitsRef = useRef(qualityLimits);
	if (qualityLimits !== null) lastQualityLimitsRef.current = qualityLimits;
	const shownPrivacy = privacyMounted ? (privacy ?? lastPrivacyRef.current) : null;
	const shownQualityLimits = qualityMounted ? (qualityLimits ?? lastQualityLimitsRef.current) : null;
	const {copied, copy} = useCopyDiagnostics();
	const [settled, setSettled] = useState(false);
	useEffect(() => {
		const frame = window.requestAnimationFrame(() => setSettled(true));
		return () => window.cancelAnimationFrame(frame);
	}, []);
	const channelId = call.channelId;
	useEffect(() => {
		if (channelId !== null) VoiceCallRegions.prefetch(channelId);
	}, [channelId]);
	const handleClose = () => {
		if (onClose) {
			onClose();
			return;
		}
		PopoutCommands.close();
	};
	const target = VoiceRuntime.panelTarget;
	const presentation = VoiceRuntime.presentation;
	const targetIsCurrent = target !== null && isSameVoiceCallTarget(presentation.target, target);
	const livePanelView = selectVoiceConnectionPanelView({
		presentation,
		targetIsCurrent,
		audible: VoiceRuntime.audibleInput,
	});
	const liveQuality = useVoiceConnectionQualityHold(
		target !== null && targetIsCurrent ? voiceQualityHoldKey(presentation.attemptId, target.channelId) : null,
		livePanelView.signal === 'live' ? readLiveVoiceConnectionQuality() : null,
		livePanelView.signal === 'live',
	);
	const liveStageRole = target === null ? null : selectVoiceStageRole(target.channelId);
	const shown = useDwellValue(
		selectPanelDisplayKey(livePanelView, liveQuality, liveStageRole),
		{view: livePanelView, quality: liveQuality, stageRole: liveStageRole},
		VOICE_PANEL_DWELL_CLOCK,
	);
	const {view: panelView, quality} = shown.value;
	const live = panelView.signal === 'live';
	const direct = useFluxerVoiceDirect();
	const directLabel =
		live && direct !== null && direct.mode !== 'hosted' ? i18n._(voiceDirectLabelDescriptor(direct)) : null;
	const processingMode = getActiveVoiceProcessingMode(VoiceSettings);
	const pushToTalk = isPushToTalkActiveFromAppState();
	const pushToTalkHint = pushToTalk ? getPushToTalkHint(i18n) : null;
	let inputDetail = i18n._(VOICE_ACTIVITY_DETAIL_DESCRIPTOR);
	if (pushToTalk) {
		inputDetail =
			pushToTalkHint === null
				? i18n._(PUSH_TO_TALK_HOLD_ANY_KEY_DESCRIPTOR)
				: i18n._(PUSH_TO_TALK_HOLD_DESCRIPTOR, {pushToTalkHint});
	}
	const voiceState = VoiceRuntime.engine?.getCurrentUserVoiceState() ?? null;
	let inputLabel = i18n._(pushToTalk ? PUSH_TO_TALK_DESCRIPTOR : VOICE_ACTIVITY_DESCRIPTOR);
	let inputIcon: React.ReactNode = pushToTalk ? (
		<KeyboardIcon weight="bold" data-flx="voice.voice-details-popout.input-icon.ptt" />
	) : (
		<MicrophoneIcon weight="bold" data-flx="voice.voice-details-popout.input-icon.vad" />
	);
	let inputTone: 'warning' | null = null;
	if (voiceState?.deaf) {
		inputLabel = getVoiceDeafenedByModeratorsStatusLabel(i18n, true);
		inputDetail = i18n._(MODERATOR_DEAFENED_DETAIL_DESCRIPTOR);
		inputIcon = <HeadphonesSlashIcon weight="fill" data-flx="voice.voice-details-popout.input-icon.deaf" />;
		inputTone = 'warning';
	} else if (voiceState?.mute) {
		inputLabel = i18n._(VOICE_MUTED_BY_MODERATORS_DESCRIPTOR);
		inputDetail = i18n._(MODERATOR_MUTED_DETAIL_DESCRIPTOR);
		inputIcon = <MicrophoneSlashIcon weight="fill" data-flx="voice.voice-details-popout.input-icon.mute" />;
		inputTone = 'warning';
	} else if (voiceState?.self_deaf) {
		inputDetail = i18n._(SELF_DEAFENED_DETAIL_DESCRIPTOR);
		inputIcon = <HeadphonesSlashIcon weight="fill" data-flx="voice.voice-details-popout.input-icon.self-deaf" />;
	} else if (voiceState?.self_mute) {
		inputDetail = i18n._(SELF_MUTED_DETAIL_DESCRIPTOR);
		inputIcon = <MicrophoneSlashIcon weight="fill" data-flx="voice.voice-details-popout.input-icon.self-mute" />;
	}
	const priority = selectVoicePrioritySpeaker(target?.channelId ?? null);
	const streams = selectLocalStreams();
	const streaming = streams.screen || streams.camera;
	const lastStreamsRef = useRef(streams);
	if (streaming) lastStreamsRef.current = streams;
	const streamsPresence = usePresence(streaming);
	const peers = snapshot?.peers ?? [];
	const verifiedCount = peers.filter((peer) => peer.verified).length;
	const e2eeUnavailable = panelView.lock === 'unavailable';
	const alone = snapshot?.alone === true && !e2eeUnavailable;
	const keyed = snapshot?.keyed === true && !e2eeUnavailable && !alone;
	let privacyLabel = i18n._(SETTING_UP_ENCRYPTION_DESCRIPTOR);
	if (e2eeUnavailable) privacyLabel = i18n._(E2EE_OFF_DESCRIPTOR);
	else if (keyed || alone) privacyLabel = i18n._(END_TO_END_ENCRYPTED_DESCRIPTOR);
	let privacyDetail: string | null = alone ? i18n._(ALONE_DETAIL_DESCRIPTOR) : null;
	if (keyed && peers.length > 0) {
		privacyDetail = plural(
			{count: peers.length},
			{
				one: `${verifiedCount} of # person verified`,
				other: `${verifiedCount} of # people verified`,
			},
		);
	}
	let PrivacyIcon = LockSimpleIcon;
	if (e2eeUnavailable) PrivacyIcon = LockSimpleOpenIcon;
	else if (keyed && peers.length > 0 && verifiedCount === peers.length) PrivacyIcon = ShieldCheckIcon;
	let privacyTone: 'good' | 'warning' | null = null;
	if (e2eeUnavailable) privacyTone = 'warning';
	else if (keyed || alone) privacyTone = 'good';
	const backToMain = () => setSelectedView('main');
	const privacyCard =
		privacy === null ? null : (
			<section className={styles.card} data-flx="voice.voice-details-popout.privacy-card">
				<div className={styles.cardHead} data-flx="voice.voice-details-popout.privacy-head">
					<h3 className={styles.cardTitle} data-flx="voice.voice-details-popout.privacy-title">
						{i18n._(PRIVACY_DESCRIPTOR)}
					</h3>
				</div>
				<div className={styles.rows} data-flx="voice.voice-details-popout.privacy-rows">
					<Row
						icon={<PrivacyIcon weight="fill" data-flx="voice.voice-details-popout.privacy-icon" />}
						label={privacyLabel}
						detail={privacyDetail}
						tone={privacyTone}
						onClick={() => setSelectedView('privacy')}
						kind="privacy"
						data-flx="voice.voice-details-popout.privacy-row"
					/>
				</div>
			</section>
		);
	const lastPrivacyCardRef = useRef(privacyCard);
	if (privacyCard !== null) lastPrivacyCardRef.current = privacyCard;
	const privacyCardPresence = usePresence(privacyCard !== null);
	const qualityRowPresence = usePresence(qualityLimits !== null);
	const frozenRef = useRef<React.ReactElement<{inert?: boolean}> | null>(null);
	const popoutRef = useRef<HTMLDivElement | null>(null);
	useLayoutEffect(() => {
		const element = popoutRef.current;
		if (element !== null) element.style.maxHeight = getComputedStyle(element).maxHeight;
	}, []);
	if (target === null && frozenRef.current !== null) return cloneElement(frozenRef.current, {inert: true});
	const popout = (
		<div
			ref={popoutRef}
			className={clsx(styles.popout, hideHeader && styles.sheet)}
			tabIndex={-1}
			data-autofocus={true}
			data-tab={view}
			data-view={view}
			data-tone={selectTone(panelView, quality)}
			data-mounted={settled || undefined}
			data-flx="voice.voice-details-popout.popout"
		>
			<VoiceHealthSummary
				view={panelView}
				quality={quality}
				formatPing={(ms) => formatMilliseconds(ms, i18n.locale)}
				trailing={
					<>
						<CopyDiagnosticsButton
							i18n={i18n}
							copied={copied}
							onCopy={copy}
							data-flx="voice.voice-details-popout.copy-button"
						/>
						{!hideHeader && (
							<FocusRing offset={-2} data-flx="voice.voice-details-popout.close-focus-ring">
								<button
									type="button"
									className={styles.iconButton}
									onClick={handleClose}
									aria-label={i18n._(CLOSE_DESCRIPTOR)}
									data-flx="voice.voice-details-popout.close-button"
								>
									<XIcon
										weight="bold"
										className={styles.iconButtonGlyph}
										data-flx="voice.voice-details-popout.close-icon"
									/>
								</button>
							</FocusRing>
						)}
					</>
				}
				data-flx="voice.voice-details-popout.health-summary"
			/>
			<div className={styles.viewport} data-flx="voice.voice-details-popout.viewport">
				<div
					ref={mainViewRef}
					className={styles.view}
					data-view-name="main"
					data-active={view === 'main' || undefined}
					inert={view !== 'main'}
					data-flx="voice.voice-details-popout.view.main"
				>
					<VoiceConnectionCard
						call={call}
						live={live}
						directLabel={directLabel}
						quality={quality}
						failure={panelView.failure}
						i18n={i18n}
						failureAction={
							<FailureAction
								i18n={i18n}
								retry={hideHeader}
								copied={copied}
								onCopy={copy}
								data-flx="voice.voice-details-popout.failure-action"
							/>
						}
						data-flx="voice.voice-details-popout.connection-card"
					/>
					<section className={styles.card} data-flx="voice.voice-details-popout.audio-card">
						<div className={styles.cardHead} data-flx="voice.voice-details-popout.audio-head">
							<h3 className={styles.cardTitle} data-flx="voice.voice-details-popout.audio-title">
								{i18n._(AUDIO_SECTION_DESCRIPTOR)}
							</h3>
						</div>
						<div className={styles.rows} data-flx="voice.voice-details-popout.audio-rows">
							<Row
								icon={<WaveformIcon weight="bold" data-flx="voice.voice-details-popout.processing-icon" />}
								label={i18n._(AUDIO_PROCESSING_DESCRIPTOR)}
								detail={getAudioProcessingDetail(i18n, processingMode, readEffectiveNoiseSuppressionBackend())}
								onClick={() => {
									handleClose();
									openAudioProcessingModal();
								}}
								kind="processing"
								data-flx="voice.voice-details-popout.processing-row"
							/>
							<Row
								icon={inputIcon}
								label={inputLabel}
								detail={inputDetail}
								tone={inputTone}
								kind="input-mode"
								data-flx="voice.voice-details-popout.input-row"
							/>
							{priority !== 'none' && (
								<Row
									icon={<MegaphoneSimpleIcon weight="fill" data-flx="voice.voice-details-popout.priority-icon" />}
									label={i18n._(PRIORITY_SPEAKER_DESCRIPTOR)}
									detail={i18n._(
										priority === 'active' ? PRIORITY_SPEAKER_ACTIVE_DESCRIPTOR : PRIORITY_SPEAKER_AVAILABLE_DESCRIPTOR,
									)}
									tone={priority === 'active' ? 'good' : null}
									kind="priority"
									data-flx="voice.voice-details-popout.priority-row"
								/>
							)}
							{qualityRowPresence.mounted && (
								<div
									className={styles.presence}
									data-enter={qualityRowPresence.enter || undefined}
									data-leaving={qualityLimits === null || undefined}
									inert={qualityLimits === null}
									data-flx="voice.voice-details-popout.quality-row-presence"
								>
									<div className={styles.presenceBody} data-flx="voice.voice-details-popout.quality-row-body">
										<Row
											icon={<GaugeIcon weight="bold" data-flx="voice.voice-details-popout.quality-icon" />}
											label={i18n._(QUALITY_LIMITS_DESCRIPTOR)}
											detail={null}
											onClick={() => setSelectedView('quality')}
											kind="quality"
											data-flx="voice.voice-details-popout.quality-row"
										/>
									</div>
								</div>
							)}
						</div>
					</section>
					{privacyCardPresence.mounted && (
						<div
							className={clsx(styles.presence, styles.cardPresence)}
							data-enter={privacyCardPresence.enter || undefined}
							data-leaving={privacyCard === null || undefined}
							inert={privacyCard === null}
							data-flx="voice.voice-details-popout.privacy-card-presence"
						>
							<div className={styles.presenceBody} data-flx="voice.voice-details-popout.privacy-card-body">
								{privacyCard ?? lastPrivacyCardRef.current}
							</div>
						</div>
					)}
					{streamsPresence.mounted && (
						<div
							className={clsx(styles.presence, styles.cardPresence)}
							data-enter={streamsPresence.enter || undefined}
							data-leaving={!streaming || undefined}
							inert={!streaming}
							data-flx="voice.voice-details-popout.streams-card-presence"
						>
							<div className={styles.presenceBody} data-flx="voice.voice-details-popout.streams-card-body">
								<StreamsCard
									i18n={i18n}
									streams={streaming ? streams : lastStreamsRef.current}
									data-flx="voice.voice-details-popout.streams"
								/>
							</div>
						</div>
					)}
				</div>
				<div
					className={styles.view}
					data-view-name="privacy"
					data-active={view === 'privacy' || undefined}
					inert={view !== 'privacy'}
					data-flx="voice.voice-details-popout.view.privacy"
				>
					<SubviewHeader
						title={i18n._(PRIVACY_DESCRIPTOR)}
						onBack={backToMain}
						i18n={i18n}
						data-flx="voice.voice-details-popout.privacy-header"
					/>
					<Scroller
						className={styles.subviewBody}
						contentClassName={styles.subviewContent}
						overflow="auto"
						data-flx="voice.voice-details-popout.privacy-scroller"
					>
						{shownPrivacy !== null && (
							<VoicePrivacySection
								privacy={shownPrivacy}
								focusStream={focusStream}
								data-flx="voice.voice-details-popout.voice-privacy-section"
							/>
						)}
						{shownPrivacy !== null && (
							<VoiceDirectControls data-flx="voice.voice-details-popout.voice-direct-controls" />
						)}
					</Scroller>
				</div>
				<div
					className={styles.view}
					data-view-name="quality"
					data-active={view === 'quality' || undefined}
					inert={view !== 'quality'}
					data-flx="voice.voice-details-popout.view.quality"
				>
					<SubviewHeader
						title={i18n._(QUALITY_TAB_DESCRIPTOR)}
						onBack={backToMain}
						i18n={i18n}
						data-flx="voice.voice-details-popout.quality-header"
					/>
					<div className={styles.subviewBody} data-flx="voice.voice-details-popout.quality-body">
						{shownQualityLimits !== null && (
							<VoiceQualityTab
								limits={shownQualityLimits}
								i18n={i18n}
								data-flx="voice.voice-details-popout.quality-tab"
							/>
						)}
					</div>
				</div>
			</div>
		</div>
	);
	frozenRef.current = popout;
	return popout;
});

export const VoiceDetailsPopout = withVoiceRoomScope(VoiceDetailsPopoutUnscoped);

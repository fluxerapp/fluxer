// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/layout/UserArea.module.css';
import {
	selectUserAreaMicrophoneState,
	type UserAreaMuteReason,
} from '@app/features/app/components/layout/UserAreaState';
import {CustomStatusDisplay} from '@app/features/app/components/shared/custom_status_display/CustomStatusDisplay';
import {reportSkeletonVoicePresence} from '@app/features/app/components/skeleton/SkeletonLayoutMemory';
import {getStatusTypeLabel} from '@app/features/app/constants/AppConstants';
import {useContextMenuHoverState} from '@app/features/app/hooks/useContextMenuHoverState';
import * as VoiceStateCommands from '@app/features/devtools/commands/VoiceStateCommands';
import Keybind from '@app/features/input/state/InputKeybind';
import {
	getPushToTalkHoldLabel,
	PUSH_TO_TALK_IS_ON_HOLD_TO_SPEAK_DESCRIPTOR,
} from '@app/features/input/utils/PushToTalkHint';
import {createNamedLoadableComponent} from '@app/features/platform/components/loadable/LoadableComponent';
import NetworkReachability from '@app/features/platform/state/NetworkReachability';
import Presence from '@app/features/presence/state/Presence';
import {SettingsContextMenu} from '@app/features/ui/action_menu/SettingsContextMenu';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {FocusRingWrapper} from '@app/features/ui/components/FocusRingWrapper';
import {HeadphonesSlashIcon} from '@app/features/ui/components/icons/HeadphonesSlashIcon';
import {NotificationDot} from '@app/features/ui/components/NotificationDot';
import {StatusAwareAvatar} from '@app/features/ui/components/StatusAwareAvatar';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {useClearedOnInput} from '@app/features/ui/hooks/useLayoutHeldUntilInput';
import {usePopout} from '@app/features/ui/hooks/usePopout';
import {type PresenceTrack, usePresenceMotion} from '@app/features/ui/hooks/usePresenceMotion';
import {TooltipWithKeybind} from '@app/features/ui/keybind_hint/KeybindHint';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {openUserSettingsModal} from '@app/features/user/commands/UserSettingsModalCommands';
import {
	USER_SETTINGS_LABEL_DESCRIPTOR,
	USER_SETTINGS_PRIVACY_REVIEW_NEEDED_DESCRIPTOR,
} from '@app/features/user/components/settings_utils/SettingsConstants';
import type {User} from '@app/features/user/models/User';
import UserSettings from '@app/features/user/state/UserSettings';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {LazyVoiceAudioSettingsMenu} from '@app/features/voice/components/LazyVoiceComponents';
import {LiveKitVoiceConnectionStatus} from '@app/features/voice/components/livekit_connection_status/LiveKitVoiceConnectionStatus';
import {VoiceConnectionStatus} from '@app/features/voice/components/VoiceConnectionStatus';
import {
	STREAM_ROW_ENTER_MS,
	VoicePanelExtrasContext,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanel';
import {isPushToTalkActiveFromAppState} from '@app/features/voice/engine/VoiceAudioControls';
import {getEffectiveAudioState} from '@app/features/voice/engine/VoiceEffectiveAudioState';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {useMediaDevices} from '@app/features/voice/hooks/useMediaDevices';
import {isFluxerVoiceUiActive} from '@app/features/voice/state/FluxerVoiceUi';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import StageChannels from '@app/features/voice/state/StageChannels';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import {STAGE_ENDED_DESCRIPTOR} from '@app/features/voice/utils/StageMessageDescriptors';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {
	getVoiceDeafenedByModeratorsStatusLabel,
	VOICE_DEAFEN_SELF_DESCRIPTOR,
	VOICE_MUTED_BY_MODERATORS_DESCRIPTOR,
	VOICE_NO_SPEAK_PERMISSION_DESCRIPTOR,
	VOICE_UNDEAFEN_SELF_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {StatusTypes} from '@fluxer/constants/src/StatusConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {GearIcon, HeadphonesIcon, MicrophoneIcon, MicrophoneSlashIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useEffect, useLayoutEffect, useRef, useState} from 'react';

const UserAreaPopout = createNamedLoadableComponent<Record<string, never>>({
	displayName: 'UserAreaPopout',
	load: async () => (await import('@app/features/app/components/floating/UserAreaPopout')).UserAreaPopout,
});

const UNMUTE_MICROPHONE_DESCRIPTOR = msg({
	message: 'Unmute microphone',
	comment: 'Short label in the app layout user area.',
});
const MUTE_MICROPHONE_DESCRIPTOR = msg({
	message: 'Mute microphone',
	comment: 'Short label in the app layout user area.',
});
const USER_CONTROLS_DESCRIPTOR = msg({
	message: 'User controls',
	comment: 'Short label in the app layout user area.',
});
const OPEN_USER_MENU_FOR_DESCRIPTOR = msg({
	message: 'Open user menu for {displayName}',
	comment: 'Short label in the app layout user area. Preserve {displayName}; it is inserted by code.',
});
const VOICE_PANEL_ATTRIBUTE = 'data-voice-panel';
const VOICE_CONNECTION_HEIGHT_VARIABLE = '--layout-voice-connection-height';
const PANEL_ENTER_CURVE = [0.33, 1, 0.68, 1] as const;
const PANEL_LEAVE_CURVE = [0.3, 0, 0.8, 0.15] as const;
const PANEL_FADE_IN_CURVE = [0.2, 0, 0.38, 0.9] as const;

const VOICE_PANEL_WRAPPER_MOTION: ReadonlyArray<PresenceTrack> = [
	{
		property: 'height',
		hidden: '0px',
		shown: 'calc(var(--voice-connection-panel-height) + var(--voice-panel-extra-height) + 0.0625rem)',
		enter: {duration: 280, curve: PANEL_ENTER_CURVE},
		leave: {duration: 200, curve: PANEL_LEAVE_CURVE},
		settleMs: STREAM_ROW_ENTER_MS,
	},
];
const VOICE_PANEL_LAYER_MOTION: ReadonlyArray<PresenceTrack> = [
	{
		property: 'opacity',
		hidden: '0',
		shown: '1',
		enter: {duration: 220, curve: PANEL_FADE_IN_CURVE},
		leave: {duration: 120, curve: PANEL_LEAVE_CURVE},
	},
	{
		property: 'transform',
		hidden: 'translateY(0.375rem)',
		shown: 'none',
		enter: {duration: 280, curve: PANEL_ENTER_CURVE},
		leave: {duration: 200, curve: PANEL_LEAVE_CURVE},
	},
];
const STAGE_ENDED_LAYER_MOTION: ReadonlyArray<PresenceTrack> = [
	{
		property: 'opacity',
		hidden: '0',
		shown: '1',
		enter: {duration: 240, curve: PANEL_FADE_IN_CURVE},
		leave: {duration: 140, curve: PANEL_LEAVE_CURVE},
	},
];

function measureVoicePanelHeight(element: HTMLElement | null): number {
	if (element === null) return 0;
	return element.scrollHeight + element.offsetHeight - element.clientHeight;
}

export function getResizeObserverEntryBlockSize(entry: ResizeObserverEntry): number {
	const borderBoxSize = entry.borderBoxSize;
	const firstBorderBoxSize = Array.isArray(borderBoxSize) ? borderBoxSize[0] : borderBoxSize;
	return firstBorderBoxSize?.blockSize ?? entry.contentRect.height;
}

interface UserAreaInnerProps {
	user: User;
	isMuted: boolean;
	isDeafened: boolean;
	isGuildMuted?: boolean;
	isGuildDeafened?: boolean;
	isPermissionMuted?: boolean;
	muteReason?: UserAreaMuteReason;
}

const UserAreaInner = observer(
	({
		user,
		isMuted,
		isDeafened,
		isGuildMuted = false,
		isGuildDeafened = false,
		isPermissionMuted = false,
		muteReason = null,
	}: UserAreaInnerProps) => {
		const {i18n} = useLingui();
		const {isOpen, openProps} = usePopout('user-area');
		const status = NetworkReachability.online ? Presence.getStatus(user.id) : StatusTypes.OFFLINE;
		const customStatus = Presence.getCustomStatus(user.id);
		const {inputDevices, outputDevices} = useMediaDevices();
		const voiceConnectionRef = useRef<HTMLDivElement | null>(null);
		const voiceConnectionLayerRef = useRef<HTMLDivElement | null>(null);
		const stageEndedLayerRef = useRef<HTMLParagraphElement | null>(null);
		const voiceConnectionHeightFrameRef = useRef<number | null>(null);
		const voiceConnectionHeightRef = useRef<number | null>(null);
		const lastStageRef = useRef<string | null>(null);
		const endedSlotHeightRef = useRef<number | null>(null);
		const micButtonRef = useRef<HTMLButtonElement | null>(null);
		const micRingRef = useRef<HTMLDivElement | null>(null);
		const speakerButtonRef = useRef<HTMLButtonElement | null>(null);
		const speakerRingRef = useRef<HTMLDivElement | null>(null);
		const settingsButtonRef = useRef<HTMLButtonElement | null>(null);
		const micContextMenuOpen = useContextMenuHoverState(micButtonRef);
		const speakerContextMenuOpen = useContextMenuHoverState(speakerButtonRef);
		const settingsContextMenuOpen = useContextMenuHoverState(settingsButtonRef);
		const handleMicContextMenu = (event: React.MouseEvent) => {
			event.preventDefault();
			event.stopPropagation();
			ContextMenuCommands.openFromEvent(event, (props) => (
				<LazyVoiceAudioSettingsMenu
					inputDevices={inputDevices}
					outputDevices={outputDevices}
					onClose={props.onClose}
					data-flx="app.user-area.handle-mic-context-menu.voice-audio-settings-menu"
				/>
			));
		};
		const handleSpeakerContextMenu = (event: React.MouseEvent) => {
			event.preventDefault();
			event.stopPropagation();
			ContextMenuCommands.openFromEvent(event, (props) => (
				<LazyVoiceAudioSettingsMenu
					inputDevices={inputDevices}
					outputDevices={outputDevices}
					onClose={props.onClose}
					data-flx="app.user-area.handle-speaker-context-menu.voice-audio-settings-menu"
				/>
			));
		};
		const privacySetupPending = UserSettings.isPrivacySetupPending();
		const settingsLabel = privacySetupPending
			? i18n._(USER_SETTINGS_PRIVACY_REVIEW_NEEDED_DESCRIPTOR)
			: i18n._(USER_SETTINGS_LABEL_DESCRIPTOR);
		const liveFluxerVoicePanel = isFluxerVoiceUiActive();
		const lastFluxerVoicePanelRef = useRef(liveFluxerVoicePanel);
		const inCall = VoiceRuntime.channelId !== null || VoiceRuntime.panelTarget !== null;
		if (inCall) lastFluxerVoicePanelRef.current = liveFluxerVoicePanel;
		const fluxerVoicePanel = inCall ? liveFluxerVoicePanel : lastFluxerVoicePanelRef.current;
		let panelChannelId: string | null = null;
		if (!MobileLayout.enabled) {
			panelChannelId = fluxerVoicePanel ? (VoiceRuntime.panelTarget?.channelId ?? null) : VoiceRuntime.channelId;
		}
		const hasVoiceConnection = panelChannelId !== null && !StageStartDraft.hidesConnection(panelChannelId);
		const [endedStageSlot, setEndedStageSlot] = useState(false);
		if (hasVoiceConnection && panelChannelId !== null) {
			lastStageRef.current = isStageChannelId(panelChannelId) ? panelChannelId : null;
			if (endedStageSlot) setEndedStageSlot(false);
		} else if (lastStageRef.current) {
			const endedChannelId = lastStageRef.current;
			lastStageRef.current = null;
			if (StageChannels.hasEnded(endedChannelId) && (fluxerVoicePanel || voiceConnectionHeightRef.current)) {
				endedSlotHeightRef.current = voiceConnectionLayerRef.current?.getBoundingClientRect().height ?? null;
				setEndedStageSlot(true);
			}
		}
		useClearedOnInput(endedStageSlot, () => setEndedStageSlot(false));
		const panelShown = hasVoiceConnection || endedStageSlot;
		const [panelExtras, setPanelExtras] = useState('');
		const panelMounted = usePresenceMotion(
			voiceConnectionRef,
			fluxerVoicePanel && panelShown,
			VOICE_PANEL_WRAPPER_MOTION,
			panelExtras,
		);
		const callLayerMounted = usePresenceMotion(
			voiceConnectionLayerRef,
			fluxerVoicePanel && hasVoiceConnection,
			VOICE_PANEL_LAYER_MOTION,
		);
		const stageEndedShown = endedStageSlot && !hasVoiceConnection;
		const stageEndedMounted = usePresenceMotion(
			stageEndedLayerRef,
			fluxerVoicePanel && stageEndedShown,
			STAGE_ENDED_LAYER_MOTION,
		);
		useEffect(() => {
			if (fluxerVoicePanel) return;
			const root = document.documentElement;
			const clearHeight = () => {
				voiceConnectionHeightRef.current = null;
				root.style.removeProperty(VOICE_CONNECTION_HEIGHT_VARIABLE);
			};
			if (!panelShown) {
				clearHeight();
				reportSkeletonVoicePresence(false, 0);
				return;
			}
			const element = voiceConnectionRef.current;
			if (!element || typeof ResizeObserver === 'undefined') {
				clearHeight();
				reportSkeletonVoicePresence(false, 0);
				return;
			}
			let pendingHeight: number | null = null;
			const applyHeight = (height: number) => {
				const roundedHeight = Math.round(height);
				if (roundedHeight > 0) {
					if (voiceConnectionHeightRef.current !== roundedHeight) {
						voiceConnectionHeightRef.current = roundedHeight;
						root.style.setProperty(VOICE_CONNECTION_HEIGHT_VARIABLE, `${roundedHeight}px`);
						reportSkeletonVoicePresence(true, roundedHeight);
					}
				} else {
					clearHeight();
				}
			};
			const flushHeight = () => {
				voiceConnectionHeightFrameRef.current = null;
				if (pendingHeight === null) return;
				applyHeight(pendingHeight);
				pendingHeight = null;
			};
			const scheduleHeight = (height: number) => {
				pendingHeight = height;
				if (voiceConnectionHeightFrameRef.current !== null) return;
				voiceConnectionHeightFrameRef.current = window.requestAnimationFrame(flushHeight);
			};
			const observer = new ResizeObserver((entries) => {
				const entry = entries[0];
				if (!entry) return;
				scheduleHeight(getResizeObserverEntryBlockSize(entry));
			});
			observer.observe(element);
			return () => {
				observer.disconnect();
				if (voiceConnectionHeightFrameRef.current !== null) {
					window.cancelAnimationFrame(voiceConnectionHeightFrameRef.current);
					voiceConnectionHeightFrameRef.current = null;
				}
				clearHeight();
			};
		}, [fluxerVoicePanel, panelShown]);
		useLayoutEffect(() => {
			if (!fluxerVoicePanel) return;
			if (!panelMounted) {
				reportSkeletonVoicePresence(false, 0);
				return;
			}
			const root = document.documentElement;
			root.setAttribute(VOICE_PANEL_ATTRIBUTE, '');
			reportSkeletonVoicePresence(true, Math.round(measureVoicePanelHeight(voiceConnectionRef.current)));
			return () => root.removeAttribute(VOICE_PANEL_ATTRIBUTE);
		}, [fluxerVoicePanel, panelMounted]);
		const wrapperClassName = styles.userAreaInnerWrapper;
		const isPushToTalkEffective = fluxerVoicePanel ? isPushToTalkActiveFromAppState() : Keybind.isPushToTalkEffective();
		const isSelfMuted = isMuted || muteReason === 'self';
		const microphoneState = selectUserAreaMicrophoneState({
			effectiveAudioMuted: isMuted,
			effectiveAudioDeafened: isDeafened,
			isGuildMuted,
			isGuildDeafened,
			isPermissionMuted,
			muteReason,
			isPushToTalkEffective,
			isPushToMuteEffective: Keybind.isPushToMuteEffective(),
			isPushToMuteHeld: Keybind.pushToMuteHeld,
		});
		const effectiveMuted = microphoneState.effectiveMuted;
		const isMuteToggleLocked = microphoneState.muteToggleLocked;
		const micTooltipLabel = (() => {
			if (isGuildDeafened) return getVoiceDeafenedByModeratorsStatusLabel(i18n, true);
			if (isGuildMuted) return i18n._(VOICE_MUTED_BY_MODERATORS_DESCRIPTOR);
			if (isPermissionMuted || muteReason === 'permission') return i18n._(VOICE_NO_SPEAK_PERMISSION_DESCRIPTOR);
			if (isPushToTalkEffective && !isSelfMuted)
				return getPushToTalkHoldLabel(i18n, PUSH_TO_TALK_IS_ON_HOLD_TO_SPEAK_DESCRIPTOR);
			if (effectiveMuted) return i18n._(UNMUTE_MICROPHONE_DESCRIPTOR);
			return i18n._(MUTE_MICROPHONE_DESCRIPTOR);
		})();
		const micAriaLabel = (() => {
			if (isGuildDeafened) return getVoiceDeafenedByModeratorsStatusLabel(i18n, true);
			if (isGuildMuted) return i18n._(VOICE_MUTED_BY_MODERATORS_DESCRIPTOR);
			if (isPermissionMuted || muteReason === 'permission') return i18n._(VOICE_NO_SPEAK_PERMISSION_DESCRIPTOR);
			if (isPushToTalkEffective && !isSelfMuted)
				return getPushToTalkHoldLabel(i18n, PUSH_TO_TALK_IS_ON_HOLD_TO_SPEAK_DESCRIPTOR);
			if (effectiveMuted) return i18n._(UNMUTE_MICROPHONE_DESCRIPTOR);
			return i18n._(MUTE_MICROPHONE_DESCRIPTOR);
		})();
		const speakerLabel = (() => {
			if (isGuildDeafened) return getVoiceDeafenedByModeratorsStatusLabel(i18n, true);
			if (isDeafened) return i18n._(VOICE_UNDEAFEN_SELF_DESCRIPTOR);
			return i18n._(VOICE_DEAFEN_SELF_DESCRIPTOR);
		})();
		const displayName = NicknameUtils.getNickname(user, null);
		return (
			<section
				className={wrapperClassName}
				aria-label={i18n._(USER_CONTROLS_DESCRIPTOR)}
				data-jump-section="user-area"
				data-flx="app.user-area.user-area-inner.section"
			>
				{panelMounted && fluxerVoicePanel && (
					<div
						ref={voiceConnectionRef}
						className={styles.voicePanelWrapper}
						data-leaving={!panelShown || undefined}
						data-flx="app.user-area.user-area-inner.voice-connection-wrapper"
					>
						{callLayerMounted && (
							<div
								ref={voiceConnectionLayerRef}
								className={styles.voiceConnectionLayer}
								data-leaving={!hasVoiceConnection || undefined}
								inert={!hasVoiceConnection}
								data-flx="app.user-area.user-area-inner.voice-connection-layer"
							>
								<VoicePanelExtrasContext.Provider value={setPanelExtras}>
									<VoiceConnectionStatus
										leaving={!hasVoiceConnection}
										data-flx="app.user-area.user-area-inner.voice-connection-status"
									/>
								</VoicePanelExtrasContext.Provider>
							</div>
						)}
						{stageEndedMounted && (
							<p
								ref={stageEndedLayerRef}
								className={styles.stageEndedLayer}
								style={endedSlotHeightRef.current === null ? undefined : {minHeight: `${endedSlotHeightRef.current}px`}}
								data-leaving={!stageEndedShown || undefined}
								data-flx="app.user-area.user-area-inner.stage-ended-text"
							>
								{i18n._(STAGE_ENDED_DESCRIPTOR)}
							</p>
						)}
					</div>
				)}
				{panelShown && !fluxerVoicePanel && (
					<div ref={voiceConnectionRef} data-flx="app.user-area.user-area-inner.div">
						{hasVoiceConnection ? (
							<div
								className={styles.voiceConnectionWrapper}
								data-flx="app.user-area.user-area-inner.voice-connection-wrapper"
							>
								<LiveKitVoiceConnectionStatus data-flx="app.user-area.user-area-inner.voice-connection-status" />
							</div>
						) : (
							<div
								className={clsx(styles.voiceConnectionWrapper, styles.stageEndedSlot)}
								style={{height: `${voiceConnectionHeightRef.current ?? 0}px`}}
								data-flx="app.user-area.user-area-inner.stage-ended-slot"
							>
								<p className={styles.stageEndedText} data-flx="app.user-area.user-area-inner.stage-ended-text">
									{i18n._(STAGE_ENDED_DESCRIPTOR)}
								</p>
							</div>
						)}
					</div>
				)}
				<div className={styles.userAreaContainer} data-flx="app.user-area.user-area-inner.user-area-container">
					<Popout
						data-flx="app.user-area.user-area-inner.popout"
						{...openProps}
						render={() => <UserAreaPopout data-flx="app.user-area.user-area-inner.user-area-popout" />}
						containerClass={styles.popoutContainer}
						position="top"
						offsetMainAxis={12}
					>
						<FocusRingWrapper focusRingOffset={-2} data-flx="app.user-area.user-area-inner.focus-ring-wrapper">
							<div
								className={clsx(styles.userInfo, isOpen && styles.active)}
								role="button"
								aria-label={i18n._(OPEN_USER_MENU_FOR_DESCRIPTOR, {displayName})}
								aria-haspopup="dialog"
								aria-expanded={isOpen}
								tabIndex={0}
								data-jump-section-entry="true"
								data-flx="app.user-area.user-area-inner.user-info"
							>
								<StatusAwareAvatar
									user={user}
									size={32}
									status={NetworkReachability.online ? undefined : StatusTypes.OFFLINE}
									data-flx="app.user-area.user-area-inner.status-aware-avatar"
								/>
								<div className={styles.userInfoText} data-flx="app.user-area.user-area-inner.user-info-text">
									<div className={styles.userName} data-flx="app.user-area.user-area-inner.user-name">
										{displayName}
									</div>
									<div className={styles.userStatus} data-flx="app.user-area.user-area-inner.user-status">
										<div
											className={clsx(styles.hoverRoll, isOpen && styles.forceHover)}
											data-flx="app.user-area.user-area-inner.hover-roll"
										>
											<div className={styles.hovered} data-flx="app.user-area.user-area-inner.hovered">
												{NicknameUtils.formatTagForStreamerMode(user.tag)}
											</div>
											<div className={styles.defaultState} data-flx="app.user-area.user-area-inner.default-state">
												{customStatus ? (
													<CustomStatusDisplay
														customStatus={customStatus}
														className={styles.userCustomStatus}
														showTooltip
														constrained
														animateOnParentHover
														data-flx="app.user-area.user-area-inner.user-custom-status"
													/>
												) : (
													<span
														className={styles.userStatusLabel}
														data-flx="app.user-area.user-area-inner.user-status-label"
													>
														{getStatusTypeLabel(i18n, status)}
													</span>
												)}
											</div>
										</div>
									</div>
								</div>
							</div>
						</FocusRingWrapper>
					</Popout>
					<div className={styles.controlsContainer} data-flx="app.user-area.user-area-inner.controls-container">
						<Tooltip
							text={() => (
								<TooltipWithKeybind
									label={micTooltipLabel}
									action={isMuteToggleLocked ? undefined : 'voice_toggle_mute'}
									data-flx="app.user-area.user-area-inner.tooltip-with-keybind"
								/>
							)}
							data-flx="app.user-area.user-area-inner.tooltip"
						>
							<FocusRing
								offset={-2}
								enabled={!isMuteToggleLocked}
								focusTarget={micButtonRef}
								ringTarget={micRingRef}
								data-flx="app.user-area.user-area-inner.focus-ring"
							>
								<div ref={micRingRef} data-flx="app.user-area.user-area-inner.div--2">
									<button
										ref={micButtonRef}
										type="button"
										aria-label={micAriaLabel}
										className={clsx(
											styles.controlButton,
											effectiveMuted && styles.active,
											isMuteToggleLocked && styles.disabled,
											micContextMenuOpen && styles.contextMenuHover,
										)}
										onClick={isMuteToggleLocked ? undefined : () => VoiceStateCommands.toggleSelfMute(null)}
										onContextMenu={handleMicContextMenu}
										disabled={isMuteToggleLocked}
										data-flx="app.user-area.user-area-inner.control-button.mute"
									>
										{effectiveMuted ? (
											<MicrophoneSlashIcon
												weight="fill"
												className={styles.controlIcon}
												data-flx="app.user-area.user-area-inner.control-icon"
											/>
										) : (
											<MicrophoneIcon
												weight="fill"
												className={styles.controlIcon}
												data-flx="app.user-area.user-area-inner.control-icon--2"
											/>
										)}
									</button>
								</div>
							</FocusRing>
						</Tooltip>
						<Tooltip
							text={() => (
								<TooltipWithKeybind
									label={speakerLabel}
									action={isGuildDeafened ? undefined : 'voice_toggle_deafen'}
									data-flx="app.user-area.user-area-inner.tooltip-with-keybind--2"
								/>
							)}
							data-flx="app.user-area.user-area-inner.tooltip--2"
						>
							<FocusRing
								offset={-2}
								enabled={!isGuildDeafened}
								focusTarget={speakerButtonRef}
								ringTarget={speakerRingRef}
								data-flx="app.user-area.user-area-inner.focus-ring--2"
							>
								<div ref={speakerRingRef} data-flx="app.user-area.user-area-inner.div--3">
									<button
										ref={speakerButtonRef}
										type="button"
										aria-label={speakerLabel}
										className={clsx(
											styles.controlButton,
											(isDeafened || isGuildDeafened) && styles.active,
											isGuildDeafened && styles.disabled,
											speakerContextMenuOpen && styles.contextMenuHover,
										)}
										onClick={isGuildDeafened ? undefined : () => VoiceStateCommands.toggleSelfDeaf(null)}
										onContextMenu={handleSpeakerContextMenu}
										disabled={isGuildDeafened}
										data-flx="app.user-area.user-area-inner.control-button.deafen"
									>
										{isDeafened || isGuildDeafened ? (
											<HeadphonesSlashIcon
												className={styles.controlIcon}
												data-flx="app.user-area.user-area-inner.control-icon--3"
											/>
										) : (
											<HeadphonesIcon
												className={styles.controlIcon}
												data-flx="app.user-area.user-area-inner.control-icon--4"
											/>
										)}
									</button>
								</div>
							</FocusRing>
						</Tooltip>
						<Tooltip
							text={() => (
								<TooltipWithKeybind
									label={settingsLabel}
									action="system_toggle_settings"
									data-flx="app.user-area.user-area-inner.tooltip-with-keybind--3"
								/>
							)}
							data-flx="app.user-area.user-area-inner.tooltip--3"
						>
							<FocusRing offset={-2} data-flx="app.user-area.user-area-inner.focus-ring--3">
								<button
									ref={settingsButtonRef}
									type="button"
									aria-label={settingsLabel}
									className={clsx(styles.controlButton, settingsContextMenuOpen && styles.contextMenuHover)}
									onClick={openUserSettingsModal}
									onContextMenu={(event) => {
										event.preventDefault();
										event.stopPropagation();
										ContextMenuCommands.openFromEvent(event, (props) => (
											<SettingsContextMenu
												onClose={props.onClose}
												data-flx="app.user-area.user-area-inner.settings-context-menu"
											/>
										));
									}}
									data-flx="app.user-area.user-area-inner.control-button.settings-click"
								>
									<GearIcon
										className={clsx(styles.controlIcon, privacySetupPending && styles.controlIconWithDot)}
										data-flx="app.user-area.user-area-inner.control-icon--5"
									/>
									{privacySetupPending && (
										<NotificationDot
											className={styles.controlDot}
											data-flx="app.user-area.user-area-inner.privacy-review-dot"
										/>
									)}
								</button>
							</FocusRing>
						</Tooltip>
					</div>
				</div>
			</section>
		);
	},
);
export const UserArea = observer(function UserArea({user}: {user: User}) {
	const connectedGuildId = VoiceRuntime.guildId;
	const draftHidden = StageStartDraft.hidesConnection(VoiceRuntime.channelId);
	const voiceState = draftHidden ? null : VoiceRuntime.getVoiceState(connectedGuildId);
	const localSelfMute = draftHidden ? StageStartDraft.heldSelfMute : LocalVoiceState.getSelfMute();
	const localSelfDeaf = LocalVoiceState.getSelfDeaf();
	const isMobile = MobileLayout.isMobileLayout();
	if (isMobile) {
		return null;
	}
	const isGuildMuted = voiceState?.mute ?? false;
	const isGuildDeafened = voiceState?.deaf ?? false;
	const muteReason = draftHidden ? null : VoiceRuntime.getMuteReason(voiceState);
	const isPermissionMuted = muteReason === 'permission';
	const effectiveAudioState = getEffectiveAudioState({
		selfMute: localSelfMute,
		selfDeaf: localSelfDeaf,
		serverMute: isGuildMuted || isPermissionMuted,
		serverDeaf: voiceState?.deaf,
	});
	return (
		<UserAreaInner
			user={user}
			isMuted={draftHidden ? localSelfMute || localSelfDeaf : effectiveAudioState.effectiveMute}
			isDeafened={draftHidden ? localSelfDeaf : effectiveAudioState.effectiveDeaf}
			isGuildMuted={isGuildMuted}
			isGuildDeafened={isGuildDeafened}
			isPermissionMuted={isPermissionMuted}
			muteReason={muteReason}
			data-flx="app.user-area.user-area-inner"
		/>
	);
});

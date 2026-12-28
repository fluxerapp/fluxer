// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import * as VoiceStateCommands from '@app/features/devtools/commands/VoiceStateCommands';
import {MORE_OPTIONS_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {getPushToTalkHoldLabel} from '@app/features/input/utils/PushToTalkHint';
import {GardenButton, openGarden} from '@app/features/mods/garden/GardenButton';
import {CALL_GARDEN_TITLE} from '@app/features/mods/garden/GardenPanel';
import {QuestButton} from '@app/features/mods/quest/QuestButton';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import NativePermission from '@app/features/permissions/system/state/NativePermission';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as SoundCommands from '@app/features/ui/commands/SoundCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {TooltipWithKeybind} from '@app/features/ui/keybind_hint/KeybindHint';
import type {MenuItemType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {isDesktop} from '@app/features/ui/utils/NativeUtils';
import {leaveVoiceChannelAsUser} from '@app/features/voice/commands/VoiceLeaveCommands';
import {ActiveScreenShareMenu} from '@app/features/voice/components/ActiveScreenShareMenu';
import {
	VoiceAudioSettingsBottomSheet,
	VoiceCameraSettingsBottomSheet,
	VoiceMoreOptionsBottomSheet,
} from '@app/features/voice/components/bottomsheets/VoiceSettingsBottomSheets';
import {LiveKitVoiceControlBar} from '@app/features/voice/components/livekit_control_bar/LiveKitVoiceControlBar';
import {
	layoutMobileStageControls,
	layoutMobileVoiceControls,
	type MobileBarMetrics,
	type MobileVoiceBarControl,
	type MobileVoiceControl,
	measureMobileBar,
} from '@app/features/voice/components/MobileVoiceControlLayout';
import {
	CameraPreviewModalInRoom,
	CameraPreviewModalStandalone,
} from '@app/features/voice/components/modals/CameraPreviewModal';
import {
	openScreenSharePickerModal,
	preloadScreenSharePickerSources,
} from '@app/features/voice/components/modals/ScreenSharePickerModal';
import {getStreamKey} from '@app/features/voice/components/StreamKeys';
import {StreamSettingsMenuContent} from '@app/features/voice/components/StreamSettingsMenuContent';
import {SoundboardControlButton} from '@app/features/voice/components/soundboard/SoundboardControlButton';
import {SOUNDBOARD_TITLE_DESCRIPTOR} from '@app/features/voice/components/soundboard/SoundboardPicker';
import {openSoundboardPickerModal} from '@app/features/voice/components/soundboard/SoundboardPickerModal';
import {StageMenuButton} from '@app/features/voice/components/stage/StageHeader';
import {StageHandButton, StageRoleControls} from '@app/features/voice/components/stage/StageRoleControls';
import {VOICE_STAGE_SLOT_PRIMARY_ATTRIBUTE} from '@app/features/voice/components/stage/VoiceStageControlSlot';
import styles from '@app/features/voice/components/VoiceControlBar.module.css';
import {
	transitionVoiceControlBarState,
	type VoiceControlBarDeafenLabel,
	type VoiceControlBarMuteLabel,
	type VoiceControlBarScreenShareLabel,
} from '@app/features/voice/components/VoiceControlBarStateMachine';
import {useMaybeVoiceRoom} from '@app/features/voice/components/VoiceRoomContext';
import {
	openVoiceVideoSettings,
	VoiceCameraSettingsMenu,
	VoiceInputSettingsMenu,
	VoiceMoreOptionsMenu,
	VoiceOutputSettingsMenu,
} from '@app/features/voice/components/VoiceSettingsMenus';
import MediaEngine, {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import {isPushToTalkActiveFromAppState} from '@app/features/voice/engine/VoiceAudioControls';
import {getEffectiveAudioState} from '@app/features/voice/engine/VoiceEffectiveAudioState';
import {selectVoiceMediaGraphViewerStreamKeys} from '@app/features/voice/engine/VoiceMediaGraph';
import {voiceMediaGraphStore} from '@app/features/voice/engine/VoiceMediaGraphStore';
import type {LivekitParticipantSnapshot} from '@app/features/voice/engine/VoiceParticipantStateMachine';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {stopWatchingStreamKey} from '@app/features/voice/engine/VoiceStreamWatchState';
import {VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import {useMediaDevices} from '@app/features/voice/hooks/useMediaDevices';
import {useVoiceCameraControlSignals} from '@app/features/voice/hooks/useVoiceCameraControlSignals';
import ActiveScreenShareSource from '@app/features/voice/state/ActiveScreenShareSource';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import {isSoundboardEnabled} from '@app/features/voice/state/SoundboardSwitch';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import VoiceCallLayout from '@app/features/voice/state/VoiceCallLayout';
import {resolveDisplayShareEnvironment} from '@app/features/voice/utils/ScreenShareEnvironment';
import {canManageStageSpeakers, isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {getVoiceCameraControlLabel} from '@app/features/voice/utils/VoiceCameraControlLabel';
import {
	getVoiceDeafenedByModeratorsStatusLabel,
	VOICE_CAMERA_SETTINGS_DESCRIPTOR,
	VOICE_DEAFEN_DESCRIPTOR,
	VOICE_DISCONNECT_DESCRIPTOR,
	VOICE_INPUT_SETTINGS_DESCRIPTOR,
	VOICE_MUTED_BY_MODERATORS_DESCRIPTOR,
	VOICE_NO_SPEAK_PERMISSION_DESCRIPTOR,
	VOICE_OUTPUT_SETTINGS_DESCRIPTOR,
	VOICE_SCREEN_SHARE_SETTINGS_DESCRIPTOR,
	VOICE_SHARE_SCREEN_DESCRIPTOR,
	VOICE_UNDEAFEN_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {isStageSpeakerPending} from '@app/features/voice/utils/VoicePermissionUtils';
import {
	MUTE_DESCRIPTOR,
	NO_SCREEN_SHARE_PERMISSION_DESCRIPTOR,
	UNMUTE_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceSharedMessageDescriptors';
import {VOICE_CHANNEL_CAMERA_USER_LIMIT} from '@fluxer/constants/src/LimitConstants';
import {isCameraParticipantLimitReached} from '@fluxer/voice_client/support';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {
	CaretDownIcon,
	DotsThreeIcon,
	EyeSlashIcon,
	GearIcon,
	MicrophoneIcon,
	MicrophoneSlashIcon,
	MonitorArrowUpIcon,
	PhoneXIcon,
	PottedPlantIcon,
	SpeakerHighIcon,
	SpeakerSlashIcon,
	VideoCameraIcon,
	VideoCameraSlashIcon,
	WaveformIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {type LocalParticipant, type Room, RoomEvent} from 'livekit-client';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {Fragment, useCallback, useEffect, useMemo, useState} from 'react';

const END_SCREEN_SHARE_DESCRIPTOR = msg({
	message: 'End screen share',
	comment: 'Voice control menu action to stop sharing the screen.',
});
const PUSH_TO_TALK_HOLD_HINT_DESCRIPTOR = msg({
	message: 'Push-to-talk is on. Hold {pushToTalkHint} to speak.',
	comment:
		'Tooltip on the mic button in the voice control bar when push-to-talk is enabled. {pushToTalkHint} is the formatted shortcut key combo.',
});

const AUDIO_SETTINGS_DESCRIPTOR = msg({
	message: 'Audio settings',
	comment: 'Voice control button label for microphone and speaker settings.',
	context: 'voice-control-button',
});
const STOP_WATCHING_STREAM_DESCRIPTOR = msg({
	message: 'Stop watching stream',
	comment: 'Tooltip / button label in the voice control bar that stops watching a remote screen share.',
});
const logger = new Logger('VoiceControlBar');

interface VoiceControlLocalMediaState {
	localParticipant: LocalParticipant | null;
	isCameraEnabled: boolean;
	isScreenShareEnabled: boolean;
	isConnected: boolean;
}

type VoiceControlMenuRenderer = (props: {onClose: () => void}) => React.ReactNode;

const LOCAL_MEDIA_UPDATE_EVENTS: ReadonlyArray<RoomEvent> = [
	RoomEvent.LocalTrackPublished,
	RoomEvent.LocalTrackUnpublished,
	RoomEvent.TrackMuted,
	RoomEvent.TrackUnmuted,
	RoomEvent.ConnectionStateChanged,
];

function getLiveKitLocalMediaState(room: Room): VoiceControlLocalMediaState {
	const {localParticipant} = room;
	return {
		localParticipant,
		isCameraEnabled: localParticipant.isCameraEnabled,
		isScreenShareEnabled: localParticipant.isScreenShareEnabled,
		isConnected: true,
	};
}

function useVoiceControlLocalMediaState(): VoiceControlLocalMediaState {
	useMediaEngineVersion();
	const room = useMaybeVoiceRoom();
	const [liveKitState, setLiveKitState] = useState<{room: Room; state: VoiceControlLocalMediaState} | null>(null);

	useEffect(() => {
		if (!room) {
			setLiveKitState(null);
			return;
		}
		const update = () => setLiveKitState({room, state: getLiveKitLocalMediaState(room)});
		update();
		for (const event of LOCAL_MEDIA_UPDATE_EVENTS) {
			room.on(event, update);
		}
		return () => {
			for (const event of LOCAL_MEDIA_UPDATE_EVENTS) {
				room.off(event, update);
			}
		};
	}, [room]);

	if (room) {
		return liveKitState?.room === room ? liveKitState.state : getLiveKitLocalMediaState(room);
	}

	let localParticipantSnapshot: LivekitParticipantSnapshot | null = null;
	for (const participantIdentity in MediaEngine.participants) {
		const participant = MediaEngine.participants[participantIdentity];
		if (!participant?.isLocal) continue;
		localParticipantSnapshot = participant;
		break;
	}
	const isConnected = MediaEngine.connected;
	return {
		localParticipant: null,
		isCameraEnabled: localParticipantSnapshot?.isCameraEnabled ?? false,
		isScreenShareEnabled: localParticipantSnapshot?.isScreenShareEnabled ?? false,
		isConnected,
	};
}

const MOBILE_BAR_BORDER_PX = 1;

function useMobileBarMetrics(container: HTMLDivElement | null): MobileBarMetrics | null {
	const [metrics, setMetrics] = useState<MobileBarMetrics | null>(null);
	useEffect(() => {
		const parent = container?.parentElement;
		const view = parent?.ownerDocument.defaultView;
		if (!parent || !view) {
			setMetrics(null);
			return;
		}
		const measure = () => {
			const next = measureMobileBar(parent, view);
			setMetrics((current) =>
				current && current.widthPx === next.widthPx && current.textScale === next.textScale ? current : next,
			);
		};
		measure();
		const observer = new ResizeObserver(measure);
		observer.observe(parent);
		view.addEventListener('resize', measure);
		return () => {
			observer.disconnect();
			view.removeEventListener('resize', measure);
		};
	}, [container]);
	return metrics;
}

const VoiceControlBarInner = observer(function VoiceControlBarInner() {
	const {i18n} = useLingui();
	useMediaEngineVersion();
	const {localParticipant, isCameraEnabled, isScreenShareEnabled, isConnected} = useVoiceControlLocalMediaState();
	const voiceState = MediaEngine.getCurrentUserVoiceState();
	const localSelfMute = LocalVoiceState.getSelfMute();
	const localSelfDeaf = LocalVoiceState.getSelfDeaf();
	const channelId = MediaEngine.channelId;
	const isMobile = MobileLayout.isMobileLayout();
	const {inputDevices, outputDevices, videoDevices} = useMediaDevices();
	const [audioSettingsOpen, setAudioSettingsOpen] = useState(false);
	const [cameraSettingsOpen, setCameraSettingsOpen] = useState(false);
	const [moreOptionsOpen, setMoreOptionsOpen] = useState(false);
	const [mobileBarNode, setMobileBarNode] = useState<HTMLDivElement | null>(null);
	const mobileBarMetrics = useMobileBarMetrics(mobileBarNode);
	const isMuted = localSelfMute;
	const isDeafened = localSelfDeaf;
	const isGuildMuted = voiceState?.mute ?? false;
	const isGuildDeafened = voiceState?.deaf ?? false;
	const stageRole = StageOptimisticRoles.roleOf(voiceState?.channel_id === channelId ? voiceState : null);
	const stageSpeakerPending = isStageSpeakerPending(channelId, voiceState);
	const cameraSignals = useVoiceCameraControlSignals(isCameraEnabled);
	const screenShareDisabled = !cameraSignals.canStream && !isScreenShareEnabled;
	const serverMuteReason = VoiceRuntime.getMuteReason(voiceState);
	const muteReason = stageSpeakerPending && serverMuteReason === 'permission' ? 'self' : serverMuteReason;
	const isPermissionMuted = muteReason === 'permission';
	const isPushToTalkEffective = isPushToTalkActiveFromAppState();
	const effectiveAudioState = getEffectiveAudioState({
		selfMute: localSelfMute,
		selfDeaf: localSelfDeaf,
		serverMute: isGuildMuted || isPermissionMuted,
		serverDeaf: voiceState?.deaf,
	});
	const effectiveMuted = effectiveAudioState.effectiveMute || muteReason !== null || isMuted || isPermissionMuted;
	const pushToTalkHoldLabel = getPushToTalkHoldLabel(i18n, PUSH_TO_TALK_HOLD_HINT_DESCRIPTOR);
	const displayShareEnvironment = resolveDisplayShareEnvironment(isDesktop(), NativePermission.isLinuxWaylandDesktop);
	const disconnectLabel = i18n._(VOICE_DISCONNECT_DESCRIPTOR);
	const renderInputSettingsMenu = useCallback(
		({onClose}: {onClose: () => void}) => (
			<VoiceInputSettingsMenu
				inputDevices={inputDevices}
				onClose={onClose}
				data-flx="voice.voice-control-bar.render-input-settings-menu.voice-input-settings-menu"
			/>
		),
		[inputDevices],
	);
	const renderOutputSettingsMenu = useCallback(
		({onClose}: {onClose: () => void}) => (
			<VoiceOutputSettingsMenu
				outputDevices={outputDevices}
				onClose={onClose}
				data-flx="voice.voice-control-bar.render-output-settings-menu.voice-output-settings-menu"
			/>
		),
		[outputDevices],
	);
	const renderCameraSettingsMenu = useCallback(
		({onClose}: {onClose: () => void}) => (
			<VoiceCameraSettingsMenu
				videoDevices={videoDevices}
				onClose={onClose}
				data-flx="voice.voice-control-bar.render-camera-settings-menu.voice-camera-settings-menu"
			/>
		),
		[videoDevices],
	);
	const openAnchoredMenu = useCallback((event: React.MouseEvent<HTMLElement>, renderMenu: VoiceControlMenuRenderer) => {
		ContextMenuCommands.openAboveElementBottomLeft(event, renderMenu);
	}, []);
	const openPointerMenu = useCallback((event: React.MouseEvent<HTMLElement>, renderMenu: VoiceControlMenuRenderer) => {
		ContextMenuCommands.openFromEvent(event, renderMenu);
	}, []);
	const handleToggleMute = useCallback(() => {
		VoiceStateCommands.toggleSelfMute(null);
	}, []);
	const handleToggleDeafen = useCallback(() => {
		VoiceStateCommands.toggleSelfDeaf(null);
	}, []);
	const handleToggleVideo = useCallback(async () => {
		if (!isConnected) return;
		try {
			if (isCameraEnabled) {
				await MediaEngine.setCameraEnabled(false);
			} else {
				const voiceStates = MediaEngine.getAllVoiceStatesInChannel(
					MediaEngine.guildId ?? '',
					MediaEngine.channelId ?? '',
				);
				if (
					!isStageChannelId(MediaEngine.channelId) &&
					isCameraParticipantLimitReached({voiceStates, cameraUserLimit: VOICE_CHANNEL_CAMERA_USER_LIMIT})
				) {
					return;
				}
				ModalCommands.push(
					modal(() =>
						localParticipant ? (
							<CameraPreviewModalInRoom data-flx="voice.voice-control-bar.handle-toggle-video.camera-preview-modal-in-room" />
						) : (
							<CameraPreviewModalStandalone
								isCameraEnabled={false}
								onEnableCamera={() => MediaEngine.setCameraEnabled(true)}
								data-flx="voice.voice-control-bar.handle-toggle-video.camera-preview-modal-standalone"
							/>
						),
					),
				);
			}
		} catch (error) {
			logger.error('Failed to toggle camera:', error);
		}
	}, [localParticipant, isCameraEnabled, isConnected]);
	const renderScreenShareMenu = useCallback(
		({onClose}: {onClose: () => void}) => {
			const shareContext = ActiveScreenShareSource.getShareContext() ?? 'display';
			const shareContextResolved = ActiveScreenShareSource.getPublishedSource() != null;
			const screenShareSettingsMenu = (
				<MenuGroup data-flx="voice.voice-control-bar.render-screen-share-menu.menu-group--2">
					<MenuItem
						icon={
							<GearIcon
								weight="fill"
								className={styles.icon}
								data-flx="voice.voice-control-bar.render-screen-share-menu.gear-icon"
							/>
						}
						onClick={() => openVoiceVideoSettings(onClose, 'video')}
						data-flx="voice.voice-control-bar.render-screen-share-menu.menu-item.open-video-settings"
					>
						{i18n._(VOICE_SCREEN_SHARE_SETTINGS_DESCRIPTOR)}
					</MenuItem>
				</MenuGroup>
			);
			if (isScreenShareEnabled) {
				return (
					<ActiveScreenShareMenu
						onClose={onClose}
						displayShareEnvironment={displayShareEnvironment}
						shareContext={shareContext}
						shareContextResolved={shareContextResolved}
						iconClassName={styles.icon}
						tail={screenShareSettingsMenu}
						data-flx="voice.voice-control-bar.render-screen-share-menu.active-screen-share-menu"
					/>
				);
			}
			return (
				<>
					<StreamSettingsMenuContent
						applyToLiveStream={false}
						displayShareEnvironment={displayShareEnvironment}
						shareContext={shareContext}
						shareContextResolved={shareContextResolved}
						data-flx="voice.voice-control-bar.render-screen-share-menu.stream-settings-menu-content"
					/>
					{screenShareSettingsMenu}
				</>
			);
		},
		[displayShareEnvironment, isScreenShareEnabled, i18n],
	);
	const openScreenShareMenu = useCallback(
		(event: React.MouseEvent<HTMLElement>, options?: {anchorToButton?: boolean}) => {
			if (!isConnected || screenShareDisabled) return;
			if (options?.anchorToButton) {
				openAnchoredMenu(event, renderScreenShareMenu);
				return;
			}
			openPointerMenu(event, renderScreenShareMenu);
		},
		[isConnected, openAnchoredMenu, openPointerMenu, renderScreenShareMenu, screenShareDisabled],
	);
	const handleScreenShare = useCallback(async () => {
		if (!isConnected) return;
		try {
			if (isScreenShareEnabled) {
				await MediaEngine.setScreenShareEnabled(false);
				return;
			}
			await openScreenSharePickerModal();
		} catch (error) {
			logger.error('Failed to toggle screen share:', error);
		}
	}, [isScreenShareEnabled, isConnected]);
	const handleScreenSharePreload = useCallback(() => {
		if (!isConnected || isScreenShareEnabled) {
			return;
		}
		void preloadScreenSharePickerSources();
	}, [isScreenShareEnabled, isConnected]);
	const viewerStreamKeys = selectVoiceMediaGraphViewerStreamKeys(voiceMediaGraphStore.graph);
	const focusedScreenShareStreamKey = useMemo(() => {
		if (VoiceCallLayout.pinnedParticipantSource !== VoiceTrackSource.ScreenShare) return null;
		const identity = VoiceCallLayout.pinnedParticipantIdentity;
		const channelId = MediaEngine.channelId;
		if (!identity || !channelId) return null;
		const parsedIdentity = parseVoiceParticipantIdentity(identity);
		if (!parsedIdentity.connectionId) return null;
		return getStreamKey(MediaEngine.guildId, channelId, parsedIdentity.connectionId);
	}, [
		MediaEngine.channelId,
		MediaEngine.guildId,
		VoiceCallLayout.pinnedParticipantIdentity,
		VoiceCallLayout.pinnedParticipantSource,
	]);
	const isFocusedStreamOnLocalDevice = useMemo(() => {
		if (VoiceCallLayout.pinnedParticipantSource !== VoiceTrackSource.ScreenShare) return false;
		const identity = VoiceCallLayout.pinnedParticipantIdentity;
		if (!identity) return false;
		const parsedIdentity = parseVoiceParticipantIdentity(identity);
		if (!parsedIdentity.connectionId) return false;
		return parsedIdentity.connectionId === MediaEngine.connectionId;
	}, [MediaEngine.connectionId, VoiceCallLayout.pinnedParticipantIdentity, VoiceCallLayout.pinnedParticipantSource]);
	const canStopWatchingFocusedStream =
		focusedScreenShareStreamKey != null &&
		viewerStreamKeys.includes(focusedScreenShareStreamKey) &&
		!isFocusedStreamOnLocalDevice;
	const handleStopWatching = useCallback(() => {
		if (!focusedScreenShareStreamKey) return;
		if (
			stopWatchingStreamKey(focusedScreenShareStreamKey, {
				guildId: MediaEngine.guildId,
				channelId: MediaEngine.channelId,
			})
		) {
			SoundCommands.playSound(SoundType.ViewerLeave);
		}
	}, [focusedScreenShareStreamKey, MediaEngine.channelId, MediaEngine.guildId]);
	const handleInputSettingsClick = useCallback(
		(event: React.MouseEvent<HTMLButtonElement>) => {
			if (isMobile) {
				setAudioSettingsOpen(true);
			} else {
				openAnchoredMenu(event, renderInputSettingsMenu);
			}
		},
		[isMobile, openAnchoredMenu, renderInputSettingsMenu],
	);
	const handleOutputSettingsClick = useCallback(
		(event: React.MouseEvent<HTMLButtonElement>) => {
			if (isMobile) {
				setAudioSettingsOpen(true);
			} else {
				openAnchoredMenu(event, renderOutputSettingsMenu);
			}
		},
		[isMobile, openAnchoredMenu, renderOutputSettingsMenu],
	);
	const handleMuteContextMenu = useCallback(
		(event: React.MouseEvent<HTMLButtonElement>) => {
			event.preventDefault();
			event.stopPropagation();
			if (isMobile) {
				setAudioSettingsOpen(true);
				return;
			}
			openPointerMenu(event, renderInputSettingsMenu);
		},
		[isMobile, openPointerMenu, renderInputSettingsMenu],
	);
	const handleDeafenContextMenu = useCallback(
		(event: React.MouseEvent<HTMLButtonElement>) => {
			event.preventDefault();
			event.stopPropagation();
			if (isMobile) {
				setAudioSettingsOpen(true);
				return;
			}
			openPointerMenu(event, renderOutputSettingsMenu);
		},
		[isMobile, openPointerMenu, renderOutputSettingsMenu],
	);
	const handleCameraSettingsClick = useCallback(
		(event: React.MouseEvent<HTMLButtonElement>) => {
			if (isMobile) {
				setCameraSettingsOpen(true);
			} else {
				openAnchoredMenu(event, renderCameraSettingsMenu);
			}
		},
		[isMobile, openAnchoredMenu, renderCameraSettingsMenu],
	);
	const handleCameraSettingsContextMenu = useCallback(
		(event: React.MouseEvent<HTMLButtonElement>) => {
			event.preventDefault();
			event.stopPropagation();
			if (isMobile) {
				setCameraSettingsOpen(true);
				return;
			}
			openPointerMenu(event, renderCameraSettingsMenu);
		},
		[isMobile, openPointerMenu, renderCameraSettingsMenu],
	);
	const handleMoreOptionsClick = useCallback(
		(event: React.MouseEvent<HTMLButtonElement>) => {
			if (isMobile) {
				setMoreOptionsOpen(true);
			} else {
				openAnchoredMenu(event, ({onClose}) => (
					<VoiceMoreOptionsMenu
						onClose={onClose}
						data-flx="voice.voice-control-bar.handle-more-options-click.voice-more-options-menu"
					/>
				));
			}
		},
		[isMobile, openAnchoredMenu],
	);
	const controlState = transitionVoiceControlBarState({
		...cameraSignals,
		isDeafened,
		isGuildMuted,
		isGuildDeafened,
		isPermissionMuted,
		isPushToTalkEffective,
		isSelfMuted: effectiveAudioState.effectiveMute || muteReason === 'self',
		effectiveMuted,
		isScreenShareEnabled,
		screenShareDisabled,
	});
	const getMuteTooltipLabel = useCallback(
		(label: VoiceControlBarMuteLabel) => {
			switch (label) {
				case 'moderatorDeafened':
					return getVoiceDeafenedByModeratorsStatusLabel(i18n, true);
				case 'moderatorMuted':
					return i18n._(VOICE_MUTED_BY_MODERATORS_DESCRIPTOR);
				case 'permissionMuted':
					return i18n._(VOICE_NO_SPEAK_PERMISSION_DESCRIPTOR);
				case 'pushToTalkHoldHint':
					return pushToTalkHoldLabel;
				case 'unmute':
					return i18n._(UNMUTE_DESCRIPTOR);
				default:
					return i18n._(MUTE_DESCRIPTOR);
			}
		},
		[i18n, pushToTalkHoldLabel],
	);
	const getDeafenTooltipLabel = useCallback(
		(label: VoiceControlBarDeafenLabel) => {
			switch (label) {
				case 'moderatorDeafened':
					return getVoiceDeafenedByModeratorsStatusLabel(i18n, true);
				case 'undeafen':
					return i18n._(VOICE_UNDEAFEN_DESCRIPTOR);
				default:
					return i18n._(VOICE_DEAFEN_DESCRIPTOR);
			}
		},
		[i18n],
	);
	const getScreenShareTooltipLabel = useCallback(
		(label: VoiceControlBarScreenShareLabel) => {
			switch (label) {
				case 'noPermission':
					return i18n._(NO_SCREEN_SHARE_PERMISSION_DESCRIPTOR);
				case 'end':
					return i18n._(END_SCREEN_SHARE_DESCRIPTOR);
				default:
					return i18n._(VOICE_SHARE_SCREEN_DESCRIPTOR);
			}
		},
		[i18n],
	);
	const muteControlLabel = getMuteTooltipLabel(controlState.mute.label);
	const deafenControlLabel = getDeafenTooltipLabel(controlState.deafen.label);
	const cameraControlLabel = getVoiceCameraControlLabel(i18n, controlState.camera.label);
	const screenShareControlLabel = getScreenShareTooltipLabel(controlState.screenShare.label);
	const isMuteToggleLocked = controlState.mute.disabled;
	const isMutePressed = controlState.mute.pressed;
	const isDeafenLocked = controlState.deafen.disabled;
	const isDeafenPressed = controlState.deafen.pressed;
	const cameraDisabled = controlState.camera.disabled;
	const resolvedScreenShareDisabled = controlState.screenShare.disabled;
	const inputSettingsLabel = isMobile ? i18n._(AUDIO_SETTINGS_DESCRIPTOR) : i18n._(VOICE_INPUT_SETTINGS_DESCRIPTOR);
	const outputSettingsLabel = isMobile ? i18n._(AUDIO_SETTINGS_DESCRIPTOR) : i18n._(VOICE_OUTPUT_SETTINGS_DESCRIPTOR);
	const cameraSettingsLabel = i18n._(VOICE_CAMERA_SETTINGS_DESCRIPTOR);
	const screenShareSettingsLabel = i18n._(VOICE_SCREEN_SHARE_SETTINGS_DESCRIPTOR);
	const stageChannel = channelId && isStageChannelId(channelId) ? (Channels.getChannel(channelId) ?? null) : null;
	const handleLeaveClick = () => leaveVoiceChannelAsUser({fromLeaveButton: true});
	const micControl = (
		<div className={styles.buttonContainer} data-flx="voice.voice-control-bar.voice-control-bar-inner.button-container">
			<Tooltip
				text={() => (
					<TooltipWithKeybind
						label={muteControlLabel}
						action={isMuteToggleLocked ? undefined : 'voice_toggle_mute'}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip-with-keybind"
					/>
				)}
				data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip"
			>
				<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring">
					<div data-flx="voice.voice-control-bar.voice-control-bar-inner.div">
						<button
							type="button"
							className={clsx(
								styles.button,
								isMutePressed ? styles.buttonMuted : styles.buttonUnmuted,
								isMuteToggleLocked && 'disabled',
							)}
							onClick={isMuteToggleLocked ? undefined : handleToggleMute}
							onContextMenu={handleMuteContextMenu}
							disabled={isMuteToggleLocked}
							aria-label={muteControlLabel}
							aria-pressed={isMutePressed}
							data-flx="voice.voice-control-bar.voice-control-bar-inner.button.undefined"
						>
							{isMutePressed ? (
								<MicrophoneSlashIcon
									weight="fill"
									className={styles.icon}
									data-flx="voice.voice-control-bar.voice-control-bar-inner.icon"
								/>
							) : (
								<MicrophoneIcon
									weight="fill"
									className={styles.icon}
									data-flx="voice.voice-control-bar.voice-control-bar-inner.icon--2"
								/>
							)}
						</button>
					</div>
				</FocusRing>
			</Tooltip>
			<Tooltip text={inputSettingsLabel} data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip--2">
				<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring--2">
					<button
						type="button"
						className={styles.settingsButton}
						onClick={handleInputSettingsClick}
						aria-label={inputSettingsLabel}
						aria-haspopup={isMobile ? 'dialog' : 'menu'}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.settings-button.input-settings-click"
					>
						<CaretDownIcon
							weight="bold"
							className={styles.iconSmall}
							data-flx="voice.voice-control-bar.voice-control-bar-inner.icon-small"
						/>
					</button>
				</FocusRing>
			</Tooltip>
		</div>
	);
	const outputControl = (
		<div
			className={styles.buttonContainer}
			data-flx="voice.voice-control-bar.voice-control-bar-inner.button-container.output-settings"
		>
			<Tooltip
				text={() => (
					<TooltipWithKeybind
						label={deafenControlLabel}
						action={isDeafenLocked ? undefined : 'voice_toggle_deafen'}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip-with-keybind--2"
					/>
				)}
				data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip--3"
			>
				<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring--3">
					<div data-flx="voice.voice-control-bar.voice-control-bar-inner.div--2">
						<button
							type="button"
							className={clsx(
								styles.button,
								isDeafenPressed ? styles.buttonDeafened : styles.buttonUnmuted,
								isDeafenLocked && 'disabled',
							)}
							onClick={isDeafenLocked ? undefined : handleToggleDeafen}
							onContextMenu={handleDeafenContextMenu}
							disabled={isDeafenLocked}
							aria-label={deafenControlLabel}
							aria-pressed={isDeafenPressed}
							data-flx="voice.voice-control-bar.voice-control-bar-inner.button.undefined--2"
						>
							{isDeafenPressed ? (
								<SpeakerSlashIcon
									weight="fill"
									className={styles.icon}
									data-flx="voice.voice-control-bar.voice-control-bar-inner.icon--3"
								/>
							) : (
								<SpeakerHighIcon
									weight="fill"
									className={styles.icon}
									data-flx="voice.voice-control-bar.voice-control-bar-inner.icon--4"
								/>
							)}
						</button>
					</div>
				</FocusRing>
			</Tooltip>
			<Tooltip
				text={outputSettingsLabel}
				data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip.output-settings"
			>
				<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring.output-settings">
					<button
						type="button"
						className={styles.settingsButton}
						onClick={handleOutputSettingsClick}
						aria-label={outputSettingsLabel}
						aria-haspopup={isMobile ? 'dialog' : 'menu'}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.settings-button.output-settings-click"
					>
						<CaretDownIcon
							weight="bold"
							className={styles.iconSmall}
							data-flx="voice.voice-control-bar.voice-control-bar-inner.icon-small.output-settings"
						/>
					</button>
				</FocusRing>
			</Tooltip>
		</div>
	);
	const cameraControl = (
		<div
			className={styles.buttonContainer}
			data-flx="voice.voice-control-bar.voice-control-bar-inner.button-container--2"
		>
			<Tooltip
				text={() => (
					<TooltipWithKeybind
						label={cameraControlLabel}
						action={cameraDisabled ? undefined : 'voice_toggle_camera'}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip-with-keybind--camera"
					/>
				)}
				data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip--4"
			>
				<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring--4">
					<button
						type="button"
						className={clsx(styles.button, isCameraEnabled ? styles.buttonCameraOn : styles.buttonCameraOff)}
						onClick={cameraDisabled ? undefined : handleToggleVideo}
						onContextMenu={cameraDisabled ? undefined : handleCameraSettingsContextMenu}
						disabled={cameraDisabled}
						aria-label={cameraControlLabel}
						aria-pressed={isCameraEnabled}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.button.undefined--3"
					>
						{isCameraEnabled ? (
							<VideoCameraIcon
								weight="fill"
								className={styles.icon}
								data-flx="voice.voice-control-bar.voice-control-bar-inner.icon--5"
							/>
						) : (
							<VideoCameraSlashIcon
								weight="fill"
								className={styles.icon}
								data-flx="voice.voice-control-bar.voice-control-bar-inner.icon--6"
							/>
						)}
					</button>
				</FocusRing>
			</Tooltip>
			<Tooltip text={cameraSettingsLabel} data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip--5">
				<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring--5">
					<button
						type="button"
						className={styles.settingsButton}
						onClick={handleCameraSettingsClick}
						aria-label={cameraSettingsLabel}
						aria-haspopup={isMobile ? 'dialog' : 'menu'}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.settings-button.camera-settings-click"
					>
						<CaretDownIcon
							weight="bold"
							className={styles.iconSmall}
							data-flx="voice.voice-control-bar.voice-control-bar-inner.icon-small--2"
						/>
					</button>
				</FocusRing>
			</Tooltip>
		</div>
	);
	const screenShareControl = (
		<div
			className={styles.buttonContainer}
			data-flx="voice.voice-control-bar.voice-control-bar-inner.button-container.screen-share-settings"
		>
			<Tooltip
				text={
					isFluxerVoiceSwitchOn()
						? () => (
								<TooltipWithKeybind
									label={screenShareControlLabel}
									action={resolvedScreenShareDisabled ? undefined : 'voice_toggle_screen_share'}
									data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip-with-keybind--screen-share"
								/>
							)
						: screenShareControlLabel
				}
				data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip--6"
			>
				<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring--6">
					<button
						type="button"
						className={clsx(
							styles.button,
							isScreenShareEnabled ? styles.buttonScreenShareOn : styles.buttonScreenShareOff,
						)}
						onClick={resolvedScreenShareDisabled ? undefined : () => void handleScreenShare()}
						onContextMenu={resolvedScreenShareDisabled ? undefined : openScreenShareMenu}
						onFocus={resolvedScreenShareDisabled ? undefined : handleScreenSharePreload}
						onPointerEnter={resolvedScreenShareDisabled ? undefined : handleScreenSharePreload}
						disabled={resolvedScreenShareDisabled}
						aria-label={screenShareControlLabel}
						aria-pressed={isScreenShareEnabled}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.button.undefined--4"
					>
						<MonitorArrowUpIcon
							weight="bold"
							className={styles.icon}
							data-flx="voice.voice-control-bar.voice-control-bar-inner.icon--7"
						/>
					</button>
				</FocusRing>
			</Tooltip>
			<Tooltip
				text={screenShareSettingsLabel}
				data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip.screen-share-settings"
			>
				<FocusRing
					offset={-2}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring.screen-share-settings"
				>
					<button
						type="button"
						className={styles.settingsButton}
						onClick={(event) => openScreenShareMenu(event, {anchorToButton: true})}
						onFocus={resolvedScreenShareDisabled ? undefined : handleScreenSharePreload}
						onPointerEnter={resolvedScreenShareDisabled ? undefined : handleScreenSharePreload}
						disabled={resolvedScreenShareDisabled}
						aria-label={screenShareSettingsLabel}
						aria-haspopup="menu"
						data-flx="voice.voice-control-bar.voice-control-bar-inner.settings-button.screen-share-settings-click"
					>
						<CaretDownIcon
							weight="bold"
							className={styles.iconSmall}
							data-flx="voice.voice-control-bar.voice-control-bar-inner.icon-small.screen-share-settings"
						/>
					</button>
				</FocusRing>
			</Tooltip>
		</div>
	);
	const separator = (
		<span
			className={styles.buttonSeparator}
			aria-hidden="true"
			data-flx="voice.voice-control-bar.voice-control-bar-inner.button-separator"
		/>
	);
	const disconnectControl = (
		<Tooltip text={disconnectLabel} data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip--8">
			<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring--8">
				<button
					type="button"
					className={clsx(styles.button, styles.buttonDisconnect)}
					onClick={handleLeaveClick}
					aria-label={disconnectLabel}
					{...{[VOICE_STAGE_SLOT_PRIMARY_ATTRIBUTE]: ''}}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.button.disconnect"
				>
					<PhoneXIcon
						weight="fill"
						className={styles.icon}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.icon--9"
					/>
				</button>
			</FocusRing>
		</Tooltip>
	);
	const moreOptionsControl = (
		<Tooltip
			text={i18n._(MORE_OPTIONS_DESCRIPTOR)}
			data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip--7"
		>
			<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring--7">
				<button
					type="button"
					className={clsx(styles.button, styles.buttonMoreOptions)}
					onClick={handleMoreOptionsClick}
					aria-label={i18n._(MORE_OPTIONS_DESCRIPTOR)}
					aria-haspopup={isMobile ? 'dialog' : 'menu'}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.button.more-options-click"
				>
					<DotsThreeIcon
						weight="bold"
						className={styles.icon}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.icon--8"
					/>
				</button>
			</FocusRing>
		</Tooltip>
	);
	const mobileControls: Array<MobileVoiceControl> = ['mute', 'deafen', 'camera', 'screenShare'];
	if (canStopWatchingFocusedStream) mobileControls.push('stopWatching');
	const mobileLayout = layoutMobileVoiceControls({
		controls: mobileControls,
		availableWidthPx: mobileBarMetrics?.widthPx ?? window.innerWidth,
		textScale: mobileBarMetrics?.textScale ?? 1,
	});
	const mobileMenuItems: Record<MobileVoiceControl, MenuItemType> = {
		mute: {
			icon: isMutePressed ? (
				<MicrophoneSlashIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.voice-control-bar.voice-control-bar-inner.microphone-slash-icon"
				/>
			) : (
				<MicrophoneIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.voice-control-bar.voice-control-bar-inner.microphone-icon"
				/>
			),
			label: muteControlLabel,
			onClick: handleToggleMute,
			disabled: isMuteToggleLocked,
		},
		deafen: {
			icon: isDeafenPressed ? (
				<SpeakerSlashIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.voice-control-bar.voice-control-bar-inner.speaker-slash-icon"
				/>
			) : (
				<SpeakerHighIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.voice-control-bar.voice-control-bar-inner.speaker-high-icon"
				/>
			),
			label: deafenControlLabel,
			onClick: handleToggleDeafen,
			disabled: isDeafenLocked,
		},
		camera: {
			icon: isCameraEnabled ? (
				<VideoCameraIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.voice-control-bar.voice-control-bar-inner.video-camera-icon"
				/>
			) : (
				<VideoCameraSlashIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.voice-control-bar.voice-control-bar-inner.video-camera-slash-icon"
				/>
			),
			label: cameraControlLabel,
			onClick: () => void handleToggleVideo(),
			disabled: cameraDisabled,
		},
		screenShare: {
			icon: (
				<MonitorArrowUpIcon
					size={remFromPx(20)}
					weight="bold"
					data-flx="voice.voice-control-bar.voice-control-bar-inner.monitor-arrow-up-icon"
				/>
			),
			label: screenShareControlLabel,
			onClick: () => void handleScreenShare(),
			disabled: resolvedScreenShareDisabled,
		},
		stopWatching: {
			icon: (
				<EyeSlashIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.voice-control-bar.voice-control-bar-inner.eye-slash-icon"
				/>
			),
			label: i18n._(STOP_WATCHING_STREAM_DESCRIPTOR),
			onClick: handleStopWatching,
			danger: true,
		},
	};
	const soundboardMenuItem: MenuItemType = {
		icon: (
			<WaveformIcon
				size={remFromPx(20)}
				weight="bold"
				data-flx="voice.voice-control-bar.voice-control-bar-inner.waveform-icon"
			/>
		),
		label: i18n._(SOUNDBOARD_TITLE_DESCRIPTOR),
		onClick: openSoundboardPickerModal,
	};
	const gardenMenuItem: MenuItemType = {
		icon: (
			<PottedPlantIcon
				size={remFromPx(20)}
				weight="fill"
				data-flx="voice.voice-control-bar.voice-control-bar-inner.potted-plant-icon"
			/>
		),
		label: CALL_GARDEN_TITLE,
		onClick: openGarden,
	};
	const mobileBarControls: Record<MobileVoiceBarControl, React.ReactNode> = {
		mute: micControl,
		deafen: outputControl,
		camera: cameraControl,
	};
	const mobileSheets = isMobile ? (
		<>
			<VoiceAudioSettingsBottomSheet
				isOpen={audioSettingsOpen}
				onClose={() => setAudioSettingsOpen(false)}
				data-flx="voice.voice-control-bar.voice-control-bar-inner.voice-audio-settings-bottom-sheet"
			/>
			<VoiceCameraSettingsBottomSheet
				isOpen={cameraSettingsOpen}
				onClose={() => setCameraSettingsOpen(false)}
				data-flx="voice.voice-control-bar.voice-control-bar-inner.voice-camera-settings-bottom-sheet"
			/>
			<VoiceMoreOptionsBottomSheet
				isOpen={moreOptionsOpen}
				onClose={() => setMoreOptionsOpen(false)}
				callItems={
					stageChannel
						? []
						: [
								...mobileLayout.more.map((control) => mobileMenuItems[control]),
								...(isSoundboardEnabled() ? [soundboardMenuItem] : []),
								gardenMenuItem,
							]
				}
				data-flx="voice.voice-control-bar.voice-control-bar-inner.voice-more-options-bottom-sheet"
			/>
		</>
	) : null;
	const stageSpeaker = stageRole === 'speaker';
	const moreControl = stageChannel ? (
		<StageMenuButton
			channel={stageChannel}
			className={clsx(styles.button, styles.buttonMoreOptions)}
			iconClassName={styles.icon}
			iconSize={24}
			placement="bar"
			data-flx="voice.voice-control-bar.voice-control-bar-inner.stage-menu-button"
		/>
	) : (
		moreOptionsControl
	);
	if (isMobile && !stageChannel) {
		return (
			<div
				ref={setMobileBarNode}
				className={clsx(styles.container, styles.containerMobile)}
				style={
					{
						'--vc-button-size': `${mobileLayout.buttonSizePx}px`,
						'--vc-button-gap': `${mobileLayout.gapPx}px`,
						'--vc-container-padding': `${mobileLayout.paddingPx}px`,
					} as React.CSSProperties
				}
				data-voice-call-control-bar
				data-flx="voice.voice-control-bar.voice-control-bar-inner.container"
			>
				{mobileLayout.bar.map((control) => (
					<Fragment key={control}>{mobileBarControls[control]}</Fragment>
				))}
				{moreOptionsControl}
				{disconnectControl}
				{mobileSheets}
			</div>
		);
	}
	const mobileStage = isMobile && stageChannel !== null;
	const stageLayout = mobileStage
		? layoutMobileStageControls({
				slots: stageSpeaker ? 7 : 4,
				availableWidthPx:
					(mobileBarMetrics?.widthPx ?? window.innerWidth) - 2 * (mobileLayout.paddingPx + MOBILE_BAR_BORDER_PX),
				textScale: mobileBarMetrics?.textScale ?? 1,
			})
		: null;
	return (
		<div
			ref={mobileStage ? setMobileBarNode : undefined}
			className={clsx(styles.container, mobileStage && styles.containerMobile)}
			style={
				stageLayout
					? ({
							'--vc-button-size': `${stageLayout.buttonSizePx}px`,
							'--vc-button-gap': `${stageLayout.gapPx}px`,
							'--vc-container-padding': `${mobileLayout.paddingPx}px`,
						} as React.CSSProperties)
					: undefined
			}
			data-voice-call-control-bar
			data-flx="voice.voice-control-bar.voice-control-bar-inner.container"
		>
			{stageChannel ? (
				<StageControlSlot
					shown={stageSpeaker}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.stage-control-slot.mic"
				>
					{micControl}
				</StageControlSlot>
			) : (
				micControl
			)}
			{outputControl}
			{stageChannel ? (
				<StageControlSlot
					shown={stageSpeaker}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.stage-control-slot.camera"
				>
					{cameraControl}
				</StageControlSlot>
			) : (
				cameraControl
			)}
			{stageChannel ? (
				<StageControlSlot
					shown={stageSpeaker}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.stage-control-slot.screen-share"
				>
					{screenShareControl}
				</StageControlSlot>
			) : (
				screenShareControl
			)}
			{!stageChannel && (
				<SoundboardControlButton
					className={clsx(styles.button, styles.buttonMoreOptions)}
					activeClassName={styles.buttonCameraOn}
					iconClassName={styles.icon}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.soundboard-control-button"
				/>
			)}
			{!stageChannel && (
				<GardenButton
					className={clsx(styles.button, styles.buttonMoreOptions)}
					activeClassName={styles.buttonCameraOn}
					iconClassName={styles.icon}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.garden-button"
				/>
			)}
			{!stageChannel && (
				<QuestButton
					className={clsx(styles.button, styles.buttonMoreOptions)}
					activeClassName={styles.buttonCameraOn}
					iconClassName={styles.icon}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.quest-button"
				/>
			)}
			{stageChannel && (
				<StageRoleControls
					channel={stageChannel}
					role={stageRole}
					className={styles.button}
					activeClassName={styles.buttonCameraOn}
					iconClassName={styles.icon}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.stage-role-controls"
				/>
			)}
			{stageChannel && canManageStageSpeakers(stageChannel) && (
				<StageControlSlot
					shown={stageRole === 'audience' || stageRole === 'requesting'}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.stage-control-slot.hand"
				>
					<StageHandButton
						channel={stageChannel}
						role={stageRole}
						className={styles.button}
						activeClassName={styles.buttonCameraOn}
						iconClassName={styles.icon}
						data-flx="voice.voice-control-bar.voice-control-bar-inner.stage-hand-button"
					/>
				</StageControlSlot>
			)}
			{moreControl}
			{separator}
			{disconnectControl}
			{canStopWatchingFocusedStream && (
				<Tooltip
					text={i18n._(STOP_WATCHING_STREAM_DESCRIPTOR)}
					data-flx="voice.voice-control-bar.voice-control-bar-inner.tooltip--9"
				>
					<FocusRing offset={-2} data-flx="voice.voice-control-bar.voice-control-bar-inner.focus-ring--9">
						<button
							type="button"
							className={styles.stopWatchingButton}
							onClick={handleStopWatching}
							aria-label={i18n._(STOP_WATCHING_STREAM_DESCRIPTOR)}
							data-flx="voice.voice-control-bar.voice-control-bar-inner.stop-watching-button"
						>
							<EyeSlashIcon
								weight="fill"
								className={styles.icon}
								data-flx="voice.voice-control-bar.voice-control-bar-inner.icon--10"
							/>
						</button>
					</FocusRing>
				</Tooltip>
			)}
			{mobileSheets}
		</div>
	);
});
function StageControlSlot({shown, children}: {shown: boolean; children: React.ReactNode}) {
	return (
		<div
			className={clsx(styles.stageSlot, !shown && styles.stageSlotHidden)}
			aria-hidden={shown ? undefined : true}
			inert={!shown}
			data-flx="voice.voice-control-bar.stage-control-slot.slot"
		>
			<div className={styles.stageSlotInner} data-flx="voice.voice-control-bar.stage-control-slot.inner">
				{children}
			</div>
		</div>
	);
}

export const VoiceControlBar = observer(() =>
	isFluxerVoiceSwitchOn() ? (
		<FluxerVoiceControlBar data-flx="voice.voice-control-bar.fluxer-voice-control-bar" />
	) : (
		<LiveKitVoiceControlBar data-flx="voice.voice-control-bar.live-kit-voice-control-bar" />
	),
);

const FluxerVoiceControlBar = observer(() => {
	const room = MediaEngine.room;
	const hasNativeVoiceSession = !room && MediaEngine.connected;
	const channelId = MediaEngine.channelId;
	const joiningStage = MediaEngine.connecting && isStageChannelId(channelId) && !StageStartDraft.hidesStage(channelId);
	if (!room && !hasNativeVoiceSession && !joiningStage) return null;
	return <VoiceControlBarInner data-flx="voice.voice-control-bar.voice-control-bar-inner" />;
});

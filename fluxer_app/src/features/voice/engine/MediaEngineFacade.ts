// SPDX-License-Identifier: AGPL-3.0-or-later

import assert from 'node:assert/strict';
import {showGenericErrorModal} from '@app/features/app/components/alerts/GenericErrorModalCommands';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import Channels from '@app/features/channel/state/Channels';
import {
	acquireDesktopVoiceLease,
	type DesktopVoiceLease,
	keepDesktopVoiceLeaseDuring,
} from '@app/features/desktop_tabs/state/VoiceLeaseClient';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import type {GatewayErrorData} from '@app/features/gateway/transport/GatewaySocket';
import type {GuildReadyData} from '@app/features/gateway/types/GatewayGuildTypes';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import Guilds from '@app/features/guild/state/Guilds';
import {SOMETHING_WENT_WRONG_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import Keybind from '@app/features/input/state/InputKeybind';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import MediaPermission from '@app/features/permissions/system/state/MediaPermission';
import NativePermission from '@app/features/permissions/system/state/NativePermission';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import {isInsecureBrowserContext} from '@app/features/platform/utils/SecureContext';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as SoundCommands from '@app/features/ui/commands/SoundCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import Idle from '@app/features/ui/state/Idle';
import {getElectronAPI, isDesktop} from '@app/features/ui/utils/NativeUtils';
import Users from '@app/features/user/state/Users';
import {openAccountGateFlow} from '@app/features/user/utils/AccountGatePresentation';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {
	type ConnectionQuality as LiveKitConnectionQuality,
	type Participant,
	type Room,
	type ScreenShareCaptureOptions,
	Track,
	type TrackPublishOptions,
} from '@app/features/voice/call/CallModel';
import {isNonSfuRoom} from '@app/features/voice/call/CallRoomEngine';
import {showFluxerVoiceRefusalModal} from '@app/features/voice/components/alerts/FluxerVoiceRefusalModal';
import {VoiceP2pPeerFailedModal} from '@app/features/voice/components/alerts/VoiceP2pPeerFailedModal';
import {getStreamKey, parseStreamKey} from '@app/features/voice/components/StreamKeys';
import {pushActiveStreamSettings} from '@app/features/voice/components/StreamSettingsMenuContent';
import {voiceStatsDB} from '@app/features/voice/diagnostics/VoiceStatsDB';
import FluxerVoiceGoLive from '@app/features/voice/engine/fluxer_voice/FluxerVoiceGoLive';
import {
	activeFluxerVoiceQualityLimits,
	FluxerVoiceAppFailure,
	type FluxerVoiceEndNotice,
	fluxerVoiceMeshUnreachable,
	fluxerVoiceRoomCaptureProcessing,
	fluxerVoiceRoomEndNotice,
	fluxerVoiceRoomIgnoresServerUpdate,
	fluxerVoiceRoomNativeCapture,
	fluxerVoiceRoomPlayoutContext,
	fluxerVoiceRoomRegionId,
	fluxerVoiceRoomServerLost,
	fluxerVoiceRoomStatsBlock,
	isFluxerVoiceRoom,
	rejoinFluxerVoiceRoomForStall,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {takesOverStream} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceStreamOwners';
import {
	createMediaEngineFacadeSnapshot,
	isMediaEngineAbandonEchoForRetry,
	isMediaEngineExpiryOfLiveAttempt,
	type MediaEngineFacadeEvent,
	type MediaEngineFacadeP2pRefusal,
	type MediaEngineFacadePendingSessionRestore,
	type MediaEngineFacadeSnapshot,
	selectMediaEngineConnectRequestDecision,
	selectMediaEngineGatewayErrorDecision,
	shouldCancelMediaEngineReconnectForServerVoiceStateRemoval,
	shouldImmediatelyDisconnectMediaEngineForServerVoiceStateRemoval,
	shouldRunMediaEngineDeferredDisconnect,
	transitionMediaEngineFacadeSnapshot,
} from '@app/features/voice/engine/MediaEngineFacadeStateMachine';
import {
	AFK_CHECK_INTERVAL_MS,
	DEFERRED_DISCONNECT_TIMEOUT_MS,
	RECONNECT_SUCCEEDED_PICK_A_SCREEN_AGAIN_IF_YOU_DESCRIPTOR,
	STAGE_CLIENT_UNSUPPORTED_DESCRIPTOR,
	STAGE_FULL_DESCRIPTOR,
	STAGE_UNAVAILABLE_DESCRIPTOR,
	VOICE_CHANNEL_NO_LONGER_AVAILABLE_DESCRIPTOR,
	VOICE_CONNECTION_FAILED_DESCRIPTOR,
	VOICE_CONNECTION_LIMIT_REACHED_DESCRIPTOR,
	VOICE_CONNECTION_LOST_DESCRIPTOR,
	VOICE_E2EE_NEEDS_HTTPS_DESCRIPTOR,
	VOICE_E2EE_REQUIRED_CALL_DESCRIPTOR,
	VOICE_E2EE_REQUIRED_DESCRIPTOR,
	VOICE_ENGINE_STOPPED_DESCRIPTOR,
	VOICE_ENGINE_UNAVAILABLE_DESCRIPTOR,
	VOICE_NOT_CONFIGURED_DESCRIPTOR,
	YOU_CAN_T_JOIN_WHILE_YOU_RE_ON_DESCRIPTOR,
} from '@app/features/voice/engine/media_engine_facade/shared';
import {
	createVoiceSessionRestoreSync,
	saveCurrentVoiceSessionRestoreSnapshot,
	type VoiceSessionRestoreSyncHandle,
} from '@app/features/voice/engine/media_engine_facade/VoiceSessionRestoreSync';
import VoiceMeshPeers from '@app/features/voice/engine/mesh/VoiceMeshPeers';
import {isVoiceMeshRoom} from '@app/features/voice/engine/mesh/VoiceMeshRoom';
import ScreenShareCodecNegotiation from '@app/features/voice/engine/ScreenShareCodecNegotiation';
import ScreenSharePublicationMigration from '@app/features/voice/engine/ScreenSharePublicationMigration';
import {ServerMoveCameraHold} from '@app/features/voice/engine/ServerMoveCameraHold';
import {
	type ServerMoveConnection,
	type ServerMoveTeardown,
	ServerMoveUpdateHold,
} from '@app/features/voice/engine/ServerMoveUpdateHold';
import {Store, useStoreVersion} from '@app/features/voice/engine/Store';
import {shouldMoveToAfkOnTick} from '@app/features/voice/engine/VoiceAfkTracking';
import type {VoiceAudibleInput} from '@app/features/voice/engine/VoiceAudible';
import {getVoiceAudioControlsFromAppState} from '@app/features/voice/engine/VoiceAudioControls';
import type {VoiceCallSlotSignals, VoiceCallTarget} from '@app/features/voice/engine/VoiceCallSlot';
import {bindCameraDeviceSync} from '@app/features/voice/engine/VoiceCameraDeviceSync';
import {
	fluxerVoiceRefusalOfLastJoin,
	sendVoiceStateConnect,
	sendVoiceStateDisconnect,
	syncVoiceStateToServer,
} from '@app/features/voice/engine/VoiceChannelConnector';
import type {
	VoiceConnectionFailureReason,
	VoiceConnectionInPlaceFailure,
	VoiceConnectionLocalDisconnectReason,
} from '@app/features/voice/engine/VoiceConnectionStateMachine';
import {VoiceConnectRequestGate} from '@app/features/voice/engine/VoiceConnectRequestGate';
import {getEffectiveAudioState} from '@app/features/voice/engine/VoiceEffectiveAudioState';
import {requestOwnEntranceSound} from '@app/features/voice/engine/VoiceEntranceSoundRequest';
import type {NormalizedVoiceState} from '@app/features/voice/engine/VoiceGatewayStateMachine';
import {
	noteLocalVoiceActivity,
	noteLocalVoiceActivityFromSnapshot,
} from '@app/features/voice/engine/VoiceIdleActivityBridge';
import {
	p2pConsentIntent,
	requestP2pConsent,
	runVoiceJoinPreflight,
	showVoiceAgeRestrictedNotice,
	showVoiceChannelFullModal,
	type VoiceJoinPreflightStep,
} from '@app/features/voice/engine/VoiceJoinPreflight';
import {
	createVoiceLocalAudioReconcileCoalescerSnapshot,
	selectVoiceLocalAudioReconcileCoalescedCount,
	selectVoiceLocalAudioReconcileRunReasons,
	shouldStartVoiceLocalAudioReconcileRun,
	shouldWarnAboutVoiceLocalAudioReconcileFollowUpRuns,
	transitionVoiceLocalAudioReconcileCoalescerSnapshot,
	type VoiceLocalAudioReconcileCoalescerSnapshot,
} from '@app/features/voice/engine/VoiceLocalAudioReconcilePolicy';
import {normalizeVoiceMediaGraphViewerStreamKeys} from '@app/features/voice/engine/VoiceMediaGraph';
import {startVoiceMediaGraphTimerScheduler} from '@app/features/voice/engine/VoiceMediaGraphTimerScheduler';
import type {VoiceMediaWatchSample} from '@app/features/voice/engine/VoiceMediaWatch';
import {silenceRoomOutbound} from '@app/features/voice/engine/VoiceOutboundSilence';
import {bindOutputDeviceSync, reopenVoiceOutputDevice} from '@app/features/voice/engine/VoiceOutputDeviceSync';
import type {LivekitParticipantSnapshot} from '@app/features/voice/engine/VoiceParticipantStateMachine';
import {bindRoomEvents, type RoomEventDependencies} from '@app/features/voice/engine/VoiceRoomEventBinder';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {spectatorSound} from '@app/features/voice/engine/VoiceSpectatorSounds';
import type {VoiceStateSyncPartial, VoiceStateSyncPayload} from '@app/features/voice/engine/VoiceStateSyncTypes';
import {
	addWatchedStreamKey,
	deferStopWatchingStreamKey,
	getWatchedStreamKeys,
	normalizeStreamGuildId,
	reconcileWatchedStreamSubscriptions,
	replaceWatchedStreamKeys,
	stopWatchingStreamKey,
} from '@app/features/voice/engine/VoiceStreamWatchState';
import {
	escalatesTeardown,
	planFluxerVoiceEndNotice,
	planVoiceTeardown,
	showsGenericConnectFailureToast,
	type VoiceEndNoticeToast,
	type VoiceTeardownReason,
} from '@app/features/voice/engine/VoiceTeardownPlan';
import {
	getLocalMicrophonePublications,
	unpublishLocalMediaPublications,
} from '@app/features/voice/engine/VoiceTrackPublicationUtils';
import {type VoiceConnectionQuality, VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import {bindVoiceEngineV2AppAudioPreferencesSync} from '@app/features/voice/engine/v2/VoiceEngineV2AppAudioPreferencesSyncBinding';
import {getCameraCaptureDimensions} from '@app/features/voice/engine/v2/VoiceEngineV2AppCameraResolutionPresets';
import voiceEngineV2AppConnectionHostAdapter, {
	type FluxerVoiceHandlers,
	type VoiceServerUpdateData,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppConnectionHostAdapter';
import {
	createVoiceEngineV2AppControllerHost,
	type VoiceEngineV2AppControllerHost,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppControllerHost';
import voiceEngineV2AppDebugEventSinkHostAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppDebugEventSinkHostAdapter';
import {createVoiceEngineV2AppEventLogSpillLoggerSink} from '@app/features/voice/engine/v2/VoiceEngineV2AppEventLogSpillLoggerSink';
import type {VoiceEngineV2AppLifecycleDisposable} from '@app/features/voice/engine/v2/VoiceEngineV2AppLifecycleAdapter';
import voiceEngineV2AppMediaExecutionAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppMediaExecutionAdapter';
import voiceEngineV2AppMediaStateAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppMediaStateAdapter';
import {
	createVoiceEngineV2AppParticipantAdapter,
	type VoiceEngineV2AppParticipantAdapter,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppParticipantAdapter';
import VoiceEngineV2AppPermissionAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppPermissionAdapter';
import {
	createVoiceEngineV2AppIngestionPort,
	createVoiceEngineV2AppProductionHostPorts,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppProductionHostPorts';
import {
	createVoiceEngineV2AppProjectionStore,
	type VoiceEngineV2AppProjectionStore,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppProjectionStore';
import VoiceEngineV2AppRemoteSpeakingAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppRemoteSpeakingAdapter';
import type {VoiceEngineV2AppScreenShareControllerGateway} from '@app/features/voice/engine/v2/VoiceEngineV2AppScreenShareControllerRouting';
import voiceEngineV2AppScreenShareExecutionAdapter, {
	type DeviceScreenShareCaptureOptions,
	type ScreenShareReconnectSnapshot,
	shouldRestoreScreenShareAfterReconnect,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppScreenShareExecutionAdapter';
import {
	selectVoiceEngineV2AppSelfMuteForVoiceStatePayload,
	selectVoiceEngineV2AppTransmitMutedForVoiceStatePayload,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppSelectors';
import {VoiceEngineV2AppSourceLifecycleBridge} from '@app/features/voice/engine/v2/VoiceEngineV2AppSourceLifecycleBridge';
import {VoiceEngineV2AppStatsHostAdapter} from '@app/features/voice/engine/v2/VoiceEngineV2AppStatsHostAdapter';
import VoiceEngineV2AppSubscriptionAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppSubscriptionAdapter';
import voiceEngineV2AppVoiceStateAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppVoiceStateAdapter';
import type {
	DisplayScreenShareCaptureContext,
	NativeScreenShareHandle,
} from '@app/features/voice/engine/voice_screen_share_manager/shared';
import ActiveScreenShareSource from '@app/features/voice/state/ActiveScreenShareSource';
import CallMediaPrefs from '@app/features/voice/state/CallMediaPrefs';
import {type ChannelE2EEStatus, computeChannelE2EEStatus} from '@app/features/voice/state/ChannelE2EEStatus';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import {storedStageVoiceState} from '@app/features/voice/state/StageVoiceStatesSession';
import VoiceCallLayout from '@app/features/voice/state/VoiceCallLayout';
import VoiceP2pConsent from '@app/features/voice/state/VoiceP2pConsent';
import VoiceRegionTeleport from '@app/features/voice/state/VoiceRegionTeleport';
import VoiceSessionRestore, {type VoiceSessionRestoreSnapshot} from '@app/features/voice/state/VoiceSessionRestore';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {resolveCameraKeybindStep} from '@app/features/voice/utils/CameraKeybind';
import type {ScreenShareContentSource} from '@app/features/voice/utils/CodecCapabilityDetector';
import {
	type NativeAudioReconfigureResult,
	type NativeShareAudioSlot,
	setNativeAudioCaptureBridgeLifecycleBridge,
} from '@app/features/voice/utils/NativeAudioCaptureBridge';
import {resolveDisplayShareEnvironment} from '@app/features/voice/utils/ScreenShareEnvironment';
import {executeScreenShareOperation} from '@app/features/voice/utils/ScreenShareUtils';
import {isStageChannelId, isStageSpeakerState, serverKeepsViewerStreamKeys} from '@app/features/voice/utils/StageUtils';
import {areOrderedStringArraysEqual} from '@app/features/voice/utils/StringArrayUtils';
import {getFluxerVoiceMediaCaps} from '@app/features/voice/utils/VideoQualityEntitlement';
import {isChannelCameraUserCapBlocked} from '@app/features/voice/utils/VoiceCameraUserCap';
import {rebindVoiceGatewaySession} from '@app/features/voice/utils/VoiceGatewayRebind';
import {
	VOICE_P2P_CONSENT_REQUIRED_DESCRIPTOR,
	VOICE_P2P_NATIVE_REQUIRED_DESCRIPTOR,
	VOICE_P2P_UNAVAILABLE_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {
	buildVoiceParticipantIdentity,
	setStageMirrorConnectionResolver,
} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {
	canStreamInVoiceChannel,
	isVoiceServerMuteActive,
	isVoiceSpeakPermissionDenied,
	resolveVoiceStateSelfMute,
	shouldPrepareMicrophoneForVoiceConnect,
} from '@app/features/voice/utils/VoicePermissionUtils';
import {getActiveVoiceProcessingMode} from '@app/features/voice/utils/VoiceProcessingProfile';
import {adoptedEchoSelfMute, seededSelfMute} from '@app/features/voice/utils/VoiceSelfMuteEcho';
import type {NativeAudioStartOptions} from '@app/types/electron.d';
import {AccountTiers, type TierGatedAction, TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {resolveVerificationNeed} from '@fluxer/constants/src/AccountTierRules';
import {ME} from '@fluxer/constants/src/AppConstants';
import type {GatewayErrorCode} from '@fluxer/constants/src/GatewayConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {VOICE_CHANNEL_CAMERA_USER_LIMIT} from '@fluxer/constants/src/LimitConstants';
import {
	type FluxerVoiceCaptureProcessing,
	type FluxerVoiceStatsBlock,
	fluxerVoiceInboundAudioPackets,
} from '@fluxer/voice_client/room';
import type {FluxerVoiceJoinGateReason} from '@fluxer/voice_client/support';
import {
	EarlyMicrophoneEnd,
	type FluxerVoiceGatewayReach,
	type FluxerVoiceHeldScreen,
	type FluxerVoiceRejoin,
	type FluxerVoiceRejoinAskOutcome,
	type FluxerVoiceRejoinAskSettled,
	FluxerVoiceRejoinDriver,
	type FluxerVoiceRejoinStep,
	type FluxerVoiceStagePromotion,
	FluxerVoiceWatchHold,
	fluxerVoiceJoinGate,
	fluxerVoicePrewarmPolicy,
	holdFluxerVoiceRejoinScreen,
	isCameraParticipantLimitReached,
	whenRoomActive,
} from '@fluxer/voice_client/support';
import {shouldApplyGatewayVoiceStateEcho} from '@fluxer/voice_engine_v2/src/core/reducers/gateway';
import type {VoiceEngineV2Snapshot} from '@fluxer/voice_engine_v2/src/core/state';
import type {VoiceEngineV2Command} from '@fluxer/voice_engine_v2/src/protocol/commands';
import type {
	VoiceEngineV2CameraOptions,
	VoiceEngineV2DisconnectReason,
	VoiceEngineV2GatewayVoiceState,
	VoiceEngineV2LatencyDataPoint,
	VoiceEngineV2Model,
	VoiceEngineV2PerTrackStats,
	VoiceEngineV2StatsSample,
	VoiceEngineV2TransportInfo,
	VoiceEngineV2VoiceStats,
} from '@fluxer/voice_engine_v2/src/protocol/types';
import type {VoiceEngineV2Controller} from '@fluxer/voice_engine_v2/src/runtime/VoiceEngineV2Controller';
import {type I18n, i18n as linguiI18n, type MessageDescriptor} from '@lingui/core';
import {compareStructural, makeObservable, observableRef} from 'mobx';
import React from 'react';

const logger = new Logger('MediaEngineFacade');
const JOINED_ANOTHER_CONNECT: FluxerVoiceRejoinAskOutcome = {type: 'joined'};
const ASK_DROPPED: FluxerVoiceRejoinAskOutcome = {type: 'dropped'};
const GATEWAY_WRITE_LOST: FluxerVoiceGatewayReach = {type: 'lost'};
const VOICE_P2P_PEER_FAILED_MODAL_KEY = 'voice-p2p-peer-failed';
const SERVER_MOVE_KEEP_MS = 3000;
const SERVER_MOVE_HOLD_MS = 4000;

function holdsLiveConnection(state: {connected: boolean; connecting: boolean; channelId: string | null}): boolean {
	return state.connected || state.connecting || state.channelId !== null;
}

function isCameraPermissionDeniedCommandFailure(error: unknown): boolean {
	if (!(error instanceof Error)) return false;
	const code = (error as Error & {code?: unknown}).code;
	if (code === 'permissionDenied') return true;
	return error.message.includes('permissionDenied');
}

function buildCameraCommandOptions(options?: {deviceId?: string; sendUpdate?: boolean}): VoiceEngineV2CameraOptions {
	const commandOptions: VoiceEngineV2CameraOptions = {};
	if (options?.deviceId) {
		commandOptions.deviceId = options.deviceId;
	}
	if (options?.sendUpdate === false) {
		commandOptions.sendUpdate = false;
	}
	return commandOptions;
}

function buildRoomEventDependencies(facade: {
	disableCamera: () => Promise<void>;
	resetStreamTracking: () => void;
	participants: VoiceEngineV2AppParticipantAdapter;
	sourceLifecycleBridge: VoiceEngineV2AppSourceLifecycleBridge | null;
	isUserMovePending: () => boolean;
}): RoomEventDependencies {
	const sourceLifecycleBridge = facade.sourceLifecycleBridge;
	return {
		connection: {
			createGuardedHandler: (guardedAttemptId, handler) =>
				voiceEngineV2AppConnectionHostAdapter.createGuardedHandler(guardedAttemptId, handler),
			absorbDisconnect: (room, loss) => voiceEngineV2AppConnectionHostAdapter.absorbRoomDisconnect(room, loss),
			isDisconnecting: () => voiceEngineV2AppConnectionHostAdapter.disconnecting,
			isUserMovePending: () => facade.isUserMovePending(),
			markConnected: () => voiceEngineV2AppConnectionHostAdapter.markConnected(),
			markDisconnected: (reason) => {
				if (reason === 'server') VoiceSessionRestore.clearSnapshot();
				voiceEngineV2AppConnectionHostAdapter.markDisconnected(reason);
			},
			markReconnecting: () => {
				const room = voiceEngineV2AppConnectionHostAdapter.room;
				voiceEngineV2AppConnectionHostAdapter.markReconnecting(
					room !== null && isFluxerVoiceRoom(room) ? 'signal' : 'media',
				);
			},
			markSignalReconnecting: () => voiceEngineV2AppConnectionHostAdapter.markSignalReconnecting(),
			markReconnected: () => voiceEngineV2AppConnectionHostAdapter.markReconnected(),
		},
		media: {
			applyAllLocalAudioPreferences: (activeRoom) =>
				voiceEngineV2AppMediaExecutionAdapter.applyAllLocalAudioPreferences(activeRoom),
			disableCamera: () => facade.disableCamera(),
			ensureMicrophone: (activeRoom, activeChannelId) =>
				voiceEngineV2AppMediaExecutionAdapter.ensureMicrophone(activeRoom, activeChannelId),
			playEntranceSound: () => requestOwnEntranceSound(),
			resetStreamTracking: () => facade.resetStreamTracking(),
		},
		mediaState: {
			handleLocalTrackStateChange: (source, isPublished) =>
				voiceEngineV2AppMediaStateAdapter.handleLocalTrackStateChange(source, isPublished),
			isLocalCameraOn: () => LocalVoiceState.getSelfVideo(),
			resetLocalMediaState: (reason) => voiceEngineV2AppMediaStateAdapter.resetLocalMediaState(reason),
		},
		participants: {
			clear: () => facade.participants.clear(),
			hydrateFromRoom: (activeRoom) => facade.participants.hydrateFromRoom(activeRoom),
			removeParticipant: (identity) => facade.participants.removeParticipant(identity),
			updateActiveSpeakers: (speakers) => facade.participants.updateActiveSpeakers(speakers),
			updateParticipantSpeaking: (participant) => facade.participants.updateParticipantSpeaking(participant),
			upsertParticipant: (participant) => facade.participants.upsertParticipant(participant),
		},
		permissions: {
			applyDeafen: (activeRoom, deafened) => VoiceEngineV2AppPermissionAdapter.applyDeafen(activeRoom, deafened),
			syncWithPermissionState: (activeGuildId, activeChannelId, activeRoom) =>
				VoiceEngineV2AppPermissionAdapter.syncWithPermissionState(activeGuildId, activeChannelId, activeRoom),
		},
		remoteSpeaking: {
			attachIfApplicable: (participant, publication, track) =>
				VoiceEngineV2AppRemoteSpeakingAdapter.attachIfApplicable(participant, publication, track),
			clear: () => VoiceEngineV2AppRemoteSpeakingAdapter.clear(),
			detachByIdentity: (identity) => VoiceEngineV2AppRemoteSpeakingAdapter.detachByIdentity(identity),
			detachIfTrackMatches: (participant, publication) =>
				VoiceEngineV2AppRemoteSpeakingAdapter.detachIfTrackMatches(participant, publication),
			hydrateFromRoom: (activeRoom) => VoiceEngineV2AppRemoteSpeakingAdapter.hydrateFromRoom(activeRoom),
		},
		screenShare: {
			cleanupLingeringScreenShareTracks: (participant) =>
				voiceEngineV2AppScreenShareExecutionAdapter.cleanupLingeringScreenShareTracks(participant),
			handleLocalScreenShareTrackUnpublished: (activeRoom, didChangeLocalState, publication) =>
				voiceEngineV2AppScreenShareExecutionAdapter.handleLocalScreenShareTrackUnpublished(
					activeRoom,
					didChangeLocalState,
					publication,
				),
			isScreenSharePublicationReplaceInFlight: () =>
				voiceEngineV2AppScreenShareExecutionAdapter.isScreenSharePublicationReplaceInFlight(),
		},
		subscriptions: {
			isScreenShareSubscribed: (participantIdentity) =>
				VoiceEngineV2AppSubscriptionAdapter.isScreenShareSubscribed(participantIdentity),
			reattachScreenShareAfterPublish: (participantIdentity, publication) =>
				VoiceEngineV2AppSubscriptionAdapter.reattachScreenShareAfterPublish(participantIdentity, publication),
			reconcileSubscriptions: () => VoiceEngineV2AppSubscriptionAdapter.reconcileSubscriptions(),
		},
		remoteTrackLifecycle: sourceLifecycleBridge
			? {
					bind: (track, options) => sourceLifecycleBridge.bindRemoteTrackLifecycle(track, options),
				}
			: undefined,
	};
}

export interface ConnectToVoiceChannelOptions {
	skipChannelGate?: boolean;
	preflighted?: boolean;
	deferNavigationUntilConnected?: boolean;
	ownStaleConnectionId?: string | null;
	initialViewerStreamKeys?: Array<string>;
	attemptStartedAt?: number;
}

interface ConnectDirectlyOptions {
	deferNavigationUntilConnected?: boolean;
	initialViewerStreamKeys?: Array<string>;
	attemptStartedAt?: number;
	keptConnectionId?: string;
	settled?: FluxerVoiceRejoinAskSettled;
	throttled?: boolean;
}

export type VoiceCallEngineSignals = Omit<VoiceCallSlotSignals, 'audible' | 'mediaStalledSince' | 'mediaSessionId'>;

type TerminalUnloadVoiceDisconnectReason = 'pagehide' | 'beforeunload' | 'unload';

interface VoiceFailedAttempt {
	readonly attemptId: number;
	readonly guildId: string | null;
	readonly channelId: string;
	readonly connectionId: string | null;
}

interface PendingFluxerVoiceRejoin {
	readonly room: Room;
	readonly guildId: string | null;
	readonly channelId: string;
	readonly connectionId: string | null;
	readonly camera: boolean;
	readonly screen: FluxerVoiceRejoinScreen | null;
}

type VoiceTeardown =
	| {
			readonly reason: 'user' | 'error' | 'server';
			readonly leave: boolean;
			readonly recovering: VoiceCallTarget | null;
	  }
	| {
			readonly reason: 'failInPlace';
			readonly leave: false;
			readonly failure: VoiceConnectionInPlaceFailure;
			readonly attempt: VoiceFailedAttempt;
	  };

interface VoiceEngineConnectionContext {
	guildId: string | null;
	channelId: string | null;
	connectionId: string | null;
	connected: boolean;
	connecting: boolean;
	reconnecting: boolean;
}

class MediaEngineFacade extends Store {
	private readonly voiceEngineV2Host: VoiceEngineV2AppControllerHost;
	private readonly voiceEngineV2ProjectionStore: VoiceEngineV2AppProjectionStore;
	private readonly voiceEngineV2Participants: VoiceEngineV2AppParticipantAdapter;
	private readonly voiceEngineV2SourceLifecycleBridge: VoiceEngineV2AppSourceLifecycleBridge | null;
	private statsHostAdapter: VoiceEngineV2AppStatsHostAdapter;
	private afkIntervalId: NodeJS.Timeout | null = null;
	private voiceSessionRestoreSync: VoiceSessionRestoreSyncHandle | null = null;
	private outputDeviceSyncDisposer: (() => void) | null = null;
	private cameraDeviceSyncDisposer: (() => void) | null = null;
	private audioPreferencesSyncDisposer: (() => void) | null = null;
	private localAudioReconcileCoalescer: VoiceLocalAudioReconcileCoalescerSnapshot =
		createVoiceLocalAudioReconcileCoalescerSnapshot();
	private applyingGatewayVoiceStateEcho = false;
	private forcedSelfMuteConnectionId: string | null = null;
	private i18n: I18n | null = linguiI18n;
	private pendingServerDisconnectTimeout: NodeJS.Timeout | null = null;
	private cancelGatewayRebind: (() => void) | null = null;
	private facadeSnapshot: MediaEngineFacadeSnapshot = createMediaEngineFacadeSnapshot();
	private disconnectPromise: Promise<void> | null = null;
	private disconnectReason: VoiceTeardownReason | null = null;
	private outboundSilence: {readonly room: Room; readonly release: () => void} | null = null;
	private channelMovePromise: Promise<void> | null = null;
	private readonly serverMoveUpdateHold = new ServerMoveUpdateHold<VoiceServerUpdateData>({
		keepMs: SERVER_MOVE_KEEP_MS,
		holdMs: SERVER_MOVE_HOLD_MS,
		expired: (teardown) => {
			logger.warn('The server move target did not connect in time, leaving the old room', {
				connectionId: teardown.connectionId,
			});
			this.switchServerMove(teardown);
		},
		holdLoss: () => voiceEngineV2AppConnectionHostAdapter.holdServerMoveLoss(),
		abandon: (update) => voiceEngineV2AppConnectionHostAdapter.discardPreparedServerMove(update ?? undefined),
		supersede: (update) => voiceEngineV2AppConnectionHostAdapter.supersedePreparedServerMove(update),
	});
	private readonly serverMoveCamera = new ServerMoveCameraHold();
	private connectSequence = 0;
	private pendingConnects = 0;
	private rejoinAskAttemptId: number | null = null;
	private readonly connectRequestGate = new VoiceConnectRequestGate({
		remainingMs: () => voiceEngineV2AppConnectionHostAdapter.connectThrottleRemainingMs(),
		isLiveAttempt: (attemptId) => voiceEngineV2AppConnectionHostAdapter.isLiveConnectionAttempt(attemptId),
		setTimeout: (callback, delayMs) => setTimeout(callback, delayMs),
		clearTimeout: (handle) => clearTimeout(handle as ReturnType<typeof setTimeout>),
	});
	private callLayoutChannelId: string | null = null;
	private terminalUnloadVoiceDisconnectSent = false;
	private voiceEngineV2EstablishedConnectionKey: string | null = null;
	private lastVoiceConnectFailed = false;
	private pendingFluxerVoiceRejoin: PendingFluxerVoiceRejoin | null = null;
	private readonly fluxerVoiceRejoins = new FluxerVoiceRejoinDriver<FluxerVoiceRejoinScreen>({
		connect: (guildId, channelId, connectionId, settled, throttled) =>
			void this.connectDirectly(
				guildId,
				channelId,
				connectionId === null ? {settled, throttled} : {keptConnectionId: connectionId, settled, throttled},
			),
		release: (guildId, connectionId) => sendVoiceStateDisconnect(guildId, connectionId),
		abort: () => {
			if (this.holdsLiveRejoinAttempt()) this.abortVoiceConnection();
		},
		answered: () =>
			voiceEngineV2AppConnectionHostAdapter.connectionId !== null ||
			voiceEngineV2AppConnectionHostAdapter.connected ||
			voiceEngineV2AppConnectionHostAdapter.holdsStageJoin,
		attemptConnectionId: () => {
			const adapter = voiceEngineV2AppConnectionHostAdapter;
			return adapter.connected || adapter.connecting ? adapter.connectionId : null;
		},
		attempting: () =>
			this.pendingConnects > 0 ||
			voiceEngineV2AppConnectionHostAdapter.connecting ||
			voiceEngineV2AppConnectionHostAdapter.connected,
		gatewayReached: (write) =>
			GatewaySessions.foregroundConnection.socket?.voiceStateReached(write) ?? GATEWAY_WRITE_LOST,
		probeGateway: () => GatewaySessions.foregroundConnection.socket?.probeHeartbeat(),
		changed: () => this.emitChange(),
		occupies: (_guildId, channelId, connectionIds) =>
			connectionIds.some(
				(connectionId) =>
					voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId)?.channel_id === channelId,
			),
		listens: (_guildId, channelId, connectionIds) =>
			isStageChannelId(channelId) &&
			!connectionIds.some((connectionId) => {
				const state = voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId);
				return state?.channel_id === channelId && isStageSpeakerState(state);
			}),
		timers: {
			setTimeout: (callback, delayMs) => setTimeout(callback, delayMs),
			clearTimeout: (handle) => clearTimeout(handle as ReturnType<typeof setTimeout>),
			now: () => Date.now(),
		},
	});
	private readonly watchHold = new FluxerVoiceWatchHold();
	private rejoinAttemptId: number | null = null;

	constructor() {
		super();
		this.statsHostAdapter = new VoiceEngineV2AppStatsHostAdapter();
		const voiceEngineV2Ingestion = createVoiceEngineV2AppIngestionPort();
		this.voiceEngineV2Host = createVoiceEngineV2AppControllerHost({
			eventLogSpillSink: createVoiceEngineV2AppEventLogSpillLoggerSink({logger}),
			ports: createVoiceEngineV2AppProductionHostPorts({
				gateway: {
					async writeVoiceState(options): Promise<void> {
						const connectionId = voiceEngineV2AppConnectionHostAdapter.connectionId;
						if (!connectionId) return;
						if (!options.channelId) {
							sendVoiceStateDisconnect(options.guildId, connectionId);
							return;
						}
						const sent = syncVoiceStateToServer(options.guildId, options.channelId, connectionId, {
							self_mute: options.selfMute,
							self_deaf: options.selfDeaf,
							self_video: options.selfVideo,
							self_stream: options.selfStream,
							viewer_stream_keys: options.viewerStreamKeys === undefined ? undefined : [...options.viewerStreamKeys],
						});
						if (!sent) throw new Error('Gateway socket is not open, the voice state update was not sent');
					},
					async clearVoiceState(guildId): Promise<void> {
						const connectionId = voiceEngineV2AppConnectionHostAdapter.connectionId;
						if (!connectionId) return;
						sendVoiceStateDisconnect(guildId, connectionId);
					},
				},
				connection: {
					startConnection: (guildId, channelId) =>
						voiceEngineV2AppConnectionHostAdapter.startConnection(guildId, channelId),
					disconnectFromVoiceChannel: (reason) =>
						voiceEngineV2AppConnectionHostAdapter.disconnectFromVoiceChannel(reason),
				},
				media: voiceEngineV2AppMediaExecutionAdapter,
				screenShare: voiceEngineV2AppScreenShareExecutionAdapter,
				getRoom: () => this.room,
				getActiveGuildId: () => voiceEngineV2AppConnectionHostAdapter.guildId,
				getActiveChannelId: () => voiceEngineV2AppConnectionHostAdapter.channelId,
				audioOutputStore: {
					async setOutputDevice(deviceId): Promise<void> {
						VoiceSettings.updateSettings({outputDeviceId: deviceId});
					},
				},
				ingestion: voiceEngineV2Ingestion,
				subscriptions: VoiceEngineV2AppSubscriptionAdapter,
				stats: this.statsHostAdapter,
				lifecycleDisposables: this.createVoiceEngineV2LifecycleDisposables(),
				logger,
			}),
		});
		this.voiceEngineV2ProjectionStore = createVoiceEngineV2AppProjectionStore(this.voiceEngineV2Host);
		this.voiceEngineV2Participants = createVoiceEngineV2AppParticipantAdapter({
			controller: this.voiceEngineV2Controller,
			getModel: () => this.voiceEngineV2Model,
			ingest: (event) => voiceEngineV2Ingestion.ingest(event),
			getCurrentConnectionId: () => voiceEngineV2AppConnectionHostAdapter.connectionId,
			runSpeakingUpdate: (update) => this.runSpeakingUpdate(update),
		});
		this.voiceEngineV2SourceLifecycleBridge = this.createSourceLifecycleBridge();
		voiceEngineV2AppScreenShareExecutionAdapter.setControllerGateway(this.createScreenShareControllerGateway());
		ScreenShareCodecNegotiation.setSelectionChangeListener((activeRoom, codec, reason) => {
			void voiceEngineV2AppScreenShareExecutionAdapter
				.republishActiveScreenShareForNegotiatedCodecInternal(activeRoom, codec)
				.catch((error) => {
					logger.warn('Failed to republish active screen share after a codec negotiation change', {
						error,
						codec,
						reason,
					});
				});
		});
		voiceEngineV2AppMediaExecutionAdapter.setSourceLifecycleBridge(this.voiceEngineV2SourceLifecycleBridge);
		setNativeAudioCaptureBridgeLifecycleBridge(this.voiceEngineV2SourceLifecycleBridge);
		this.syncVoiceEngineV2AudioControlsFromAppState();
		makeObservable<this, 'facadeSnapshot'>(this, {
			facadeSnapshot: observableRef,
		});
		this.initializeEngineStoreSync();
		this.initializeVoiceEngineV2ConnectionLifecycleSync();
		this.initializeLocalAudioStateSync();
		this.initializeMicrophoneFailureRetry();
		this.initializeVoiceSessionRestoreSync();
		this.initializeE2EEStatusSync();
		this.initializeP2pPeerFailedModalSync();
		this.initializeFluxerVoiceQualitySync();
		this.initializeTerminalUnloadVoiceDisconnect();
		setStageMirrorConnectionResolver((userId) => this.resolveStageMirrorConnectionId(userId));
		voiceEngineV2AppConnectionHostAdapter.setAudibleTimeoutHandler(
			(attemptId, guildId, channelId) => void this.handleAudibleTimeout(attemptId, guildId, channelId),
		);
		(
			window as typeof window & {
				_mediaEngine?: MediaEngineFacade;
			}
		)._mediaEngine = this;
		logger.debug('MediaEngineFacade initialized');
	}

	private createSourceLifecycleBridge(): VoiceEngineV2AppSourceLifecycleBridge | null {
		const api = getElectronAPI()?.nativeScreenCapture;
		if (!api || typeof api.onLifecycleEvent !== 'function') return null;
		const subscribe = api.onLifecycleEvent.bind(api);
		const host = this.voiceEngineV2Host;
		return new VoiceEngineV2AppSourceLifecycleBridge({
			dispatch: (event) => {
				host.dispatch(event);
			},
			subscribe,
		});
	}

	private createVoiceEngineV2LifecycleDisposables(): ReadonlyArray<VoiceEngineV2AppLifecycleDisposable> {
		return [
			{
				name: 'app-tracking-and-stores',
				dispose: async () => {
					this.stopTracking();
					this.statsHostAdapter.reset();
					VoiceEngineV2AppRemoteSpeakingAdapter.clear();
					VoiceEngineV2AppSubscriptionAdapter.cleanup();
					VoiceEngineV2AppPermissionAdapter.reset();
					this.resetLocalMediaAndScreenShareTracking();
					this.voiceEngineV2Participants.clear();
				},
			},
		];
	}

	private transitionFacadeState(event: MediaEngineFacadeEvent): void {
		this.update(() => {
			this.facadeSnapshot = transitionMediaEngineFacadeSnapshot(this.facadeSnapshot, event);
		});
	}

	prewarmInBackground(reason: string): void {
		void this.voiceEngineV2Host
			.runAndWait(
				() => {
					this.voiceEngineV2Controller.prewarm();
				},
				{description: `voice engine v2 prewarm (${reason})`},
			)
			.then(() => {
				logger.debug('Voice engine v2 prewarm completed', {reason});
			})
			.catch((error) => {
				logger.warn('Voice engine v2 prewarm failed', {reason, error});
			});
	}

	private initializeEngineStoreSync(): void {
		const forwardChange = () => {
			this.emitChange();
		};
		this.voiceEngineV2ProjectionStore.subscribe(forwardChange);
		voiceEngineV2AppConnectionHostAdapter.subscribe(forwardChange);
		voiceEngineV2AppVoiceStateAdapter.subscribe(forwardChange);
		this.statsHostAdapter.subscribe(forwardChange);
		voiceEngineV2AppMediaExecutionAdapter.subscribe(forwardChange);
		voiceEngineV2AppScreenShareExecutionAdapter.subscribe(forwardChange);
		VoiceEngineV2AppSubscriptionAdapter.subscribe(forwardChange);
		VoiceEngineV2AppPermissionAdapter.subscribe(forwardChange);
		ScreenSharePublicationMigration.subscribe(forwardChange);
	}

	private initializeVoiceEngineV2ConnectionLifecycleSync(): void {
		assert.ok(this.voiceEngineV2Host != null, 'connection lifecycle sync requires the v2 host');
		assert.equal(
			this.voiceEngineV2EstablishedConnectionKey,
			null,
			'connection lifecycle sync must initialize before any establishment',
		);
		voiceEngineV2AppConnectionHostAdapter.subscribe(() => this.syncVoiceEngineV2ConnectionLifecycle());
		voiceEngineV2AppConnectionHostAdapter.subscribe(() =>
			voiceEngineV2AppMediaExecutionAdapter.earlyMicrophone.sync(voiceEngineV2AppConnectionHostAdapter.connectionState),
		);
		voiceEngineV2AppConnectionHostAdapter.subscribe(() => this.syncVoiceConnectFailureToast());
		this.syncVoiceEngineV2ConnectionLifecycle();
	}

	private syncVoiceConnectFailureToast(): void {
		const failed = voiceEngineV2AppConnectionHostAdapter.connectFailed;
		if (failed === this.lastVoiceConnectFailed) return;
		this.lastVoiceConnectFailed = failed;
		if (!failed) return;
		if (!this.i18n) return;
		if (!showsGenericConnectFailureToast(voiceEngineV2AppConnectionHostAdapter.connectFailureReason)) return;
		ToastCommands.createToast({
			type: 'error',
			children: this.i18n._(VOICE_CONNECTION_FAILED_DESCRIPTOR),
		});
	}

	private syncVoiceEngineV2ConnectionLifecycle(): void {
		const state = voiceEngineV2AppConnectionHostAdapter.connectionState;
		assert.equal(typeof state.connected, 'boolean', 'connection state must expose a boolean connected flag');
		assert.equal(typeof state.reconnecting, 'boolean', 'connection state must expose a boolean reconnecting flag');
		if (state.reconnecting) return;
		const key = state.connected ? `${state.connectionId ?? ''}|${state.voiceServerEndpoint ?? ''}` : null;
		const previousKey = this.voiceEngineV2EstablishedConnectionKey;
		if (key === previousKey) return;
		this.voiceEngineV2EstablishedConnectionKey = key;
		if (key === null) {
			const transition = this.voiceEngineV2Host.dispatch({
				type: 'connection.remoteDisconnected',
				reason: this.resolveVoiceEngineV2RemoteDisconnectReason(),
			});
			assert.notEqual(
				transition.snapshot.connection.status,
				'connected',
				'v2 snapshot must not stay connected after external disconnect',
			);
			return;
		}
		if (previousKey !== null) {
			this.voiceEngineV2Host.dispatch({type: 'connection.remoteDisconnected', reason: 'replaced'});
		}
		const transition = this.voiceEngineV2Host.dispatch({
			type: 'connection.externallyEstablished',
			options: {url: state.voiceServerEndpoint ?? '', token: ''},
		});
		if (transition.snapshot.lifecycle.tearingDown) {
			this.voiceEngineV2EstablishedConnectionKey = null;
			logger.debug('Voice engine v2 external establishment observed during lifecycle teardown', {
				connectionStatus: transition.snapshot.connection.status,
			});
			return;
		}
		assert.equal(
			transition.snapshot.connection.status,
			'connected',
			'v2 snapshot must be connected after external establishment',
		);
		this.syncVoiceEngineV2AudioControlsFromAppState();
	}

	private resolveVoiceEngineV2RemoteDisconnectReason(): VoiceEngineV2DisconnectReason {
		const reason = voiceEngineV2AppConnectionHostAdapter.localDisconnectReason;
		assert.ok(reason === null || typeof reason === 'string', 'local disconnect reason must be a string or null');
		switch (reason) {
			case 'error':
			case 'abort':
				return 'network';
			case 'server':
				return 'server';
			case 'channelMove':
			case 'replaced':
				return 'replaced';
			case 'user':
			case null:
				return 'user';
		}
	}

	private get pendingSessionRestore(): MediaEngineFacadePendingSessionRestore | null {
		return this.facadeSnapshot.context.pendingSessionRestore;
	}

	private get pendingUserMove(): {guildId: string | null; channelId: string} | null {
		return this.facadeSnapshot.context.pendingUserMove;
	}

	private get pendingServerDisconnectConnectionId(): string | null {
		return this.facadeSnapshot.context.pendingServerDisconnectConnectionId;
	}

	private get pendingScreenShareReconnect(): ScreenShareReconnectSnapshot | null {
		return this.facadeSnapshot.context.pendingScreenShareReconnect as ScreenShareReconnectSnapshot | null;
	}

	get voiceEngineV2Controller(): VoiceEngineV2Controller {
		return this.voiceEngineV2Host.controller;
	}

	get voiceEngineV2Snapshot(): VoiceEngineV2Snapshot {
		return this.voiceEngineV2ProjectionStore.snapshot;
	}

	get voiceEngineV2Model(): VoiceEngineV2Model {
		return this.voiceEngineV2ProjectionStore.model;
	}

	get room(): Room | null {
		return voiceEngineV2AppConnectionHostAdapter.room;
	}

	get connectingRoom(): Room | null {
		return voiceEngineV2AppConnectionHostAdapter.connectingRoom;
	}

	get voiceRegionId(): string | null {
		const room = this.room;
		return room === null ? null : fluxerVoiceRoomRegionId(room);
	}

	get fluxerVoiceStats(): FluxerVoiceStatsBlock | null {
		const room = this.room;
		return room === null ? null : fluxerVoiceRoomStatsBlock(room);
	}

	get fluxerVoiceCaptureProcessing(): FluxerVoiceCaptureProcessing | null {
		const room = this.room;
		return room === null ? null : fluxerVoiceRoomCaptureProcessing(room);
	}

	get captureOsEffectsApplyToCall(): boolean {
		const room = this.room;
		return room === null || fluxerVoiceRoomNativeCapture(room);
	}

	get guildId(): string | null {
		return voiceEngineV2AppConnectionHostAdapter.guildId;
	}

	get channelId(): string | null {
		return voiceEngineV2AppConnectionHostAdapter.channelId;
	}

	get connectionId(): string | null {
		return voiceEngineV2AppConnectionHostAdapter.connectionId;
	}

	get connected(): boolean {
		return voiceEngineV2AppConnectionHostAdapter.connected;
	}

	get connecting(): boolean {
		return voiceEngineV2AppConnectionHostAdapter.connecting;
	}

	get reconnecting(): boolean {
		return voiceEngineV2AppConnectionHostAdapter.reconnecting;
	}

	get connectFailed(): boolean {
		return voiceEngineV2AppConnectionHostAdapter.connectFailed;
	}

	get localDisconnectReason(): VoiceConnectionLocalDisconnectReason {
		return voiceEngineV2AppConnectionHostAdapter.localDisconnectReason;
	}

	get connectFailedTarget(): {guildId: string | null; channelId: string} | null {
		return voiceEngineV2AppConnectionHostAdapter.connectFailedTarget;
	}

	get connectFailureReason(): VoiceConnectionFailureReason {
		return voiceEngineV2AppConnectionHostAdapter.connectFailureReason;
	}

	get voiceCallSignals(): VoiceCallEngineSignals {
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		const rejoin = this.fluxerVoiceRejoins.current ?? this.pendingFluxerVoiceRejoin;
		const continuingRejoin =
			rejoin === null && this.rejoinAttemptId === adapter.connectionAttemptId && adapter.channelId !== null
				? {guildId: adapter.guildId, channelId: adapter.channelId}
				: null;
		return {
			guildId: adapter.guildId,
			channelId: adapter.channelId,
			connected: adapter.connected,
			reconnecting: adapter.reconnecting,
			inChannelMove: adapter.inChannelMove,
			failedTarget: adapter.connectFailed ? adapter.connectFailedTarget : null,
			userMoveTarget: this.pendingUserMove,
			rejoinTarget: rejoin === null ? continuingRejoin : {guildId: rejoin.guildId, channelId: rejoin.channelId},
			attemptId: adapter.connectionAttemptId,
			attemptStartedAt: adapter.attemptStartedAt,
			reconnectKind: adapter.reconnectKind,
			signalDownSince: adapter.signalDownSince,
			failureReason: adapter.connectFailureReason,
		};
	}

	get connectionAttemptId(): number {
		return voiceEngineV2AppConnectionHostAdapter.connectionAttemptId;
	}

	isLiveConnectionAttempt(attemptId: number): boolean {
		return voiceEngineV2AppConnectionHostAdapter.isLiveConnectionAttempt(attemptId);
	}

	private silenceOutboundNow(): void {
		const room = this.room;
		if (room === null || !isFluxerVoiceSwitchOn() || this.outboundSilence?.room === room) return;
		this.releaseOutboundSilence();
		this.outboundSilence = {room, release: silenceRoomOutbound(room)};
	}

	private releaseOutboundSilence(): void {
		const silence = this.outboundSilence;
		this.outboundSilence = null;
		silence?.release();
	}

	requestEntranceSound(): void {
		void requestOwnEntranceSound();
	}

	observeAudibleDeadline(
		attemptId: number,
		room: Room | null,
		input: VoiceAudibleInput,
		callKeysExpected: boolean,
	): void {
		voiceEngineV2AppConnectionHostAdapter.observeAudibleDeadline(attemptId, room, input, callKeysExpected);
	}

	mediaLivenessSample(): VoiceMediaWatchSample | null {
		const room = this.room;
		if (room === null) return null;
		if (isFluxerVoiceRoom(room)) {
			const block = fluxerVoiceRoomStatsBlock(room);
			if (block === null) return null;
			const audio = block.qoe.audio;
			return {
				key: block,
				inboundAudioPackets: fluxerVoiceInboundAudioPackets(block.inboundStreams),
				inboundKbps: null,
				playoutSamples: audio.streams > 0 ? audio.emittedSamples : null,
				playoutContextState: fluxerVoiceRoomPlayoutContext(room)?.state ?? null,
			};
		}
		const sample = this.statsHostAdapter.statsTimeSeries.at(-1);
		if (sample === undefined) return null;
		return {
			key: sample,
			inboundAudioPackets: null,
			inboundKbps: sample.audioRecvBitrate,
			playoutSamples: null,
			playoutContextState: null,
		};
	}

	rebindGatewaySession(): void {
		const room = this.room;
		const {guildId, channelId, connectionId} = voiceEngineV2AppConnectionHostAdapter.connectionState;
		this.cancelGatewayRebind?.();
		this.cancelGatewayRebind = rebindVoiceGatewaySession(
			{
				fluxerVoice: room !== null && isFluxerVoiceRoom(room),
				connected: this.connected,
				guildId,
				channelId,
				connectionId,
			},
			(target) => {
				logger.info('Rebinding the fluxer_voice connection to the new gateway session', {
					channelId: target.channelId,
					connectionId: target.connectionId,
				});
				syncVoiceStateToServer(target.guildId, target.channelId, target.connectionId);
			},
			(target) => {
				const current = voiceEngineV2AppConnectionHostAdapter.connectionState;
				if (
					current.guildId !== target.guildId ||
					current.channelId !== target.channelId ||
					current.connectionId !== target.connectionId ||
					(!this.connected && !this.reconnecting)
				)
					return null;
				return {
					sessionId: GatewaySessions.foregroundConnection.sessionId,
					voiceState: this.connected ? this.getVoiceStateByConnectionId(target.connectionId) : null,
				};
			},
		);
	}

	rejoinStalledMedia(): void {
		const room = this.room;
		if (room !== null && isFluxerVoiceRoom(room)) rejoinFluxerVoiceRoomForStall(room);
	}

	reopenOutputDevice(): void {
		const room = this.room;
		if (room === null) return;
		reopenVoiceOutputDevice(room, isFluxerVoiceRoom(room) ? fluxerVoiceRoomPlayoutContext(room) : null).catch(
			(error: unknown) => logger.warn('Reopening the voice output device failed', {error}),
		);
	}

	private async handleAudibleTimeout(attemptId: number, guildId: string | null, channelId: string): Promise<void> {
		await this.failInPlace('audibleTimeout', this.failedAttemptTarget(attemptId, guildId, channelId));
	}

	get voiceServerEndpoint(): string | null {
		return voiceEngineV2AppConnectionHostAdapter.voiceServerEndpoint;
	}

	get connectionContext(): VoiceEngineConnectionContext {
		return {
			guildId: this.guildId,
			channelId: this.channelId,
			connectionId: this.connectionId,
			connected: this.connected,
			connecting: this.connecting,
			reconnecting: this.reconnecting,
		};
	}

	get participants(): Readonly<Record<string, LivekitParticipantSnapshot>> {
		return this.voiceEngineV2Participants.participants;
	}

	get localConnectionQuality(): VoiceConnectionQuality | LiveKitConnectionQuality {
		return this.room?.localParticipant?.connectionQuality ?? 'unknown';
	}

	get connectionVoiceStates(): Readonly<Record<string, NormalizedVoiceState>> {
		return voiceEngineV2AppVoiceStateAdapter.getConnectionVoiceStates();
	}

	get currentLatency(): number | null {
		return this.statsHostAdapter.currentLatency;
	}

	get averageLatency(): number | null {
		return this.statsHostAdapter.averageLatency;
	}

	get latencyHistory(): Array<VoiceEngineV2LatencyDataPoint> {
		return this.statsHostAdapter.latencyHistory;
	}

	get voiceStats(): VoiceEngineV2VoiceStats {
		return this.statsHostAdapter.voiceStats;
	}

	get perTrackStats(): Array<VoiceEngineV2PerTrackStats> {
		return this.statsHostAdapter.perTrackStats;
	}

	get statsTimeSeries(): Array<VoiceEngineV2StatsSample> {
		return this.statsHostAdapter.statsTimeSeries;
	}

	get publisherTransport(): VoiceEngineV2TransportInfo | null {
		return this.statsHostAdapter.publisherTransport;
	}

	get subscriberTransport(): VoiceEngineV2TransportInfo | null {
		return this.statsHostAdapter.subscriberTransport;
	}

	get reconnectionCount(): number {
		return this.statsHostAdapter.reconnectionCount;
	}

	refreshCameraBackgroundFromSettings(): void {
		void this.refreshCameraBackgroundFromCurrentEngine().catch((error) => {
			logger.warn('Failed to refresh camera background from settings', {error});
		});
	}

	private async refreshCameraBackgroundFromCurrentEngine(): Promise<void> {
		await voiceEngineV2AppMediaExecutionAdapter.refreshCameraBackground();
	}

	refreshCameraCaptureFromSettings(): void {
		void this.refreshCameraCaptureFromCurrentEngine().catch((error) => {
			logger.warn('Failed to refresh camera capture from settings', {error});
		});
	}

	private async refreshCameraCaptureFromCurrentEngine(): Promise<void> {
		await voiceEngineV2AppMediaExecutionAdapter.refreshCameraCapture();
	}

	refreshScreenShareCodecNegotiationFromSettings(): void {
		void this.refreshScreenShareCodecNegotiationFromCurrentEngine().catch((error) => {
			logger.warn('Failed to refresh screen share codec negotiation from settings', {error});
		});
	}

	private async refreshScreenShareCodecNegotiationFromCurrentEngine(): Promise<void> {
		await ScreenShareCodecNegotiation.publishLocalCapabilities(this.room, 'manual');
	}

	private reconcileLocalAudioStateInBackground(reason: string): void {
		const previous = this.localAudioReconcileCoalescer;
		const next = transitionVoiceLocalAudioReconcileCoalescerSnapshot(previous, {type: 'run.requested', reason});
		this.localAudioReconcileCoalescer = next;
		if (!shouldStartVoiceLocalAudioReconcileRun(previous, next)) return;
		void this.drainLocalAudioReconcile();
	}

	private async drainLocalAudioReconcile(): Promise<void> {
		try {
			for (;;) {
				const reasons = selectVoiceLocalAudioReconcileRunReasons(this.localAudioReconcileCoalescer);
				try {
					await this.reconcileLocalAudioState(reasons.join(' + '));
				} catch (error) {
					logger.warn('Local audio reconciliation failed', {reasons, error});
				}
				const previous = this.localAudioReconcileCoalescer;
				const next = transitionVoiceLocalAudioReconcileCoalescerSnapshot(previous, {type: 'run.settled'});
				this.localAudioReconcileCoalescer = next;
				if (!shouldStartVoiceLocalAudioReconcileRun(previous, next)) return;
				if (
					shouldWarnAboutVoiceLocalAudioReconcileFollowUpRuns(next) &&
					!shouldWarnAboutVoiceLocalAudioReconcileFollowUpRuns(previous)
				) {
					logger.warn('Local audio reconciliation keeps re-queueing itself', {
						reasons: selectVoiceLocalAudioReconcileRunReasons(next),
						coalescedCount: selectVoiceLocalAudioReconcileCoalescedCount(previous),
					});
				}
			}
		} catch (error) {
			logger.error('Local audio reconciliation loop aborted; resetting the coalescer', {error});
			this.localAudioReconcileCoalescer = createVoiceLocalAudioReconcileCoalescerSnapshot();
		}
	}

	private async restoreLocalMedia(args: {
		reason: string;
		room: Room | null;
		restoreCamera: boolean;
		restoreStream: boolean;
		screenShareSnapshot: ScreenShareReconnectSnapshot | null;
		toastWhenStreamNotRestored: boolean;
		sendUpdateWhenStreamNotRestored: boolean;
	}): Promise<void> {
		assert.equal(typeof args.restoreCamera, 'boolean', 'restoreLocalMedia requires a camera flag');
		assert.equal(typeof args.restoreStream, 'boolean', 'restoreLocalMedia requires a stream flag');
		if (args.restoreCamera) {
			try {
				await this.setCameraEnabled(true, {
					deviceId: VoiceSettings.getVideoDeviceId(),
					sendUpdate: false,
				});
			} catch (error) {
				logger.warn('Failed to restore camera during local media restore', {reason: args.reason, error});
			}
		}
		if (!shouldRestoreScreenShareAfterReconnect(args.restoreStream, args.screenShareSnapshot)) return;
		let restored = false;
		let streamRestoreFailed = false;
		try {
			restored = await voiceEngineV2AppScreenShareExecutionAdapter.restoreScreenShareAfterReconnect(
				args.room,
				args.screenShareSnapshot,
			);
		} catch (error) {
			streamRestoreFailed = true;
			logger.warn('Failed to restore screen share during local media restore', {reason: args.reason, error});
		}
		if (restored) return;
		if (streamRestoreFailed || args.screenShareSnapshot !== null) {
			voiceEngineV2AppMediaStateAdapter.applyScreenShareState(false, {
				sendUpdate: args.sendUpdateWhenStreamNotRestored,
			});
		}
		if (args.toastWhenStreamNotRestored && this.i18n) {
			ToastCommands.createToast({
				type: 'info',
				children: this.i18n._(RECONNECT_SUCCEEDED_PICK_A_SCREEN_AGAIN_IF_YOU_DESCRIPTOR),
				timeout: 5000,
			});
		}
	}

	private initializeLocalAudioStateSync(): void {
		let previousState = {
			selfMute: LocalVoiceState.getSelfMute(),
			selfDeaf: LocalVoiceState.getSelfDeaf(),
		};
		LocalVoiceState.subscribe(() => {
			const currentState = {
				selfMute: LocalVoiceState.getSelfMute(),
				selfDeaf: LocalVoiceState.getSelfDeaf(),
			};
			if (currentState.selfMute === previousState.selfMute && currentState.selfDeaf === previousState.selfDeaf) {
				return;
			}
			logger.debug('Local audio state changed, reconciling active voice session', {
				previousState,
				currentState,
			});
			const unmutedLocally = previousState.selfMute && !currentState.selfMute && !this.applyingGatewayVoiceStateEcho;
			previousState = currentState;
			if (unmutedLocally) {
				voiceEngineV2AppMediaExecutionAdapter.noteUserMuteIntentChanged();
			}
			this.syncVoiceEngineV2AudioControlsFromAppState();
			this.reconcileLocalAudioStateInBackground('local audio state change');
		});
	}

	private initializeMicrophoneFailureRetry(): void {
		voiceEngineV2AppMediaExecutionAdapter.setMicrophoneFailureRetryHandler(() =>
			this.reconcileLocalAudioStateInBackground('microphone failure retry'),
		);
		safeReaction(
			() => MediaPermission.isMicrophoneExplicitlyDenied(),
			(denied) => {
				if (!isFluxerVoiceSwitchOn()) return;
				if (!denied) voiceEngineV2AppMediaExecutionAdapter.resetMicrophoneFailureLatch();
				this.syncVoiceEngineV2AudioControlsFromAppState();
				this.reconcileLocalAudioStateInBackground(
					denied ? 'microphone permission denied' : 'microphone permission granted',
				);
			},
		);
	}

	private initializeE2EEStatusSync(): void {
		let previousRoom: Room | null = null;
		let previousStatus: ChannelE2EEStatus | null = null;
		const syncE2EEStatus = () => {
			const room = voiceEngineV2AppConnectionHostAdapter.room;
			const channelId = voiceEngineV2AppConnectionHostAdapter.channelId;
			const status =
				voiceEngineV2AppConnectionHostAdapter.connected && channelId
					? computeChannelE2EEStatus(voiceEngineV2AppConnectionHostAdapter.guildId, channelId)
					: null;
			if (room === previousRoom && status === previousStatus) {
				return;
			}
			previousRoom = room;
			previousStatus = status;
			if (!room || isNonSfuRoom(room)) return;
			if (status === 'encrypted') {
				void room.setE2EEEnabled(true).catch((error) => {
					logger.warn('Failed to enable E2EE on room', error);
				});
			} else if (status === 'broken') {
				void room.setE2EEEnabled(false).catch((error) => {
					logger.warn('Failed to disable E2EE on room after capability mix detected', error);
				});
			}
		};
		voiceEngineV2AppConnectionHostAdapter.subscribe(syncE2EEStatus);
		voiceEngineV2AppVoiceStateAdapter.subscribe(syncE2EEStatus);
	}

	private initializeFluxerVoiceQualitySync(): void {
		safeReaction(
			() => (activeFluxerVoiceQualityLimits() === null ? null : getFluxerVoiceMediaCaps()),
			(caps, previous) => {
				const room = voiceEngineV2AppConnectionHostAdapter.room;
				if (caps === null || previous === null || room === null) return;
				void this.reapplyVideoQualityLimits(room);
			},
			{equals: compareStructural},
		);
	}

	private initializeP2pPeerFailedModalSync(): void {
		safeReaction(
			() => [...VoiceMeshPeers.failedConnectionIds, ...fluxerVoiceMeshUnreachable()],
			(failedConnectionIds, previousConnectionIds) => {
				if (failedConnectionIds.length === 0) {
					ModalCommands.popWithKey(VOICE_P2P_PEER_FAILED_MODAL_KEY);
					return;
				}
				if (failedConnectionIds.some((connectionId) => !previousConnectionIds.includes(connectionId))) {
					this.showP2pPeerFailedModal(failedConnectionIds);
				}
			},
			{equals: compareStructural},
		);
	}

	private showP2pPeerFailedModal(failedConnectionIds: ReadonlyArray<string>): void {
		const {guildId, channelId} = voiceEngineV2AppConnectionHostAdapter.connectionState;
		if (!channelId) return;
		const names = failedConnectionIds.flatMap((connectionId) => {
			const userId = voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId)?.user_id;
			const user = userId ? Users.getUser(userId) : undefined;
			return user ? [NicknameUtils.getNickname(user, guildId, channelId)] : [];
		});
		const allowSwitch = guildId === null || Channels.getChannel(channelId)?.rtcP2p !== true;
		ModalCommands.pushWithKey(
			modal(() =>
				React.createElement(VoiceP2pPeerFailedModal, {
					names,
					allowSwitch,
					onLeave: () => void this.disconnectFromVoiceChannel('user'),
					onSwitch: () => this.switchToStandardCall(),
				}),
			),
			VOICE_P2P_PEER_FAILED_MODAL_KEY,
		);
	}

	switchToStandardCall(): void {
		const {guildId, channelId, connectionId} = voiceEngineV2AppConnectionHostAdapter.connectionState;
		if (!channelId || !connectionId) return;
		logger.debug('Switching P2P call to a standard call', {guildId, channelId});
		syncVoiceStateToServer(guildId, channelId, connectionId, undefined, false);
	}

	private initializeVoiceSessionRestoreSync(): void {
		this.voiceSessionRestoreSync?.dispose();
		this.voiceSessionRestoreSync = createVoiceSessionRestoreSync();
	}

	private initializeTerminalUnloadVoiceDisconnect(): void {
		const handlePageHide = (event: PageTransitionEvent) => {
			if (event.persisted) return;
			this.disconnectVoiceForTerminalUnload('pagehide');
		};
		const handleBeforeUnload = () => this.disconnectVoiceForTerminalUnload('beforeunload');
		const handleUnload = () => this.disconnectVoiceForTerminalUnload('unload');
		window.addEventListener('pagehide', handlePageHide, {capture: true});
		window.addEventListener('beforeunload', handleBeforeUnload, {capture: true});
		window.addEventListener('unload', handleUnload, {capture: true});
	}

	private disconnectVoiceTransportForTerminalUnload(): void {
		voiceEngineV2AppConnectionHostAdapter.disconnectTransportsForTerminalUnload();
	}

	private discardVoiceConnection(connectionId: string, options: {clearLocalState?: boolean} = {}): void {
		voiceEngineV2AppVoiceStateAdapter.removeVoiceStateConnection(connectionId);
		this.voiceEngineV2Participants.discardConnection(connectionId);
		if (options.clearLocalState) {
			LocalVoiceState.clearConnectionState(connectionId);
		}
	}

	private handleCurrentLocalVoiceStateRemoval(guildId: string | null, voiceState: VoiceState): boolean {
		const connectionId = voiceState.connection_id;
		if (!connectionId) return false;
		const removalInput = {
			voiceStateConnectionId: connectionId,
			voiceStateChannelId: voiceState.channel_id,
			currentConnectionId: voiceEngineV2AppConnectionHostAdapter.connectionId,
			currentChannelId: voiceEngineV2AppConnectionHostAdapter.channelId,
			connected: voiceEngineV2AppConnectionHostAdapter.connected,
			connecting: voiceEngineV2AppConnectionHostAdapter.connecting,
			abandonedForRetry:
				voiceState.channel_id == null && voiceEngineV2AppConnectionHostAdapter.takeAbandonedAfterTimeout(connectionId),
			expired: voiceState.expired === true,
			rejoining: this.fluxerVoiceRejoins.current !== null || this.pendingFluxerVoiceRejoin !== null,
			fluxerVoice: isFluxerVoiceSwitchOn(),
		};
		if (isMediaEngineExpiryOfLiveAttempt(removalInput)) {
			logger.info('Server expired the unconfirmed voice connection, keeping the attempt for the voice server rejoin', {
				guildId,
				connectionId,
			});
			return true;
		}
		if (shouldImmediatelyDisconnectMediaEngineForServerVoiceStateRemoval(removalInput)) {
			logger.info('Server removed current voice connection, tearing down local voice transport', {
				guildId,
				connectionId,
			});
			this.cancelPendingServerDisconnect();
			this.applyEngineGatewayEcho(null);
			void this.disconnectFromVoiceChannel('server');
			return true;
		}
		if (isMediaEngineAbandonEchoForRetry(removalInput)) {
			logger.debug('Echo of a voice connection abandoned for a reconnect retry, keeping the reconnect', {
				guildId,
				connectionId,
			});
			this.discardVoiceConnection(connectionId);
			return true;
		}
		if (!shouldCancelMediaEngineReconnectForServerVoiceStateRemoval(removalInput)) return false;
		logger.debug('Server confirmed current voice connection removal, cancelling auto reconnect', {
			guildId,
			connectionId,
		});
		this.cancelPendingServerDisconnect();
		this.applyEngineGatewayEcho(null);
		this.clearViewerStreamKeys();
		VoiceSessionRestore.clearSnapshot();
		this.discardVoiceConnection(connectionId, {clearLocalState: true});
		voiceEngineV2AppConnectionHostAdapter.markDisconnected('server');
		CallMediaPrefs.reset();
		return true;
	}

	disconnectVoiceForTerminalUnload(reason: TerminalUnloadVoiceDisconnectReason): void {
		if (this.terminalUnloadVoiceDisconnectSent) return;
		const {guildId, channelId, connectionId, connected, connecting, room} =
			voiceEngineV2AppConnectionHostAdapter.connectionState;
		const hasVoiceTransport = voiceEngineV2AppConnectionHostAdapter.hasTerminalUnloadTransports();
		if (!connected && !connecting && !channelId && !connectionId && !room && !hasVoiceTransport) return;
		this.terminalUnloadVoiceDisconnectSent = true;
		saveCurrentVoiceSessionRestoreSnapshot();
		logger.debug('Terminal page unload voice disconnect', {
			reason,
			guildId,
			channelId,
			connectionId,
			connected,
			connecting,
			hasRoom: room != null,
			hasVoiceTransport,
		});
		voiceEngineV2AppScreenShareExecutionAdapter.stopNativeScreenShareForTerminalUnload();
		const hasSpecificConnection = connectionId != null;
		GatewaySessions.foregroundConnection.sendTerminalVoiceDisconnect(
			{
				guild_id: hasSpecificConnection ? guildId : null,
				channel_id: null,
				self_mute: true,
				self_deaf: true,
				self_video: false,
				self_stream: false,
				viewer_stream_keys: [],
				connection_id: connectionId ?? null,
			},
			`Terminal voice disconnect: ${reason}`,
		);
		this.disconnectVoiceTransportForTerminalUnload();
	}

	private resolveStageMirrorConnectionId(userId: string): string | null {
		const guildId = voiceEngineV2AppConnectionHostAdapter.guildId;
		const channelId = voiceEngineV2AppConnectionHostAdapter.channelId;
		if (!guildId || !channelId) return null;
		const states = voiceEngineV2AppVoiceStateAdapter.getAllVoiceStatesInChannel(guildId, channelId);
		for (const state of Object.values(states)) {
			if (state.user_id === userId && isStageSpeakerState(state)) return state.connection_id;
		}
		return null;
	}

	handleVoiceJoinQueued(guildId: string | null, channelId: string, retryAfterMs: number): void {
		const attemptId = voiceEngineV2AppConnectionHostAdapter.connectionAttemptId;
		voiceEngineV2AppConnectionHostAdapter.scheduleQueuedJoinRetry(
			guildId,
			channelId,
			retryAfterMs,
			() =>
				sendVoiceStateConnect(
					guildId,
					channelId,
					LocalVoiceState.getViewerStreamKeys(),
					this.fluxerVoiceRefusalHandler(attemptId, guildId, channelId),
					null,
				),
			() => {
				this.abortVoiceConnection();
				this.showVoiceErrorModal(STAGE_FULL_DESCRIPTOR, 'voice.media-engine-facade.stage-join-queue-gave-up-modal');
			},
		);
	}

	private showVoiceErrorModal(message: MessageDescriptor, dataFlx: string, values?: Record<string, unknown>): void {
		const i18n = this.i18n;
		if (!i18n) return;
		showGenericErrorModal({
			title: () => i18n._(SOMETHING_WENT_WRONG_DESCRIPTOR),
			message: () => i18n._(message, values),
			dataFlx,
		});
	}

	private promptAccountForVoice(action: TierGatedAction): void {
		const i18n = this.i18n;
		if (!i18n) return;
		const user = Users.getCurrentUser();
		const need =
			user?.verificationNeed ??
			resolveVerificationNeed({
				tier: AccountTiers.UNCLAIMED,
				identityMode: RuntimeConfig.accountIdentity,
				hasEmail: user?.email != null,
			});
		if (need === null) return;
		openAccountGateFlow(i18n, {action, need});
	}

	private showVoiceChannelUnavailableErrorModal(): void {
		if (!this.i18n) return;
		this.showVoiceErrorModal(
			VOICE_CHANNEL_NO_LONGER_AVAILABLE_DESCRIPTOR,
			'voice.media-engine-facade.channel-unavailable-error-modal',
		);
	}

	handleChannelDelete(channelId: string): void {
		this.clearUnavailableVoiceTarget(channelId, 'channel-delete');
		if (this.holdsVoiceCallIn((target) => target.channelId === channelId)) {
			void this.disconnectFromVoiceChannel('server');
		}
		voiceEngineV2AppVoiceStateAdapter.handleChannelDelete(channelId);
	}

	private holdsVoiceCallIn(matches: (target: VoiceCallTarget) => boolean): boolean {
		const state = voiceEngineV2AppConnectionHostAdapter.connectionState;
		if (holdsLiveConnection(state)) {
			return state.channelId !== null && matches({guildId: state.guildId, channelId: state.channelId});
		}
		const recovering = this.recoveringCall();
		return recovering !== null && matches(recovering);
	}

	async retryFailedVoiceConnection(attemptStartedAt?: number): Promise<void> {
		const target = voiceEngineV2AppConnectionHostAdapter.connectFailedTarget;
		if (!target) {
			logger.warn('Retry requested with no failed voice connection target');
			return;
		}
		this.lastVoiceConnectFailed = false;
		voiceEngineV2AppConnectionHostAdapter.resetConnectionState();
		await this.connectToVoiceChannel(target.guildId, target.channelId, {skipChannelGate: true, attemptStartedAt});
	}

	dismissFailedVoiceConnection(): void {
		if (!voiceEngineV2AppConnectionHostAdapter.connectFailed) return;
		this.lastVoiceConnectFailed = false;
		voiceEngineV2AppConnectionHostAdapter.resetConnectionState();
	}

	async connectToVoiceChannel(
		guildId: string | null,
		channelId: string,
		options: ConnectToVoiceChannelOptions = {},
	): Promise<void> {
		this.terminalUnloadVoiceDisconnectSent = false;
		if (!isFluxerVoiceSwitchOn()) VoiceCallLayout.reset();
		this.fluxerVoiceRejoins.forgetLateGrants();
		if (this.fluxerVoiceRejoins.current?.targets(guildId, channelId) === false) {
			this.endFluxerVoiceRejoin();
		}
		if (options.preflighted) {
			this.releaseOwnLeftoverConnections(guildId, channelId);
			await this.connectDirectly(guildId, channelId, options);
			return;
		}
		await this.preflightAndConnect(guildId, channelId, options, new Set());
	}

	private preflightAndConnect(
		guildId: string | null,
		channelId: string,
		options: ConnectToVoiceChannelOptions,
		answered: ReadonlySet<VoiceJoinPreflightStep>,
	): Promise<void> {
		const decision = runVoiceJoinPreflight({
			guildId,
			channelId,
			skipChannelGate: options.skipChannelGate === true,
			confirm: false,
			confirmStageLeave: false,
			answered,
			ownStaleConnectionIds: this.ownStaleConnectionIds(guildId, channelId, options.ownStaleConnectionId ?? null),
			voiceStates: {
				inChannel: (stateGuildId, stateChannelId) => this.getAllVoiceStatesInChannel(stateGuildId, stateChannelId),
				connectionId: voiceEngineV2AppConnectionHostAdapter.connectionId,
			},
			onAnswered: (next, acceptedAt) =>
				void this.preflightAndConnect(guildId, channelId, {...options, attemptStartedAt: acceptedAt}, next),
			onCancelled: () => voiceEngineV2AppConnectionHostAdapter.clearInFlightConnect(),
		});
		if (decision.type === 'refused') {
			if (decision.unavailableChannelId !== null) {
				this.clearUnavailableVoiceTarget(decision.unavailableChannelId, 'preflight');
			}
			return Promise.resolve();
		}
		if (decision.type === 'prompted') return Promise.resolve();
		this.releaseOwnLeftoverConnections(decision.guildId, channelId);
		return this.connectDirectly(decision.guildId, channelId, options);
	}

	private ownLeftoverConnectionIds(guildId: string | null, channelId: string): Array<string> {
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		const currentUserId = Users.getCurrentUser()?.id ?? null;
		const rejoin = this.fluxerVoiceRejoins.current;
		const leftovers: Array<string> = [];
		for (const voiceState of Object.values(this.getAllVoiceStatesInChannel(guildId ?? ME, channelId))) {
			const connectionId = voiceState.connection_id;
			if (voiceState.user_id !== currentUserId || connectionId === adapter.connectionId) continue;
			if (rejoin?.holds(connectionId) === true || !adapter.wasGrantedConnection(connectionId)) continue;
			leftovers.push(connectionId);
		}
		return leftovers;
	}

	ownStaleConnectionIds(guildId: string | null, channelId: string, restoredConnectionId: string | null): Array<string> {
		if (!isFluxerVoiceSwitchOn()) return [];
		const leftovers = this.ownLeftoverConnectionIds(guildId, channelId);
		if (restoredConnectionId === null || leftovers.includes(restoredConnectionId)) return leftovers;
		return [...leftovers, restoredConnectionId];
	}

	private releaseOwnLeftoverConnections(guildId: string | null, channelId: string): void {
		if (!isFluxerVoiceSwitchOn()) return;
		for (const connectionId of this.ownLeftoverConnectionIds(guildId, channelId)) {
			sendVoiceStateDisconnect(guildId, connectionId);
		}
	}

	clearUnavailableVoiceTarget(channelId: string, reason: 'preflight' | 'gateway-error' | 'channel-delete'): void {
		logger.debug('Clearing unavailable voice target', {channelId, reason});
		this.transitionFacadeState({type: 'unavailableTarget.clear', channelId});
		VoiceSessionRestore.clearSnapshotForChannel(channelId);
		voiceEngineV2AppConnectionHostAdapter.forgetReconnectChannel(channelId);
	}

	private async connectDirectly(
		guildId: string | null,
		channelId: string,
		options: ConnectDirectlyOptions = {},
	): Promise<void> {
		this.pendingConnects += 1;
		try {
			const lease = await acquireDesktopVoiceLease(Channels.getChannel(channelId)?.name ?? '');
			if (lease === null) {
				voiceEngineV2AppConnectionHostAdapter.clearInFlightConnect();
				options.settled?.(ASK_DROPPED);
				return;
			}
			await keepDesktopVoiceLeaseDuring(() => this.connectDirectlyInTurn(guildId, channelId, options, lease));
		} finally {
			this.pendingConnects -= 1;
		}
	}

	private holdsLiveRejoinAttempt(): boolean {
		const attempt = this.rejoinAskAttemptId;
		return attempt !== null && voiceEngineV2AppConnectionHostAdapter.isLiveConnectionAttempt(attempt);
	}

	private async connectDirectlyInTurn(
		guildId: string | null,
		channelId: string,
		options: ConnectDirectlyOptions,
		lease: DesktopVoiceLease,
	): Promise<void> {
		const sequence = ++this.connectSequence;
		if (!isFluxerVoiceSwitchOn()) VoiceCallLayout.reset();
		this.syncCallLayoutChannel(channelId);
		if (this.disconnectPromise) {
			logger.debug('Waiting for voice teardown before starting a new connection', {guildId, channelId});
			await this.disconnectPromise;
		}
		if (this.channelMovePromise) await this.channelMovePromise;
		if (sequence !== this.connectSequence) {
			options.settled?.(JOINED_ANOTHER_CONNECT);
			return;
		}
		if (!lease.held()) {
			this.abandonConnectWithoutLease(guildId, channelId);
			options.settled?.(ASK_DROPPED);
			return;
		}
		const initialDecision = selectMediaEngineConnectRequestDecision(this.facadeSnapshot, {
			guildId,
			channelId,
			connected: voiceEngineV2AppConnectionHostAdapter.connected,
			connecting: voiceEngineV2AppConnectionHostAdapter.connecting,
			currentGuildId: voiceEngineV2AppConnectionHostAdapter.guildId,
			currentChannelId: voiceEngineV2AppConnectionHostAdapter.channelId,
		});
		if (initialDecision.type === 'noop') {
			options.settled?.(this.holdsLiveRejoinAttempt() ? ASK_DROPPED : JOINED_ANOTHER_CONNECT);
			return;
		}
		const earlyMicrophone = voiceEngineV2AppMediaExecutionAdapter.earlyMicrophone;
		const prepareMicrophone = shouldPrepareMicrophoneForVoiceConnect({
			guildId,
			channelId,
			selfMute: LocalVoiceState.getSelfMute(),
			selfDeaf: LocalVoiceState.getSelfDeaf(),
		});
		if (prepareMicrophone && this.expectsFluxerVoice(guildId, channelId)) {
			earlyMicrophone.open(channelId);
		} else {
			earlyMicrophone.cancel(EarlyMicrophoneEnd.REPLACED);
			if (prepareMicrophone) {
				void voiceEngineV2AppMediaExecutionAdapter.prepareMicrophonePermissionForConnect().catch((error) => {
					logger.warn('Microphone permission warm-up before voice connect failed; joining listen-only', {error});
				});
			}
		}
		try {
			await this.startVoiceConnection(guildId, channelId, options, sequence, lease);
		} finally {
			earlyMicrophone.arm(channelId, voiceEngineV2AppConnectionHostAdapter.connectionState);
		}
	}

	private expectsFluxerVoice(guildId: string | null, channelId: string): boolean {
		const guildEnrolled =
			guildId !== null && Guilds.getGuild(guildId)?.features.has(GuildFeatures.FLUXER_VOICE) === true;
		const voiceStates = Object.values(this.getAllVoiceStatesInChannel(guildId ?? ME, channelId));
		const joinGateOpen = fluxerVoiceJoinGate().ok;
		return fluxerVoicePrewarmPolicy.expectsFluxerVoice(channelId, {guildEnrolled, voiceStates, joinGateOpen});
	}

	private async startVoiceConnection(
		guildId: string | null,
		channelId: string,
		options: ConnectDirectlyOptions,
		sequence: number,
		lease: DesktopVoiceLease,
	): Promise<void> {
		const connectDecision = selectMediaEngineConnectRequestDecision(this.facadeSnapshot, {
			guildId,
			channelId,
			connected: voiceEngineV2AppConnectionHostAdapter.connected,
			connecting: voiceEngineV2AppConnectionHostAdapter.connecting,
			currentGuildId: voiceEngineV2AppConnectionHostAdapter.guildId,
			currentChannelId: voiceEngineV2AppConnectionHostAdapter.channelId,
		});
		if (connectDecision.type === 'noop') {
			options.settled?.(this.holdsLiveRejoinAttempt() ? ASK_DROPPED : JOINED_ANOTHER_CONNECT);
			return;
		}
		if (connectDecision.type === 'move-user') {
			this.transitionFacadeState({
				type: 'userMove.requested',
				guildId: connectDecision.guildId,
				channelId: connectDecision.channelId,
			});
			await this.disconnectForChannelMove('user');
			if (sequence !== this.connectSequence) {
				options.settled?.(JOINED_ANOTHER_CONNECT);
				return;
			}
		}
		if (!lease.held()) {
			this.abandonConnectWithoutLease(guildId, channelId);
			options.settled?.(ASK_DROPPED);
			return;
		}
		if (
			!isFluxerVoiceSwitchOn() &&
			(options.throttled ?? true) &&
			voiceEngineV2AppConnectionHostAdapter.connectThrottleRemainingMs() > 0
		) {
			voiceEngineV2AppConnectionHostAdapter.warnConnectThrottled();
			options.settled?.(ASK_DROPPED);
			return;
		}
		voiceEngineV2AppConnectionHostAdapter.startConnection(guildId, channelId, options.attemptStartedAt);
		if (!isFluxerVoiceSwitchOn() && options.deferNavigationUntilConnected !== true) {
			this.navigateToVoiceChannel(guildId, channelId);
		}
		this.rejoinAskAttemptId =
			options.settled === undefined ? null : voiceEngineV2AppConnectionHostAdapter.connectionAttemptId;
		const initialViewerStreamKeys = replaceWatchedStreamKeys(options.initialViewerStreamKeys ?? [], {
			sync: false,
		}).keys;
		this.sendVoiceStateConnectAfterThrottle(
			guildId,
			channelId,
			initialViewerStreamKeys,
			options.keptConnectionId ?? null,
			options.settled ?? null,
			options.throttled ?? true,
		);
	}

	private sendVoiceStateConnectAfterThrottle(
		guildId: string | null,
		channelId: string,
		viewerStreamKeys: ReadonlyArray<string>,
		keptConnectionId: string | null,
		settled: FluxerVoiceRejoinAskSettled | null,
		throttled: boolean,
	): void {
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		const attemptId = adapter.connectionAttemptId;
		const outcome = this.connectRequestGate.submit(
			attemptId,
			() => {
				adapter.noteConnectRequestSent(guildId, channelId);
				sendVoiceStateConnect(
					guildId,
					channelId,
					viewerStreamKeys,
					this.fluxerVoiceRefusalHandler(attemptId, guildId, channelId),
					keptConnectionId,
					settled === null ? undefined : (write) => settled(write === null ? ASK_DROPPED : {type: 'written', write}),
				);
			},
			(drop) => settled?.(drop === 'replaced' ? JOINED_ANOTHER_CONNECT : ASK_DROPPED),
			throttled,
		);
		if (outcome === 'held') {
			logger.debug('Deferring the voice state update until the connect throttle window ends', {channelId});
		}
	}

	private abandonConnectWithoutLease(guildId: string | null, channelId: string): void {
		logger.info('Dropped a voice connect after another account took the call', {guildId, channelId});
		voiceEngineV2AppConnectionHostAdapter.clearInFlightConnect();
	}

	private fluxerVoiceRefusalHandler(
		attemptId: number,
		guildId: string | null,
		channelId: string,
	): (reason: FluxerVoiceJoinGateReason) => void {
		return (reason) => {
			const attempt = this.failedAttemptTarget(attemptId, guildId, channelId);
			void this.failInPlace('refused', attempt).then(() => showFluxerVoiceRefusalModal(reason));
		};
	}

	private cancelDeferredVoiceStateConnect(): void {
		this.connectRequestGate.cancel();
	}

	private serverMoveConnection(): ServerMoveConnection {
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		return {
			connectionId: adapter.connectionId,
			channelId: adapter.channelId,
			connected: adapter.connected && !adapter.connecting,
		};
	}

	private navigateToVoiceChannel(guildId: string | null, channelId: string): void {
		NavigationCommands.selectChannel(guildId ?? ME, channelId);
	}

	private followServerMove(guildId: string | null, voiceState: VoiceState): boolean {
		const channelId = voiceState.channel_id;
		const connectionId = voiceState.connection_id;
		if (!channelId || !connectionId) return false;
		const updatedGuildId = guildId ?? voiceState.guild_id ?? null;
		if (!isFluxerVoiceSwitchOn()) return this.followServerMoveAsMain(updatedGuildId, channelId, connectionId);
		const step = this.serverMoveUpdateHold.follow(channelId, connectionId, updatedGuildId, this.serverMoveConnection());
		if (step.type === 'none') return false;
		VoiceRuntime.followServerMove(
			{guildId: voiceEngineV2AppConnectionHostAdapter.guildId, channelId: step.from},
			{guildId: updatedGuildId, channelId},
		);
		this.syncCallLayoutChannel(channelId);
		if (step.type === 'stay') {
			this.serverMoveCamera.clear();
			return false;
		}
		if (step.type === 'teardown') this.switchServerMove(step.teardown);
		if (step.type === 'prepare') this.prepareServerMove(step.teardown, step.update);
		return true;
	}

	private followServerMoveAsMain(guildId: string | null, channelId: string, connectionId: string): boolean {
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		if (connectionId !== adapter.connectionId || !adapter.connected || adapter.connecting) return false;
		if (channelId === adapter.channelId) return false;
		this.syncCallLayoutChannel(channelId);
		void keepDesktopVoiceLeaseDuring(() =>
			this.disconnectForChannelMove('server').finally(() => {
				adapter.recoverConnectionExpectation(guildId, channelId, null);
			}),
		);
		return true;
	}

	private prepareServerMove(teardown: ServerMoveTeardown, update: VoiceServerUpdateData): void {
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		const settle = (ready: boolean): void => {
			const step = this.serverMoveUpdateHold.prepared(teardown, update);
			if (step === 'adopt') return;
			if (step === 'stale') {
				adapter.discardPreparedServerMove(update);
				return;
			}
			logger.info('Leaving the old room for the server move target', {
				connectionId: update.connection_id,
				channelId: update.channel_id,
				targetConnected: ready,
			});
			this.switchServerMove(teardown, ready);
		};
		adapter.prepareServerMove(update, this.fluxerVoiceHandlers()).then(settle, (error) => {
			logger.warn('Connecting the server move target failed', {error, channelId: update.channel_id});
			settle(false);
		});
	}

	private switchServerMove(teardown: ServerMoveTeardown, adopt = false): void {
		void keepDesktopVoiceLeaseDuring(() =>
			this.disconnectForChannelMove('server', adopt).finally(() => {
				const landing = this.serverMoveUpdateHold.finish(teardown);
				if (landing === null) return;
				if (landing.type === 'removed') {
					void this.disconnectFromVoiceChannel('server');
					return;
				}
				voiceEngineV2AppConnectionHostAdapter.recoverConnectionExpectation(
					teardown.guildId,
					landing.channelId,
					landing.held,
				);
				if (landing.held === null) {
					voiceEngineV2AppConnectionHostAdapter.discardPreparedServerMove();
					return;
				}
				this.handleVoiceServerUpdate(landing.held);
			}),
		);
	}

	private syncCallLayoutChannel(channelId: string | null): void {
		if (this.callLayoutChannelId === channelId) return;
		this.callLayoutChannelId = channelId;
		VoiceCallLayout.reset();
		CallMediaPrefs.reset();
	}

	private failedAttemptTarget(attemptId: number, guildId: string | null, channelId: string): VoiceFailedAttempt {
		return {attemptId, guildId, channelId, connectionId: voiceEngineV2AppConnectionHostAdapter.connectionId};
	}

	private currentFailedAttemptTarget(): VoiceFailedAttempt | null {
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		const target =
			adapter.channelId !== null
				? {guildId: adapter.guildId, channelId: adapter.channelId}
				: adapter.connectFailedTarget;
		if (target === null) return null;
		return this.failedAttemptTarget(adapter.connectionAttemptId, target.guildId, target.channelId);
	}

	private endCallForServer(attempt: VoiceFailedAttempt): void {
		if (!voiceEngineV2AppConnectionHostAdapter.isLiveConnectionAttempt(attempt.attemptId)) return;
		void this.disconnectFromVoiceChannel('server');
	}

	private failInPlace(failure: VoiceConnectionInPlaceFailure, attempt: VoiceFailedAttempt | null): Promise<void> {
		if (attempt === null) return Promise.resolve();
		if (!voiceEngineV2AppConnectionHostAdapter.isLiveConnectionAttempt(attempt.attemptId)) return Promise.resolve();
		this.dropPendingFluxerVoiceRejoin();
		this.endFluxerVoiceRejoin();
		return this.tearDownVoiceConnection({
			reason: 'failInPlace',
			leave: false,
			failure,
			attempt,
		});
	}

	failAttemptInPlace(
		target: VoiceCallTarget,
		attemptStartedAt: number,
		failure: VoiceConnectionInPlaceFailure,
	): Promise<void> {
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		if (adapter.attemptStartedAt !== attemptStartedAt) return Promise.resolve();
		if (adapter.channelId !== target.channelId || (adapter.guildId ?? null) !== target.guildId) {
			return Promise.resolve();
		}
		return this.failInPlace(
			failure,
			this.failedAttemptTarget(adapter.connectionAttemptId, target.guildId, target.channelId),
		);
	}

	replaceRunningAttempt(): void {
		this.silenceOutboundNow();
		this.cancelDeferredVoiceStateConnect();
		voiceEngineV2AppConnectionHostAdapter.cancelAttemptForReplacement();
	}

	async restoreVoiceSession(
		snapshot: VoiceSessionRestoreSnapshot,
		options?: {
			restoreVideo?: boolean;
			restoreStream?: boolean;
			ownStaleConnectionId?: string | null;
		},
	): Promise<void> {
		this.prepareVoiceSessionRestore(snapshot, options);
		await this.connectToVoiceChannel(snapshot.guildId, snapshot.channelId, {
			ownStaleConnectionId: options?.ownStaleConnectionId ?? null,
			deferNavigationUntilConnected: true,
		});
		if (
			!voiceEngineV2AppConnectionHostAdapter.connecting &&
			!(
				voiceEngineV2AppConnectionHostAdapter.connected &&
				voiceEngineV2AppConnectionHostAdapter.guildId === snapshot.guildId &&
				voiceEngineV2AppConnectionHostAdapter.channelId === snapshot.channelId
			)
		) {
			this.clearPreparedVoiceSessionRestore(snapshot);
		}
	}

	prepareVoiceSessionRestore(
		snapshot: VoiceSessionRestoreSnapshot,
		options?: {
			restoreVideo?: boolean;
			restoreStream?: boolean;
		},
	): void {
		this.transitionFacadeState({
			type: 'sessionRestore.prepare',
			guildId: snapshot.guildId,
			channelId: snapshot.channelId,
			restoreVideo: Boolean(options?.restoreVideo && snapshot.selfVideo),
			restoreStream: Boolean(options?.restoreStream && snapshot.selfStream),
		});
	}

	clearPreparedVoiceSessionRestore(snapshot?: Pick<VoiceSessionRestoreSnapshot, 'guildId' | 'channelId'>): void {
		if (!snapshot) {
			this.transitionFacadeState({type: 'sessionRestore.clear'});
			return;
		}
		this.transitionFacadeState({
			type: 'sessionRestore.clearTarget',
			guildId: snapshot.guildId,
			channelId: snapshot.channelId,
		});
	}

	private resetLocalMediaAndScreenShareTracking(): void {
		voiceEngineV2AppScreenShareExecutionAdapter.resetStreamTracking();
		voiceEngineV2AppMediaExecutionAdapter.resetStreamTracking();
	}

	private async stopActiveScreenShareForTeardown(context: 'disconnect' | 'channel_move'): Promise<void> {
		if (!LocalVoiceState.getSelfStream()) return;
		try {
			await voiceEngineV2AppScreenShareExecutionAdapter.setScreenShareEnabled(this.room, false, {
				sendUpdate: false,
				playSound: false,
			});
		} catch (error) {
			logger.warn('Failed to stop screen share during teardown', {context, error});
		}
	}

	async disconnectFromVoiceChannel(reason: 'user' | 'error' | 'server' = 'user'): Promise<void> {
		await this.endVoiceCall(reason, reason === 'user');
	}

	private async endVoiceCall(reason: 'user' | 'error' | 'server', leave: boolean): Promise<void> {
		this.cancelGatewayRebind?.();
		this.cancelGatewayRebind = null;
		if (leave) VoiceRuntime.cancelPendingRestore();
		const recovering = reason === 'error' ? null : this.recoveringCall();
		if (reason === 'user') {
			this.connectSequence += 1;
			this.serverMoveUpdateHold.clear();
			this.serverMoveCamera.clear();
			this.dropPendingFluxerVoiceRejoin();
			this.fluxerVoiceRejoins.leave(voiceEngineV2AppConnectionHostAdapter.connectionId);
			this.watchHold.clear();
		} else if (reason === 'server') {
			this.dropPendingFluxerVoiceRejoin();
			this.endFluxerVoiceRejoin();
		}
		this.cancelDeferredVoiceStateConnect();
		await this.tearDownVoiceConnection({reason, leave, recovering});
	}

	private recoveringCall(): VoiceCallTarget | null {
		const rejoin = this.fluxerVoiceRejoins.current ?? this.pendingFluxerVoiceRejoin;
		if (rejoin !== null) return {guildId: rejoin.guildId, channelId: rejoin.channelId};
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		if (!isFluxerVoiceSwitchOn()) return null;
		return adapter.shouldAutoReconnect ? adapter.lastConnectedChannel : null;
	}

	private async tearDownVoiceConnection(teardown: VoiceTeardown): Promise<void> {
		this.serverMoveUpdateHold.clear();
		const inFlight = this.disconnectPromise;
		if (inFlight !== null && !escalatesTeardown(this.disconnectReason, teardown.reason)) {
			logger.debug('Voice teardown already in progress', {reason: teardown.reason});
			return inFlight;
		}
		const run = () =>
			this.runDisconnectFromVoiceChannel(inFlight === null ? teardown : this.afterRecoveringTeardown(teardown));
		const disconnectPromise = inFlight === null ? run() : inFlight.then(run, run);
		this.disconnectPromise = disconnectPromise;
		this.disconnectReason = teardown.reason;
		try {
			await disconnectPromise;
		} finally {
			if (this.disconnectPromise === disconnectPromise) {
				this.disconnectPromise = null;
				this.disconnectReason = null;
			}
		}
	}

	private afterRecoveringTeardown(teardown: VoiceTeardown): VoiceTeardown {
		if (teardown.reason === 'failInPlace' || teardown.recovering !== null) return teardown;
		return {...teardown, recovering: this.recoveringCall()};
	}

	private async runDisconnectFromVoiceChannel(teardown: VoiceTeardown): Promise<void> {
		const {reason} = teardown;
		const state = voiceEngineV2AppConnectionHostAdapter.connectionState;
		const failing = teardown.reason === 'failInPlace' ? teardown : null;
		const live = holdsLiveConnection(state);
		const recovering = teardown.reason === 'failInPlace' || live ? null : teardown.recovering;
		const guildId = failing?.attempt.guildId ?? recovering?.guildId ?? state.guildId;
		const channelId = failing?.attempt.channelId ?? recovering?.channelId ?? state.channelId;
		const connectionId = state.connectionId ?? failing?.attempt.connectionId ?? null;
		const plan = planVoiceTeardown({reason, live: live || recovering !== null, connectionId});
		if (!plan.runs) return;
		if (teardown.leave) VoiceRuntime.noteSelfLeave();
		this.silenceOutboundNow();
		logger.debug('Voice teardown starting', {guildId, channelId, reason});
		this.cancelPendingServerDisconnect();
		this.cancelDeferredVoiceStateConnect();
		this.transitionFacadeState({
			type: 'disconnect.cleanupStarted',
			reason: teardown.reason === 'failInPlace' ? 'error' : teardown.reason,
		});
		await this.stopActiveScreenShareForTeardown('disconnect');
		this.clearViewerStreamKeys();
		this.stopTracking();
		this.statsHostAdapter.reset();
		if (plan.endsEpisode) VoiceSessionRestore.clearSnapshot();
		if (plan.clearsP2pConsent) VoiceP2pConsent.clear();
		if (plan.leaveConnectionId !== null) sendVoiceStateDisconnect(guildId, plan.leaveConnectionId);
		if (live && !isFluxerVoiceSwitchOn() && !StageStartDraft.silencesVoice) {
			SoundCommands.playSound(SoundType.VoiceDisconnect);
		}
		if (plan.resetsLayout || !isFluxerVoiceSwitchOn()) this.syncCallLayoutChannel(null);
		voiceEngineV2AppMediaStateAdapter.resetLocalMediaState('disconnect');
		voiceEngineV2AppMediaExecutionAdapter.resetMicrophoneFailureLatch();
		this.resetLocalMediaAndScreenShareTracking();
		this.voiceEngineV2Participants.clear();
		if (connectionId) {
			this.discardVoiceConnection(connectionId, {clearLocalState: true});
		} else {
			LocalVoiceState.clearConnectionState(connectionId);
		}
		if (teardown.reason === 'failInPlace') {
			voiceEngineV2AppConnectionHostAdapter.failAttemptInPlace(
				teardown.attempt.attemptId,
				teardown.attempt.guildId,
				teardown.attempt.channelId,
				teardown.failure,
			);
		} else {
			voiceEngineV2AppConnectionHostAdapter.disconnectFromVoiceChannel(teardown.reason);
		}
		if (plan.endsEpisode) VoiceSessionRestore.clearSnapshot();
		this.releaseOutboundSilence();
		logger.debug('Voice teardown complete', {channelId, reason});
		this.transitionFacadeState({type: 'cleanup.complete'});
	}

	private async disconnectForChannelMove(reason: 'user' | 'server', adopt = false): Promise<void> {
		const move = this.runDisconnectForChannelMove(reason, adopt);
		this.channelMovePromise = move;
		try {
			await move;
		} finally {
			if (this.channelMovePromise === move) this.channelMovePromise = null;
		}
	}

	private async runDisconnectForChannelMove(reason: 'user' | 'server', adopt: boolean): Promise<void> {
		if (reason === 'user') this.serverMoveUpdateHold.clear();
		if (reason === 'user') this.serverMoveCamera.clear();
		if (reason === 'user') voiceEngineV2AppConnectionHostAdapter.closePreparedServerMove();
		this.dropPendingFluxerVoiceRejoin();
		this.endFluxerVoiceRejoin();
		this.cancelDeferredVoiceStateConnect();
		const {guildId, connectionId, connected, connecting, channelId} =
			voiceEngineV2AppConnectionHostAdapter.connectionState;
		if (!connected && !connecting && !channelId) return;
		this.silenceOutboundNow();
		logger.debug('Voice teardown for channel move', {guildId, channelId});
		this.cancelPendingServerDisconnect();
		this.transitionFacadeState({type: 'channelMove.cleanupStarted', reason});
		await this.stopActiveScreenShareForTeardown('channel_move');
		this.clearViewerStreamKeys();
		this.stopTracking();
		this.statsHostAdapter.reset();
		if (reason === 'user' && connectionId) {
			sendVoiceStateDisconnect(guildId, connectionId);
		}
		if (!isFluxerVoiceSwitchOn()) VoiceCallLayout.reset();
		voiceEngineV2AppMediaStateAdapter.resetLocalMediaState('disconnect');
		voiceEngineV2AppMediaExecutionAdapter.resetMicrophoneFailureLatch();
		this.resetLocalMediaAndScreenShareTracking();
		this.voiceEngineV2Participants.clear();
		if (reason === 'user' && connectionId) {
			this.discardVoiceConnection(connectionId, {clearLocalState: true});
		} else {
			LocalVoiceState.clearConnectionState(connectionId);
		}
		voiceEngineV2AppConnectionHostAdapter.disconnectForChannelMove(adopt);
		if (!isFluxerVoiceSwitchOn()) SoundCommands.playSound(SoundType.UserMove);
		this.releaseOutboundSilence();
		this.transitionFacadeState({type: 'cleanup.complete'});
	}

	private scheduleDeferredServerDisconnect(connectionId: string): void {
		this.cancelPendingServerDisconnect();
		this.transitionFacadeState({type: 'serverDisconnect.schedule', connectionId});
		this.pendingServerDisconnectTimeout = setTimeout(() => {
			const currentVoiceState = voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId);
			const currentVoiceStateChannelId = currentVoiceState?.channel_id ?? null;
			if (
				shouldRunMediaEngineDeferredDisconnect(this.facadeSnapshot, {
					connectionId,
					currentConnectionId: voiceEngineV2AppConnectionHostAdapter.connectionId,
					connected: voiceEngineV2AppConnectionHostAdapter.connected,
					currentVoiceStateChannelId,
				})
			) {
				logger.debug('Deferred disconnect executing - no VOICE_SERVER_UPDATE received', {connectionId});
				void this.disconnectFromVoiceChannel('server');
			} else if (currentVoiceStateChannelId) {
				logger.debug('Deferred disconnect ignored because voice state is active again', {
					connectionId,
					channelId: currentVoiceStateChannelId,
				});
			}
			this.pendingServerDisconnectTimeout = null;
			this.transitionFacadeState({type: 'serverDisconnect.timeoutElapsed', connectionId});
		}, DEFERRED_DISCONNECT_TIMEOUT_MS);
		logger.debug('Scheduled deferred disconnect', {connectionId, timeoutMs: DEFERRED_DISCONNECT_TIMEOUT_MS});
	}

	private isPushToTalkActive(): boolean {
		if (Keybind.isPushToTalkRequired()) return true;
		if (getActiveVoiceProcessingMode(VoiceSettings) === 'studio') return false;
		return Keybind.isPushToTalkEffective();
	}

	private isPushToMuteActive(): boolean {
		return Keybind.isPushToMuteEffective();
	}

	private syncVoiceEngineV2AudioControlsFromAppState(): void {
		this.voiceEngineV2Controller.setAudioControls(getVoiceAudioControlsFromAppState());
	}

	private getSelfMuteForVoiceStatePayload(): boolean {
		this.syncVoiceEngineV2AudioControlsFromAppState();
		const snapshot = this.voiceEngineV2Snapshot;
		if (selectVoiceEngineV2AppSelfMuteForVoiceStatePayload(snapshot)) return true;
		return !isFluxerVoiceSwitchOn() && selectVoiceEngineV2AppTransmitMutedForVoiceStatePayload(snapshot);
	}

	private cancelPendingServerDisconnect(): void {
		if (this.pendingServerDisconnectTimeout) {
			clearTimeout(this.pendingServerDisconnectTimeout);
			this.pendingServerDisconnectTimeout = null;
			logger.debug('Cancelled pending server disconnect', {
				connectionId: this.pendingServerDisconnectConnectionId,
			});
		}
		this.transitionFacadeState({type: 'serverDisconnect.cancel'});
	}

	private seedLocalVoiceStateFromServerUpdate(raw: VoiceServerUpdateData): void {
		const previousConnectionId = voiceEngineV2AppConnectionHostAdapter.connectionId;
		const currentVoiceState = raw.connection_id
			? voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(raw.connection_id)
			: null;
		const resolvedGuildId = raw.guild_id ?? voiceEngineV2AppConnectionHostAdapter.guildId ?? null;
		const resolvedChannelId = raw.channel_id ?? voiceEngineV2AppConnectionHostAdapter.channelId ?? null;
		if (!raw.connection_id) return;
		const seededViewerStreamKeys = this.replaceViewerStreamConnectionId(
			getWatchedStreamKeys(),
			resolvedGuildId,
			resolvedChannelId,
			previousConnectionId,
			raw.connection_id,
		);
		const forcedConnectionId = this.forcedSelfMuteConnectionId;
		LocalVoiceState.seedConnectionState(raw.connection_id, {
			selfMute: seededSelfMute({
				server: currentVoiceState?.self_mute,
				forced:
					forcedConnectionId !== null &&
					(forcedConnectionId === raw.connection_id || forcedConnectionId === previousConnectionId),
				held: this.isPushToTalkActive() || this.isPushToMuteActive(),
				speakDenied: isVoiceSpeakPermissionDenied(resolvedGuildId, resolvedChannelId),
				local: LocalVoiceState.getSelfMute(),
				fluxerVoice: isFluxerVoiceSwitchOn(),
			}),
			selfDeaf: currentVoiceState?.self_deaf ?? LocalVoiceState.getSelfDeaf(),
			selfVideo: currentVoiceState?.self_video ?? LocalVoiceState.getSelfVideo(),
			selfStream: currentVoiceState?.self_stream ?? LocalVoiceState.getSelfStream(),
			viewerStreamKeys: seededViewerStreamKeys,
		});
		replaceWatchedStreamKeys(seededViewerStreamKeys, {sync: false});
		const currentUserId = Users.getCurrentUser()?.id;
		if (currentUserId) {
			this.migratePinnedScreenShareIdentity(currentUserId, previousConnectionId, raw.connection_id);
		}
	}

	handleVoiceServerLost(connectionId: string): void {
		if (voiceEngineV2AppConnectionHostAdapter.connectionId !== connectionId) return;
		logger.info('Voice server lost, waiting for the next VOICE_SERVER_UPDATE', {connectionId});
		voiceEngineV2AppConnectionHostAdapter.handleVoiceServerLost(connectionId);
	}

	handleVoiceServerUpdate(raw: VoiceServerUpdateData): void {
		if (
			raw.connection_id &&
			this.fluxerVoiceRejoins.ignoresServerUpdate({
				connectionId: raw.connection_id,
				guildId: raw.guild_id ?? null,
				channelId: raw.channel_id ?? null,
			})
		) {
			logger.info('Ignoring VOICE_SERVER_UPDATE for a connection the rejoin gave up or left behind', {
				connectionId: raw.connection_id,
			});
			return;
		}
		const offer = this.serverMoveUpdateHold.offer(raw, this.serverMoveConnection());
		if (offer.type === 'prepare') {
			logger.info('Connecting the server move target while the old room stays', {
				connectionId: raw.connection_id,
				channelId: raw.channel_id,
			});
			this.prepareServerMove(offer.teardown, offer.update);
			return;
		}
		if (offer.type === 'held') {
			logger.info('Deferring VOICE_SERVER_UPDATE until the server move teardown ends', {
				connectionId: raw.connection_id,
				channelId: raw.channel_id,
			});
			return;
		}
		if (raw.connection_id && raw.connection_id === this.pendingServerDisconnectConnectionId) {
			this.cancelPendingServerDisconnect();
		}
		if (!raw.ice_servers && !raw.fluxer_voice) VoiceP2pConsent.clear();
		this.handleVoiceServerUpdateViaJs(raw);
	}

	private handleVoiceServerUpdateViaJs(raw: VoiceServerUpdateData): void {
		const activeRoom = voiceEngineV2AppConnectionHostAdapter.room;
		if (
			raw.fluxer_voice === true &&
			activeRoom !== null &&
			voiceEngineV2AppConnectionHostAdapter.connected &&
			fluxerVoiceRoomIgnoresServerUpdate(activeRoom, raw.connection_id, raw.endpoint)
		) {
			logger.info('Ignoring VOICE_SERVER_UPDATE for the current voice server', {
				connectionId: raw.connection_id,
			});
			return;
		}
		const expectedChannelId = voiceEngineV2AppConnectionHostAdapter.channelId;
		const currentVoiceState = raw.connection_id
			? voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(raw.connection_id)
			: null;
		if (
			voiceEngineV2AppConnectionHostAdapter.connected &&
			raw.channel_id &&
			currentVoiceState?.channel_id &&
			currentVoiceState.channel_id !== raw.channel_id
		) {
			logger.warn('Ignoring VOICE_SERVER_UPDATE that conflicts with known voice state', {
				expectedChannelId,
				incomingChannelId: raw.channel_id,
				connectionId: raw.connection_id,
				voiceStateChannelId: currentVoiceState.channel_id,
			});
			return;
		}
		if (
			raw.channel_id &&
			expectedChannelId &&
			raw.channel_id !== expectedChannelId &&
			this.pendingUserMove?.channelId === expectedChannelId &&
			voiceEngineV2AppConnectionHostAdapter.connecting
		) {
			logger.warn('Ignoring VOICE_SERVER_UPDATE during user-initiated move', {
				expectedChannelId,
				incomingChannelId: raw.channel_id,
				connectionId: raw.connection_id,
			});
			return;
		}
		const resolvedGuildId = raw.guild_id ?? voiceEngineV2AppConnectionHostAdapter.guildId ?? null;
		const resolvedChannelId = raw.channel_id ?? voiceEngineV2AppConnectionHostAdapter.channelId ?? null;
		this.seedLocalVoiceStateFromServerUpdate(raw);
		const shouldPreserveLocalMedia =
			Boolean(this.facadeSnapshot.context.activeConnection) &&
			this.facadeSnapshot.context.activeConnection?.guildId === resolvedGuildId &&
			this.facadeSnapshot.context.activeConnection?.channelId === resolvedChannelId;
		const shouldApplyPendingSessionRestore =
			Boolean(this.pendingSessionRestore) &&
			this.pendingSessionRestore?.guildId === resolvedGuildId &&
			this.pendingSessionRestore?.channelId === resolvedChannelId;
		const currentRoom = voiceEngineV2AppConnectionHostAdapter.room;
		const isConversion = !raw.ice_servers && !raw.fluxer_voice && currentRoom !== null && isVoiceMeshRoom(currentRoom);
		if (raw.fluxer_voice !== true && resolvedChannelId !== null) {
			voiceEngineV2AppMediaExecutionAdapter.earlyMicrophone.release(resolvedChannelId, EarlyMicrophoneEnd.OTHER_ENGINE);
		}
		voiceEngineV2AppConnectionHostAdapter.handleVoiceServerUpdate(
			raw,
			(room, attemptId, guildId, channelId, prepared = false) => {
				const roomEventDependencies = buildRoomEventDependencies({
					disableCamera: () => this.setCameraEnabled(false),
					resetStreamTracking: () => this.resetLocalMediaAndScreenShareTracking(),
					participants: this.voiceEngineV2Participants,
					sourceLifecycleBridge: this.voiceEngineV2SourceLifecycleBridge,
					isUserMovePending: () => this.pendingUserMove !== null,
				});
				bindRoomEvents(
					room,
					attemptId,
					guildId,
					channelId,
					{
						onConnected: async () => {
							const current = this.fluxerVoiceRejoins.current;
							if (current !== null) this.rejoinAttemptId = attemptId;
							const rejoin = current?.targets(guildId, channelId) === true ? current : null;
							const rejoinCamera = rejoin?.takeCamera(room.localParticipant.isCameraEnabled) === true;
							const rejoinScreen = this.takeRejoinScreen(rejoin);
							const movedCamera = this.serverMoveCamera.takeCamera(
								channelId,
								voiceEngineV2AppConnectionHostAdapter.connectionId,
							);
							this.serverMoveUpdateHold.landed(channelId, voiceEngineV2AppConnectionHostAdapter.connectionId);
							this.fluxerVoiceRejoins.connected(rejoin, voiceEngineV2AppConnectionHostAdapter.connectionId);
							this.transitionFacadeState({type: 'connection.connected', guildId, channelId});
							if (!isFluxerVoiceSwitchOn()) this.navigateToVoiceChannel(guildId, channelId);
							this.resumeHeldWatches();
							this.startTracking(room);
							const restoresMedia =
								shouldPreserveLocalMedia ||
								shouldApplyPendingSessionRestore ||
								rejoinCamera ||
								rejoinScreen !== null ||
								movedCamera;
							if (rejoinScreen !== null) {
								voiceEngineV2AppMediaStateAdapter.applyScreenShareState(true, {sendUpdate: true});
							}
							const roomActive =
								(restoresMedia || prepared) &&
								(await whenRoomActive(voiceEngineV2AppConnectionHostAdapter, room, attemptId));
							if (roomActive && prepared) VoiceEngineV2AppSubscriptionAdapter.reconcileSubscriptions();
							if (rejoinScreen !== null) await this.restoreRejoinScreen(room, rejoinScreen, roomActive);
							if (roomActive && shouldPreserveLocalMedia) {
								await this.restoreLocalMediaState(room);
							}
							if (isConversion) await this.reapplyVideoQualityLimits(room);
							if (roomActive && shouldApplyPendingSessionRestore) {
								await this.restorePendingSessionMedia();
							}
							if (roomActive && rejoinCamera) {
								await this.restoreRejoinCamera(room);
							}
							if (movedCamera) await this.settleServerMoveCamera(room, roomActive);
							voiceEngineV2AppMediaExecutionAdapter.resetMicrophoneFailureLatch();
							try {
								await this.reconcileLocalAudioState('voice room connected');
							} finally {
								voiceEngineV2AppMediaExecutionAdapter.earlyMicrophone.release(channelId, EarlyMicrophoneEnd.UNUSED);
							}
						},
						onDisconnected: () => {
							this.stopTracking();
							this.statsHostAdapter.reset();
							const notice = fluxerVoiceRoomEndNotice(room);
							if (notice !== null) {
								this.handleFluxerVoiceEnded(notice, this.failedAttemptTarget(attemptId, guildId, channelId));
							}
							this.runPendingFluxerVoiceRejoin(room);
						},
						onReconnecting: () => {
							this.statsHostAdapter.stopLatencyTracking();
							this.statsHostAdapter.stopStatsTracking();
						},
						onReconnected: () => {
							this.statsHostAdapter.incrementReconnectionCount();
							this.statsHostAdapter.startLatencyTracking();
							this.statsHostAdapter.startStatsTracking();
							voiceEngineV2AppMediaExecutionAdapter.resetMicrophoneFailureLatch();
							this.reconcileLocalAudioStateInBackground('voice room reconnected');
						},
					},
					roomEventDependencies,
					prepared,
				);
			},
			(isChannelMove, previousRoom) => {
				this.cancelPendingServerDisconnect();
				this.stopTracking();
				if (isChannelMove) {
					this.statsHostAdapter.reset();
				}
				this.voiceEngineV2Participants.clear();
				let shouldKeepPreviousRoomTracks = false;
				if (!isChannelMove && shouldPreserveLocalMedia && LocalVoiceState.getSelfStream()) {
					const pendingScreenShareReconnect =
						voiceEngineV2AppScreenShareExecutionAdapter.prepareScreenShareReconnect(previousRoom);
					if (pendingScreenShareReconnect) {
						this.transitionFacadeState({
							type: 'screenShareReconnect.prepare',
							snapshot: pendingScreenShareReconnect,
						});
						this.syncLocalVoiceStateWithServer({self_stream: true});
						shouldKeepPreviousRoomTracks = true;
					} else {
						this.transitionFacadeState({type: 'screenShareReconnect.clear'});
					}
				} else {
					this.transitionFacadeState({type: 'screenShareReconnect.clear'});
				}
				if (!shouldPreserveLocalMedia && this.facadeSnapshot.context.activeConnection) {
					voiceEngineV2AppMediaStateAdapter.resetLocalMediaState('disconnect');
					this.resetLocalMediaAndScreenShareTracking();
				}
				return shouldKeepPreviousRoomTracks;
			},
			(_room, _attemptId) => {},
			(newRoom, attemptId, guildId, channelId) => {
				logger.debug('Region hot-swap complete, rebinding tracking', {guildId, channelId, attemptId});
				this.stopTracking();
				this.startTracking(newRoom);
				this.voiceEngineV2Participants.hydrateFromRoom(newRoom);
				VoiceEngineV2AppRemoteSpeakingAdapter.hydrateFromRoom(newRoom);
				VoiceEngineV2AppSubscriptionAdapter.reconcileSubscriptions();
				VoiceEngineV2AppPermissionAdapter.applyDeafen(newRoom, getEffectiveAudioState().effectiveDeaf);
				voiceEngineV2AppMediaExecutionAdapter.applyAllLocalAudioPreferences(newRoom);
				if (guildId && channelId) {
					VoiceEngineV2AppPermissionAdapter.syncWithPermissionState(guildId, channelId, newRoom);
				}
				voiceEngineV2AppMediaExecutionAdapter.resetMicrophoneFailureLatch();
				this.reconcileLocalAudioStateInBackground('region hot-swap complete');
				if (isConversion) void this.finishMeshConversion(currentRoom, newRoom);
			},
			(guildId, channelId, connectionId, attemptId, error) => {
				logger.warn('LiveKit connect failed, clearing gateway voice state', {error});
				if (channelId !== null && this.fluxerVoiceRejoins.current?.targets(guildId, channelId) === true) {
					void this.rejoinAfterFailedAttempt(guildId, channelId, connectionId);
					return;
				}
				if (!isFluxerVoiceSwitchOn()) {
					void this.disconnectFromVoiceChannel('error');
					return;
				}
				const reconnect = voiceEngineV2AppConnectionHostAdapter.lastConnectedChannel;
				if (voiceEngineV2AppConnectionHostAdapter.shouldAutoReconnect && reconnect?.channelId === channelId) {
					void this.disconnectFromVoiceChannel('error');
					return;
				}
				if (channelId === null) return;
				void this.failInPlace('transport', {attemptId, guildId, channelId, connectionId});
			},
			this.fluxerVoiceHandlers(),
		);
	}

	private fluxerVoiceHandlers(): FluxerVoiceHandlers {
		return {
			onFailed: (failure) => this.handleFluxerVoiceFailure(failure),
			rejoinTarget: () => this.fluxerVoiceRejoins.current,
			microphoneOpening: (channelId) => voiceEngineV2AppMediaExecutionAdapter.earlyMicrophone.isOpenFor(channelId),
			microphoneFault: (failing) => voiceEngineV2AppMediaExecutionAdapter.noteMicrophoneCaptureFault(failing),
			onRejoinRequested: (room, guildId, channelId) => {
				this.holdWatchedStreams();
				this.dropPendingFluxerVoiceRejoin();
				this.setPendingFluxerVoiceRejoin({
					room,
					guildId,
					channelId,
					connectionId: voiceEngineV2AppConnectionHostAdapter.connectionId,
					camera: LocalVoiceState.getSelfVideo(),
					screen: holdRejoinScreen(room),
				});
			},
			stagePromoted: (room, channelId, promotion) => void this.buildFluxerVoiceStageCapture(room, channelId, promotion),
			stageDemoted: (room) => void this.tearDownFluxerVoiceStageCapture(room),
		};
	}

	private async buildFluxerVoiceStageCapture(
		room: Room,
		channelId: string,
		promotion: FluxerVoiceStagePromotion,
	): Promise<void> {
		LocalVoiceState.updateSelfMute(true, 'stage_promote');
		this.syncLocalVoiceStateWithServer({self_mute: true});
		if (voiceEngineV2AppConnectionHostAdapter.room !== room) return;
		try {
			await voiceEngineV2AppMediaExecutionAdapter.enableMicrophone(room, channelId);
		} catch (error) {
			logger.warn('Microphone capture for a stage promote failed; the speaker stays muted', {error, channelId});
		}
		if (!promotion.current() || voiceEngineV2AppConnectionHostAdapter.room !== room) {
			await this.tearDownFluxerVoiceStageCapture(room);
			return;
		}
		this.reconcileLocalAudioStateInBackground('stage promote');
	}

	private async tearDownFluxerVoiceStageCapture(room: Room): Promise<void> {
		const participant = room.localParticipant;
		const settled = await Promise.allSettled([
			unpublishLocalMediaPublications(participant, getLocalMicrophonePublications(participant), {
				stopOnUnpublish: true,
			}),
			participant.isCameraEnabled ? this.setCameraEnabled(false) : Promise.resolve(),
			participant.isScreenShareEnabled ? this.setScreenShareEnabled(false) : Promise.resolve(),
		]);
		for (const result of settled) {
			if (result.status === 'rejected') {
				logger.warn('Stage demote left a local source behind', {error: result.reason});
			}
		}
	}

	private handleFluxerVoiceFailure(failure: FluxerVoiceAppFailure): void {
		void this.failInPlace('engine', this.currentFailedAttemptTarget());
		if (failure === FluxerVoiceAppFailure.CHUNK_LOAD_FAILED) {
			showFluxerVoiceRefusalModal(failure);
			return;
		}
		this.showVoiceErrorModal(
			VOICE_CONNECTION_FAILED_DESCRIPTOR,
			`voice.media-engine-facade.fluxer-voice-${failure}-error-modal`,
		);
	}

	private handleFluxerVoiceEnded(notice: FluxerVoiceEndNotice, attempt: VoiceFailedAttempt): void {
		const plan = planFluxerVoiceEndNotice(notice);
		if (plan.failure === null) {
			this.endCallForServer(attempt);
		} else {
			void this.failInPlace(plan.failure, attempt);
		}
		if (plan.modal?.kind === 'channelFull') showVoiceChannelFullModal();
		if (plan.modal?.kind === 'engineUnavailable') {
			this.showVoiceErrorModal(
				VOICE_ENGINE_UNAVAILABLE_DESCRIPTOR,
				'voice.media-engine-facade.fluxer-voice-engine-unavailable-error-modal',
			);
		}
		if (plan.modal?.kind === 'refusal') showFluxerVoiceRefusalModal(plan.modal.refusal);
		if (plan.toast !== null) this.showFluxerVoiceEndToast(plan.toast);
	}

	private showFluxerVoiceEndToast(toast: NonNullable<VoiceEndNoticeToast>): void {
		const i18n = this.i18n;
		if (!i18n) return;
		const descriptor = toast === 'engineStopped' ? VOICE_ENGINE_STOPPED_DESCRIPTOR : VOICE_CONNECTION_LOST_DESCRIPTOR;
		ToastCommands.createToast({type: 'error', children: i18n._(descriptor)});
	}

	private runPendingFluxerVoiceRejoin(room: Room): void {
		const lost = this.pendingFluxerVoiceRejoin;
		if (lost === null || lost.room !== room) return;
		this.setPendingFluxerVoiceRejoin(null);
		const step = this.fluxerVoiceRejoins.lost({...lost, serverLost: fluxerVoiceRoomServerLost(room)}, lost.screen);
		logger.debug('Rejoining after the fluxer_voice session requested it', {channelId: lost.channelId, step});
		this.logRejoinGiveUp(lost.channelId, step);
	}

	private logRejoinGiveUp(channelId: string, step: FluxerVoiceRejoinStep): void {
		if (step.type === 'giveUp') {
			logger.warn('Giving up the fluxer_voice rejoin, no voice server took it', {channelId});
		}
	}

	private async settleServerMoveCamera(room: Room, roomActive: boolean): Promise<void> {
		if (roomActive) await this.restoreRejoinCamera(room);
		if (!room.localParticipant.isCameraEnabled) {
			voiceEngineV2AppMediaStateAdapter.applyCameraState(false, {sendUpdate: true, forceSync: true});
		}
	}

	private async restoreRejoinCamera(room: Room): Promise<void> {
		if (room.localParticipant.isCameraEnabled) return;
		try {
			await this.setCameraEnabled(true, {deviceId: VoiceSettings.getVideoDeviceId()});
		} catch (error) {
			logger.warn('Failed to turn the camera back on after a fluxer_voice rejoin', {error});
		}
	}

	private takeRejoinScreen(rejoin: FluxerVoiceRejoin<FluxerVoiceRejoinScreen> | null): FluxerVoiceRejoinScreen | null {
		const screen = rejoin?.takeScreen() ?? null;
		if (screen === null) return null;
		const kept = this.pendingScreenShareReconnect;
		this.transitionFacadeState({type: 'screenShareReconnect.clear'});
		if (kept !== null) stopKeptScreenTracks(kept, screen.snapshot);
		return screen;
	}

	private async restoreRejoinScreen(room: Room, screen: FluxerVoiceRejoinScreen, roomActive: boolean): Promise<void> {
		let restored = false;
		if (roomActive) {
			try {
				restored = await voiceEngineV2AppScreenShareExecutionAdapter.restoreScreenShareAfterReconnect(
					room,
					screen.snapshot,
				);
			} catch (error) {
				logger.warn('Failed to bring the Go Live back after a fluxer_voice rejoin', {error});
			}
		}
		const adopted = room.localParticipant.getTrackPublication(Track.Source.ScreenShare)?.track?.mediaStreamTrack;
		if (!restored || adopted !== screen.snapshot.videoTrack) screen.release();
		if (
			!restored &&
			!room.localParticipant.isScreenShareEnabled &&
			!voiceEngineV2AppScreenShareExecutionAdapter.isScreenSharePending
		) {
			voiceEngineV2AppMediaStateAdapter.applyScreenShareState(false, {sendUpdate: true, forceSync: true});
		}
	}

	private dropPendingFluxerVoiceRejoin(): void {
		this.pendingFluxerVoiceRejoin?.screen?.release();
		this.setPendingFluxerVoiceRejoin(null);
	}

	private setPendingFluxerVoiceRejoin(pending: PendingFluxerVoiceRejoin | null): void {
		if (this.pendingFluxerVoiceRejoin === pending) return;
		this.pendingFluxerVoiceRejoin = pending;
		this.emitChange();
	}

	private async rejoinAfterFailedAttempt(
		guildId: string | null,
		channelId: string,
		connectionId: string | null,
	): Promise<void> {
		await this.tearDownVoiceConnection({reason: 'error', leave: false, recovering: null});
		const rejoin = this.fluxerVoiceRejoins.current;
		if (rejoin === null || !rejoin.targets(guildId, channelId)) return;
		const step = this.fluxerVoiceRejoins.lost(
			{guildId, channelId, connectionId, serverLost: false, camera: false},
			null,
		);
		this.logRejoinGiveUp(channelId, step);
	}

	private endFluxerVoiceRejoin(): void {
		this.fluxerVoiceRejoins.end();
	}

	private retryFluxerVoiceRejoin(code: GatewayErrorCode): boolean {
		const {channelId} = voiceEngineV2AppConnectionHostAdapter;
		const step = this.fluxerVoiceRejoins.refused(code, voiceEngineV2AppConnectionHostAdapter);
		if (step === null || channelId === null) return false;
		if (step.type === 'retry') {
			logger.info('The fluxer_voice rejoin was refused for now, retrying', {code, channelId, delayMs: step.delayMs});
			return true;
		}
		this.logRejoinGiveUp(channelId, step);
		return false;
	}

	handleVoiceApiAvailable(): void {
		const rejoin = this.fluxerVoiceRejoins.current;
		const step = this.fluxerVoiceRejoins.apiAnswering(voiceEngineV2AppConnectionHostAdapter);
		if (step === null || rejoin === null) return;
		if (step.type === 'retry') {
			logger.info('The API answers again, asking for the fluxer_voice rejoin now', {
				channelId: rejoin.channelId,
				delayMs: step.delayMs,
			});
			return;
		}
		this.logRejoinGiveUp(rejoin.channelId, step);
	}

	handleGatewayReady(guilds: Array<GuildReadyData>): void {
		voiceEngineV2AppVoiceStateAdapter.handleGatewayReady(guilds);
	}

	handleGuildCreate(guild: GuildReadyData): void {
		voiceEngineV2AppVoiceStateAdapter.handleGuildCreate(guild);
	}

	handleGuildDelete(guildId: string, unavailable: boolean): void {
		voiceEngineV2AppVoiceStateAdapter.handleGuildDelete(guildId);
		if (!unavailable && this.holdsVoiceCallIn((target) => target.guildId === guildId)) {
			void this.disconnectFromVoiceChannel('server');
		}
	}

	handlePassiveVoiceStates(guildId: string, voiceStates: Array<VoiceState>): void {
		const currentUserId = Users.getCurrentUser()?.id;
		for (const voiceState of voiceStates) {
			const stateWithGuild = storedStageVoiceState(
				{
					...voiceState,
					guild_id: voiceState.guild_id ?? guildId,
				},
				currentUserId,
			);
			voiceEngineV2AppVoiceStateAdapter.handleGatewayVoiceStateUpdate(guildId, stateWithGuild);
		}
	}

	handleGatewayVoiceStateUpdate(guildId: string | null, voiceState: VoiceState): void {
		this.applyGatewayVoiceStateUpdate(guildId, voiceState);
		this.resumeHeldWatches();
	}

	private holdWatchedStreams(): void {
		const now = Date.now();
		for (const streamKey of getWatchedStreamKeys()) {
			const parsed = parseStreamKey(streamKey);
			if (!parsed?.channelId) continue;
			const owner = voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(parsed.connectionId);
			if (!owner) continue;
			this.watchHold.keep(
				{
					guildId: parsed.guildId,
					channelId: parsed.channelId,
					userId: owner.user_id,
					connectionId: parsed.connectionId,
					pinned: isPinnedScreenShare(owner.user_id, parsed.connectionId),
				},
				now,
			);
		}
	}

	private resumeHeldWatches(): void {
		if (this.watchHold.empty) return;
		const adapter = voiceEngineV2AppConnectionHostAdapter;
		const channelId = adapter.channelId;
		if (!adapter.connected || channelId === null) return;
		const guildId = normalizeStreamGuildId(adapter.guildId);
		const streams = Object.values(this.getAllVoiceStatesInChannel(adapter.guildId ?? ME, channelId)).flatMap((state) =>
			state.connection_id
				? [{userId: state.user_id, connectionId: state.connection_id, streaming: state.self_stream === true}]
				: [],
		);
		for (const resumed of this.watchHold.resume(guildId, channelId, streams, Date.now())) {
			addWatchedStreamKey(getStreamKey(guildId, channelId, resumed.connectionId));
			if (resumed.pinned) {
				VoiceCallLayout.setPinnedParticipant(
					buildVoiceParticipantIdentity(resumed.userId, resumed.connectionId),
					VoiceTrackSource.ScreenShare,
				);
			}
		}
	}

	private applyGatewayVoiceStateUpdate(guildId: string | null, voiceState: VoiceState): void {
		const user = Users.getCurrentUser();
		if (
			user &&
			voiceState.user_id === user.id &&
			voiceState.session_id === GatewaySessions.foregroundConnection.sessionId &&
			isStageChannelId(voiceState.channel_id)
		) {
			voiceEngineV2AppConnectionHostAdapter.noteHeldStageJoin(guildId, voiceState.channel_id as string);
		}
		const isLocalConnection =
			user &&
			voiceState.user_id === user.id &&
			voiceState.connection_id === voiceEngineV2AppConnectionHostAdapter.connectionId;
		if (voiceEngineV2AppVoiceStateAdapter.isConnectionIgnored(voiceState.connection_id)) {
			voiceEngineV2AppVoiceStateAdapter.handleGatewayVoiceStateUpdate(guildId, voiceState);
			if (isLocalConnection) {
				this.handleCurrentLocalVoiceStateRemoval(guildId, voiceState);
			}
			return;
		}
		const previousConnectionState = voiceState.connection_id
			? voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(voiceState.connection_id)
			: null;
		const incomingViewerStreamKeys = normalizeVoiceMediaGraphViewerStreamKeys(voiceState.viewer_stream_keys);
		const previousLocalMediaState = isLocalConnection
			? {
					selfVideo: LocalVoiceState.getSelfVideo(),
					selfStream: LocalVoiceState.getSelfStream(),
				}
			: null;
		const previousLocalAudioState =
			isLocalConnection && previousConnectionState
				? {
						serverMute: isVoiceServerMuteActive(
							previousConnectionState,
							previousConnectionState.guild_id,
							previousConnectionState.channel_id,
						),
						serverDeaf: previousConnectionState.deaf,
						selfMute: previousConnectionState.self_mute,
						selfDeaf: previousConnectionState.self_deaf,
					}
				: null;
		const previousViewerStreamKeys: ReadonlyArray<string> = previousConnectionState?.viewer_stream_keys ?? [];
		const watchedAfterSuccessor =
			!isLocalConnection && voiceState.connection_id
				? this.migrateWatchedRemoteStreamConnection(guildId, voiceState)
				: null;
		const localServerPayload: VoiceStateSyncPayload | null =
			isLocalConnection && voiceState.channel_id && voiceState.connection_id
				? {
						guild_id: guildId,
						channel_id: voiceState.channel_id,
						connection_id: voiceState.connection_id,
						self_mute: voiceState.self_mute,
						self_deaf: voiceState.self_deaf,
						self_video: voiceState.self_video,
						self_stream: voiceState.self_stream,
						viewer_stream_keys: incomingViewerStreamKeys,
					}
				: null;
		const shouldApplyIncomingLocalState =
			localServerPayload === null
				? true
				: shouldApplyGatewayVoiceStateEcho(
						this.voiceEngineV2Snapshot,
						this.toEngineGatewayVoiceState(voiceState, guildId),
					);
		const serverKeepsViewerKeys = serverKeepsViewerStreamKeys(voiceState);
		const serverKeptViewerKeys =
			previousConnectionState === null || serverKeepsViewerStreamKeys(previousConnectionState);
		const adoptServerViewerKeys =
			shouldApplyIncomingLocalState &&
			serverKeepsViewerKeys &&
			serverKeptViewerKeys &&
			voiceState.fluxer_voice !== true;
		let projectedVoiceState = voiceState;
		if (isLocalConnection && !shouldApplyIncomingLocalState) {
			projectedVoiceState = {
				...voiceState,
				self_mute: LocalVoiceState.getSelfMute(),
				self_deaf: LocalVoiceState.getSelfDeaf(),
				self_video: LocalVoiceState.getSelfVideo(),
				self_stream: LocalVoiceState.getSelfStream(),
				viewer_stream_keys: LocalVoiceState.getViewerStreamKeys(),
			};
		} else if (isLocalConnection && !adoptServerViewerKeys) {
			projectedVoiceState = {...voiceState, viewer_stream_keys: LocalVoiceState.getViewerStreamKeys()};
		}
		voiceEngineV2AppVoiceStateAdapter.handleGatewayVoiceStateUpdate(guildId, projectedVoiceState);
		if (watchedAfterSuccessor !== null) {
			this.syncLocalVoiceStateWithServer({viewer_stream_keys: watchedAfterSuccessor});
		}
		if (!isLocalConnection && voiceEngineV2AppConnectionHostAdapter.connected && voiceState.channel_id) {
			if (!areOrderedStringArraysEqual(previousViewerStreamKeys, incomingViewerStreamKeys)) {
				this.playSpectatorSounds(previousViewerStreamKeys, incomingViewerStreamKeys);
			}
		}
		if (!isLocalConnection && voiceState.connection_id) {
			const previousGuildId = normalizeStreamGuildId(previousConnectionState?.guild_id);
			const nextGuildId = normalizeStreamGuildId(guildId ?? voiceState.guild_id);
			const previousChannelId = previousConnectionState?.channel_id ?? null;
			const nextChannelId = voiceState.channel_id ?? null;
			const leftPreviousStreamChannel =
				previousChannelId != null && (previousChannelId !== nextChannelId || previousGuildId !== nextGuildId);
			const streamEnded = voiceState.self_stream === false;
			const streamChannelId = leftPreviousStreamChannel ? previousChannelId : nextChannelId;
			const streamGuildId = leftPreviousStreamChannel ? previousGuildId : nextGuildId;
			if (streamChannelId && (streamEnded || leftPreviousStreamChannel)) {
				const streamKey = getStreamKey(streamGuildId, streamChannelId, voiceState.connection_id);
				if (leftPreviousStreamChannel && getWatchedStreamKeys().includes(streamKey)) {
					this.watchHold.holdForNextConnection(
						{
							guildId: streamGuildId,
							channelId: streamChannelId,
							userId: voiceState.user_id,
							connectionId: voiceState.connection_id,
							pinned: isPinnedScreenShare(voiceState.user_id, voiceState.connection_id),
						},
						Date.now(),
					);
				}
				if (streamEnded) {
					deferStopWatchingStreamKey(streamKey, {
						guildId: streamGuildId,
						channelId: streamChannelId,
					});
				} else {
					stopWatchingStreamKey(streamKey, {
						guildId: streamGuildId,
						channelId: streamChannelId,
					});
				}
			}
		}
		if (user && voiceState.user_id === user.id && voiceState.connection_id) {
			if (!voiceState.channel_id) {
				const removal = this.serverMoveUpdateHold.remove(voiceState.connection_id);
				if (removal === 'landing' && !isLocalConnection) {
					void this.disconnectFromVoiceChannel('server');
					return;
				}
			} else if (
				isFluxerVoiceSwitchOn() &&
				(isLocalConnection || this.serverMoveUpdateHold.tracks(voiceState.connection_id)) &&
				previousConnectionState?.channel_id &&
				previousConnectionState.channel_id !== voiceState.channel_id
			) {
				this.serverMoveCamera.begin(voiceState.channel_id, voiceState.connection_id, voiceState.self_video === true);
			}
			if (!isLocalConnection && this.followServerMove(guildId, voiceState)) return;
		}
		if (isLocalConnection) {
			const currentConnectionId = voiceEngineV2AppConnectionHostAdapter.connectionId;
			const isCurrentConnection = voiceState.connection_id === currentConnectionId;
			let shouldApplyCurrentServerState = true;
			const serverPayload = localServerPayload;
			if (this.handleCurrentLocalVoiceStateRemoval(guildId, voiceState)) {
				return;
			}
			if (voiceState.channel_id && voiceState.connection_id && isCurrentConnection) {
				const ptmActive = this.isPushToMuteActive();
				const pttActive = this.isPushToTalkActive();
				const applyServerState = shouldApplyIncomingLocalState;
				const speakDenied = isVoiceSpeakPermissionDenied(guildId ?? voiceState.guild_id, voiceState.channel_id);
				shouldApplyCurrentServerState = applyServerState;
				this.applyingGatewayVoiceStateEcho = true;
				try {
					LocalVoiceState.syncConnectionState(voiceState.connection_id, {
						selfMute: adoptedEchoSelfMute({
							echoed: voiceState.self_mute,
							forced: this.forcedSelfMuteConnectionId === voiceState.connection_id,
							held: ptmActive || pttActive || speakDenied || !applyServerState,
							fluxerVoice: isFluxerVoiceSwitchOn(),
						}),
						selfDeaf: applyServerState ? voiceState.self_deaf : undefined,
						selfVideo: applyServerState ? voiceState.self_video : undefined,
						selfStream: applyServerState ? voiceState.self_stream : undefined,
						viewerStreamKeys: adoptServerViewerKeys ? incomingViewerStreamKeys : undefined,
					});
				} finally {
					this.applyingGatewayVoiceStateEcho = false;
				}
				if (!serverKeepsViewerKeys) {
					FluxerVoiceGoLive.reset();
				}
				const localViewerStreamKeys = LocalVoiceState.getViewerStreamKeys();
				if (adoptServerViewerKeys) {
					replaceWatchedStreamKeys([...incomingViewerStreamKeys], {sync: false});
				} else if (
					serverKeepsViewerKeys &&
					!serverKeptViewerKeys &&
					!areOrderedStringArraysEqual(localViewerStreamKeys, incomingViewerStreamKeys)
				) {
					this.syncLocalVoiceStateWithServer({viewer_stream_keys: localViewerStreamKeys});
				}
			}
			this.applyEngineGatewayEcho(serverPayload ? this.toEngineGatewayVoiceState(voiceState, guildId) : null);
			if (voiceState.channel_id && voiceState.connection_id) {
				if (isCurrentConnection && this.pendingServerDisconnectConnectionId === voiceState.connection_id) {
					this.cancelPendingServerDisconnect();
				}
				if (this.followServerMove(guildId, voiceState)) return;
				const shouldRecoverConnectionExpectation =
					!voiceEngineV2AppConnectionHostAdapter.connected &&
					!voiceEngineV2AppConnectionHostAdapter.connecting &&
					voiceEngineV2AppConnectionHostAdapter.guildId === null &&
					voiceEngineV2AppConnectionHostAdapter.channelId === null;
				if (shouldRecoverConnectionExpectation) {
					const recoveredGuildId = guildId ?? voiceState.guild_id ?? null;
					voiceEngineV2AppConnectionHostAdapter.recoverConnectionExpectation(
						recoveredGuildId,
						voiceState.channel_id,
						null,
					);
					logger.debug('Recovered connection expectation from voice state update', {
						guildId: recoveredGuildId,
						channelId: voiceState.channel_id,
						connectionId: voiceState.connection_id,
					});
				}
				const nextServerMute = isVoiceServerMuteActive(
					voiceState,
					guildId ?? voiceState.guild_id,
					voiceState.channel_id,
				);
				const audioStateChanged =
					previousLocalAudioState &&
					(previousLocalAudioState.serverMute !== nextServerMute ||
						previousLocalAudioState.serverDeaf !== voiceState.deaf ||
						previousLocalAudioState.selfMute !== voiceState.self_mute ||
						previousLocalAudioState.selfDeaf !== voiceState.self_deaf);
				if (isCurrentConnection && audioStateChanged) {
					this.reconcileLocalAudioStateInBackground('voice state update');
				}
			}
			if (previousLocalMediaState) {
				const videoDisabled =
					shouldApplyCurrentServerState && previousLocalMediaState.selfVideo && voiceState.self_video === false;
				const streamDisabled =
					shouldApplyCurrentServerState && previousLocalMediaState.selfStream && voiceState.self_stream === false;
				if (videoDisabled) {
					logger.debug('Server disabled camera for local connection, unpublishing video track');
					void this.setCameraEnabled(false, {sendUpdate: false});
				}
				if (streamDisabled) {
					logger.debug('Server disabled screen share for local connection, unpublishing stream track');
					void this.setScreenShareEnabled(false, {sendUpdate: false});
				}
			}
			if (
				voiceState.channel_id === null &&
				voiceEngineV2AppConnectionHostAdapter.connected &&
				voiceState.connection_id &&
				isCurrentConnection
			) {
				this.scheduleDeferredServerDisconnect(voiceState.connection_id);
			}
		}
	}

	getCurrentUserVoiceState(guildId?: string | null): NormalizedVoiceState | null {
		return voiceEngineV2AppVoiceStateAdapter.getCurrentUserVoiceState(
			guildId,
			Users.getCurrentUser()?.id,
			voiceEngineV2AppConnectionHostAdapter.connectionId,
		);
	}

	getVoiceState(guildId: string | null, userId?: string): NormalizedVoiceState | null {
		const currentUserId = Users.getCurrentUser()?.id;
		const connectionId =
			!userId || userId === currentUserId ? voiceEngineV2AppConnectionHostAdapter.connectionId : null;
		return voiceEngineV2AppVoiceStateAdapter.getVoiceState(guildId, userId, currentUserId, connectionId);
	}

	getVoiceStateByConnectionId(connectionId: string): NormalizedVoiceState | null {
		return voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId);
	}

	isVoiceConnectionIgnored(connectionId: string | null | undefined): boolean {
		return voiceEngineV2AppVoiceStateAdapter.isConnectionIgnored(connectionId);
	}

	getAllVoiceStatesInChannel(guildId: string, channelId: string): Readonly<Record<string, NormalizedVoiceState>> {
		return voiceEngineV2AppVoiceStateAdapter.getAllVoiceStatesInChannel(guildId, channelId);
	}

	getAllVoiceStatesInGuild(
		guildId: string,
	): Readonly<Record<string, Readonly<Record<string, NormalizedVoiceState>>>> | undefined {
		return voiceEngineV2AppVoiceStateAdapter.getAllVoiceStatesInGuild(guildId);
	}

	getAllVoiceStates(): Readonly<
		Record<string, Readonly<Record<string, Readonly<Record<string, NormalizedVoiceState>>>>>
	> {
		return voiceEngineV2AppVoiceStateAdapter.getAllVoiceStates();
	}

	private toEngineGatewayVoiceState(source: VoiceState, guildId: string | null): VoiceEngineV2GatewayVoiceState {
		return {
			guildId: guildId ?? source.guild_id ?? null,
			channelId: source.channel_id,
			userId: source.user_id,
			sessionId: source.session_id ?? null,
			selfMute: source.self_mute,
			selfDeaf: source.self_deaf,
			selfVideo: source.self_video,
			selfStream: source.self_stream,
			suppress: source.suppress ?? false,
			requestToSpeakTimestamp: source.request_to_speak_timestamp ?? null,
			viewerStreamKeys:
				serverKeepsViewerStreamKeys(source) && source.fluxer_voice !== true
					? normalizeVoiceMediaGraphViewerStreamKeys(source.viewer_stream_keys)
					: null,
		};
	}

	private applyEngineGatewayEcho(voiceState: VoiceEngineV2GatewayVoiceState | null): void {
		this.voiceEngineV2Controller.dispatch({type: 'gateway.voiceStateUpdated', voiceState});
		if (voiceState) {
			this.voiceEngineV2Controller.reconcileGatewayVoiceState();
		}
	}

	reconcileLocalAudio(reason: string): void {
		this.reconcileLocalAudioStateInBackground(reason);
	}

	syncLocalVoiceStateWithServer(partial?: VoiceStateSyncPartial): void {
		const {guildId, channelId: roomChannelId, connectionId} = voiceEngineV2AppConnectionHostAdapter.connectionState;
		if (!roomChannelId || !connectionId) return;
		const movingTo = this.serverMoveUpdateHold.target(connectionId);
		const channelId = movingTo ?? roomChannelId;
		const leaving = channelId !== roomChannelId;
		if (leaving) this.clearViewerStreamKeys();
		const viewerStreamKeys = leaving ? [] : (partial?.viewer_stream_keys ?? LocalVoiceState.getViewerStreamKeys());
		const selfMute = resolveVoiceStateSelfMute({
			guildId,
			channelId,
			requestedSelfMute: partial?.self_mute,
			effectiveSelfMute: this.getSelfMuteForVoiceStatePayload(),
		});
		const payload: VoiceStateSyncPayload = {
			guild_id: guildId,
			channel_id: channelId,
			connection_id: connectionId,
			self_mute: selfMute,
			self_deaf: partial?.self_deaf ?? LocalVoiceState.getSelfDeaf(),
			self_video: partial?.self_video ?? LocalVoiceState.getSelfVideo(),
			self_stream: !leaving && (partial?.self_stream ?? LocalVoiceState.getSelfStream()),
			viewer_stream_keys: viewerStreamKeys,
		};
		this.forcedSelfMuteConnectionId = payload.self_mute && !LocalVoiceState.getSelfMute() ? connectionId : null;
		const fluxerVoice = isFluxerVoiceSwitchOn();
		const writesViewerStreamKeys = partial?.viewer_stream_keys !== undefined || leaving;
		this.voiceEngineV2Controller.setDesiredGatewayVoiceState({
			guildId,
			channelId,
			selfMute: payload.self_mute,
			selfDeaf: payload.self_deaf,
			selfVideo: payload.self_video,
			selfStream: payload.self_stream,
			...(fluxerVoice && writesViewerStreamKeys ? {viewerStreamKeys: payload.viewer_stream_keys} : {}),
		});
		if (!fluxerVoice && partial?.viewer_stream_keys !== undefined) {
			syncVoiceStateToServer(guildId, channelId, connectionId, {
				self_mute: payload.self_mute,
				viewer_stream_keys: payload.viewer_stream_keys,
			});
		}
		this.syncFluxerVoiceGoLive(guildId, channelId, connectionId, payload);
	}

	private syncFluxerVoiceGoLive(
		guildId: string | null,
		channelId: string,
		connectionId: string,
		payload: VoiceStateSyncPayload,
	): void {
		const own = voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId);
		if (own?.fluxer_voice !== true || !serverKeepsViewerStreamKeys(own)) return;
		const watchedOwnerIds = (payload.viewer_stream_keys ?? []).flatMap((streamKey) => {
			const parsed = parseStreamKey(streamKey);
			if (parsed === null) return [];
			const owner = voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(parsed.connectionId);
			return owner ? [owner.user_id] : [];
		});
		FluxerVoiceGoLive.sync({
			guildId,
			channelId,
			userId: own.user_id,
			selfStream: payload.self_stream,
			watchedOwnerIds,
			heldOwnerIds: this.watchHold.owners(normalizeStreamGuildId(guildId), channelId, Date.now()),
		});
	}

	private async reconcileLocalAudioState(reason: string): Promise<void> {
		const {channelId, connectionId} = voiceEngineV2AppConnectionHostAdapter.connectionState;
		if (!channelId || !connectionId) {
			logger.debug('Skipping local audio reconciliation without an active voice connection', {
				reason,
				channelId,
				connectionId,
			});
			return;
		}
		const serverVoiceState = voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId);
		const serverMute = isVoiceServerMuteActive(
			serverVoiceState,
			voiceEngineV2AppConnectionHostAdapter.guildId,
			channelId,
		);
		const serverDeaf = serverVoiceState?.deaf ?? false;
		await voiceEngineV2AppMediaExecutionAdapter.reconcileEffectiveAudioState(
			voiceEngineV2AppConnectionHostAdapter.room,
			{
				channelId,
				serverMute,
				serverDeaf,
			},
		);
		this.syncLocalVoiceStateWithServer();
	}

	getParticipantByUserIdAndConnectionId(
		userId: string,
		connectionId: string | null,
	): LivekitParticipantSnapshot | undefined {
		return this.voiceEngineV2Participants.getParticipantByUserIdAndConnectionId(userId, connectionId);
	}

	upsertParticipant(participant: Participant): void {
		this.voiceEngineV2Participants.upsertParticipant(participant);
	}

	runSpeakingUpdate(update: () => void): void {
		this.voiceEngineV2ProjectionStore.runSpeakingUpdate(update);
	}

	async setCameraEnabled(
		enabled: boolean,
		options?: {
			deviceId?: string;
			sendUpdate?: boolean;
		},
	): Promise<void> {
		const selectedOptions = enabled
			? {
					deviceId: options?.deviceId ?? VoiceSettings.getVideoDeviceId(),
					...(options?.sendUpdate === false ? {sendUpdate: false} : {}),
				}
			: options;
		const commandOptions = buildCameraCommandOptions(selectedOptions);
		try {
			await this.voiceEngineV2Host.runAndWait(
				() => {
					if (enabled) {
						this.voiceEngineV2Controller.publishCamera(commandOptions);
					} else {
						this.voiceEngineV2Controller.unpublishCamera(commandOptions);
					}
				},
				{description: enabled ? 'publish camera' : 'unpublish camera'},
			);
		} catch (error) {
			if (isCameraPermissionDeniedCommandFailure(error)) {
				logger.debug('Camera enable denied by permission; denial already surfaced to the user', {enabled});
				return;
			}
			throw error;
		}
	}

	async refreshMicrophonePublishSettingsForChannel(channelId: string): Promise<void> {
		assert.ok(channelId.length > 0, 'microphone publish settings refresh requires a channelId');
		if (channelId !== voiceEngineV2AppConnectionHostAdapter.channelId) return;
		await voiceEngineV2AppMediaExecutionAdapter.refreshMicrophonePublishSettings(
			voiceEngineV2AppConnectionHostAdapter.room,
			channelId,
		);
	}

	async setScreenShareEnabled(
		enabled: boolean,
		options?: ScreenShareCaptureOptions & {
			sendUpdate?: boolean;
			playSound?: boolean;
			restartIfEnabled?: boolean;
			preserveStreamAudioPreferences?: boolean;
			keepShareTracking?: boolean;
		},
		publishOptions?: TrackPublishOptions,
	): Promise<void> {
		await voiceEngineV2AppScreenShareExecutionAdapter.setScreenShareEnabled(
			this.room,
			enabled,
			options,
			publishOptions,
		);
	}

	async startDeviceScreenShare(
		options?: DeviceScreenShareCaptureOptions,
		publishOptions?: TrackPublishOptions,
	): Promise<void> {
		await voiceEngineV2AppScreenShareExecutionAdapter.startDeviceScreenShare(this.room, options, publishOptions);
	}

	async startNativeScreenShare(
		share: NativeScreenShareHandle,
		contentSource: ScreenShareContentSource,
		publishOptions?: TrackPublishOptions,
	): Promise<void> {
		await voiceEngineV2AppScreenShareExecutionAdapter.startNativeScreenShare(
			this.room,
			share,
			contentSource,
			publishOptions,
		);
	}

	async replaceActiveNativeScreenShare(
		share: NativeScreenShareHandle,
		contentSource: ScreenShareContentSource,
		publishOptions?: TrackPublishOptions,
	): Promise<boolean> {
		return voiceEngineV2AppScreenShareExecutionAdapter.replaceActiveNativeScreenShare(
			this.room,
			share,
			contentSource,
			publishOptions,
		);
	}

	private createScreenShareControllerGateway(): VoiceEngineV2AppScreenShareControllerGateway {
		const plannedScreenOperationIds = (commands: ReadonlyArray<VoiceEngineV2Command>): Array<number> => {
			const operationIds: Array<number> = [];
			for (const command of commands) {
				if (command.type === 'screen.publish') operationIds.push(command.operationId);
				if (command.type === 'screen.updateEncoding') operationIds.push(command.operationId);
				if (command.type === 'screen.unpublish') operationIds.push(command.operationId);
			}
			return operationIds;
		};
		return {
			isScreenCommandRoutable: () => this.voiceEngineV2Snapshot.connection.status === 'connected',
			hasScreenPublication: () => {
				const screen = this.voiceEngineV2Snapshot.screen;
				if (screen.published != null) return true;
				return screen.status === 'publishing' || screen.status === 'unpublishing';
			},
			hasScreenDesired: () => this.voiceEngineV2Snapshot.screen.desired != null,
			clearScreenDesired: () => {
				if (this.voiceEngineV2Snapshot.screen.desired == null) return;
				this.voiceEngineV2Controller.unpublishScreen();
			},
			executingScreenOperationId: () => this.voiceEngineV2Host.executingCommand('screen')?.operationId ?? null,
			isScreenOperationPending: (operationId) => this.voiceEngineV2Host.isOperationPending(operationId),
			publishScreen: (options, onPlanned) =>
				this.voiceEngineV2Host.runAndWait(
					() => {
						this.voiceEngineV2Controller.publishScreen(options);
					},
					{
						description: 'publish screen share',
						staleCompletion: 'resolve',
						onCommandsPlanned: (commands) => onPlanned(plannedScreenOperationIds(commands)),
					},
				),
			unpublishScreen: (onPlanned) =>
				this.voiceEngineV2Host.runAndWait(
					() => {
						this.voiceEngineV2Controller.unpublishScreen();
					},
					{
						description: 'unpublish screen share',
						staleCompletion: 'resolve',
						onCommandsPlanned: (commands) => onPlanned(plannedScreenOperationIds(commands)),
					},
				),
		};
	}

	async replaceActiveDisplayScreenShare(
		options?: ScreenShareCaptureOptions,
		publishOptions?: TrackPublishOptions,
		captureContext?: DisplayScreenShareCaptureContext,
	): Promise<boolean> {
		return voiceEngineV2AppScreenShareExecutionAdapter.replaceActiveDisplayScreenShare(
			this.room,
			options,
			publishOptions,
			captureContext,
		);
	}

	async replaceActiveDeviceScreenShare(
		options?: DeviceScreenShareCaptureOptions,
		publishOptions?: TrackPublishOptions,
	): Promise<boolean> {
		return voiceEngineV2AppScreenShareExecutionAdapter.replaceActiveDeviceScreenShare(
			this.room,
			options,
			publishOptions,
		);
	}

	async ensureLinuxScreenShareAudioPublication(
		linuxRule?: NonNullable<NativeAudioStartOptions['linuxRule']>,
	): Promise<boolean> {
		return voiceEngineV2AppScreenShareExecutionAdapter.ensureLinuxScreenShareAudioPublication(this.room, linuxRule);
	}

	async ensureWindowScreenShareAudioPublication(sourceId: string): Promise<boolean> {
		return voiceEngineV2AppScreenShareExecutionAdapter.ensureWindowScreenShareAudioPublication(this.room, sourceId);
	}

	getActiveNativeScreenShareAudio(): NativeShareAudioSlot | null {
		return voiceEngineV2AppScreenShareExecutionAdapter.getActiveNativeScreenShareAudio(this.room);
	}

	async releaseNativeScreenShareAudio(): Promise<boolean> {
		return voiceEngineV2AppScreenShareExecutionAdapter.releaseNativeScreenShareAudio(this.room);
	}

	async reconfigureScreenShareWindowsAudioEndpoints(endpoints: Array<string>): Promise<NativeAudioReconfigureResult> {
		return voiceEngineV2AppScreenShareExecutionAdapter.reconfigureScreenShareWindowsAudioEndpoints(
			this.room,
			endpoints,
		);
	}

	getScreenShareWindowsAudioEndpoints(): Array<string> | null {
		return voiceEngineV2AppScreenShareExecutionAdapter.getScreenShareWindowsAudioEndpoints(this.room);
	}

	getActiveScreenShareVideoDeviceId(): string {
		return voiceEngineV2AppScreenShareExecutionAdapter.getActiveScreenShareVideoDeviceId(this.room);
	}

	get isScreenShareCapturePaused(): boolean {
		return voiceEngineV2AppScreenShareExecutionAdapter.isScreenShareCapturePaused;
	}

	async ensureDeviceScreenShareMicPublication(audioDeviceId: string): Promise<boolean> {
		return voiceEngineV2AppScreenShareExecutionAdapter.ensureDeviceScreenShareMicPublication(this.room, audioDeviceId);
	}

	setScreenShareAudioMuted(muted: boolean): void {
		voiceEngineV2AppScreenShareExecutionAdapter.setScreenShareAudioMuted(this.room, muted);
	}

	async updateActiveScreenShareSettings(
		options?: ScreenShareCaptureOptions,
		publishOptions?: TrackPublishOptions,
	): Promise<boolean> {
		return voiceEngineV2AppScreenShareExecutionAdapter.updateActiveScreenShareSettings(
			this.room,
			options,
			publishOptions,
		);
	}

	applyLocalAudioPreferencesForUser(userId: string): void {
		voiceEngineV2AppMediaExecutionAdapter.applyLocalAudioPreferencesForUser(userId, this.room);
	}

	applyAllLocalAudioPreferences(): void {
		voiceEngineV2AppMediaExecutionAdapter.applyAllLocalAudioPreferences(this.room);
	}

	setLocalVideoDisabled(userId: string, disabled: boolean): void {
		voiceEngineV2AppMediaExecutionAdapter.setLocalVideoDisabled(userId, disabled, this.room);
	}

	setLiveKitLocalVideoDisabled(identity: string, disabled: boolean): void {
		voiceEngineV2AppMediaExecutionAdapter.setLiveKitLocalVideoDisabled(
			identity,
			disabled,
			this.room,
			this.connectionId,
		);
	}

	applyPushToTalkHold(held: boolean): Promise<void> {
		const applied = voiceEngineV2AppMediaExecutionAdapter.applyPushToTalkHold(held, this.room, () =>
			this.getCurrentUserVoiceState(),
		);
		this.syncVoiceEngineV2AudioControlsFromAppState();
		return applied;
	}

	applyPushToMuteHold(held: boolean): void {
		voiceEngineV2AppMediaExecutionAdapter.applyPushToMuteHold(held, this.room, () => this.getCurrentUserVoiceState());
		this.syncVoiceEngineV2AudioControlsFromAppState();
	}

	handlePushToTalkModeChange(): void {
		voiceEngineV2AppMediaExecutionAdapter.handlePushToTalkModeChange(this.room, () => this.getCurrentUserVoiceState());
		this.syncVoiceEngineV2AudioControlsFromAppState();
	}

	isMicrophoneFailureLatched(): boolean {
		return voiceEngineV2AppMediaExecutionAdapter.isMicrophoneFailureLatched();
	}

	async toggleCameraFromKeybind(): Promise<void> {
		if (!isFluxerVoiceSwitchOn()) {
			await this.setCameraEnabled(!LocalVoiceState.getSelfVideo(), {deviceId: VoiceSettings.getVideoDeviceId()});
			return;
		}
		const {guildId, channelId} = this;
		const cameraOn = LocalVoiceState.getSelfVideo();
		const voiceStates = channelId ? this.getAllVoiceStatesInChannel(guildId ?? ME, channelId) : {};
		const step = resolveCameraKeybindStep({
			connected: this.connected,
			cameraOn,
			canStream: canStreamInVoiceChannel(guildId, channelId, this.getCurrentUserVoiceState()),
			participantLimitReached:
				!isStageChannelId(channelId) &&
				isCameraParticipantLimitReached({voiceStates, cameraUserLimit: VOICE_CHANNEL_CAMERA_USER_LIMIT}),
			userCapBlocked: isChannelCameraUserCapBlocked({
				channelId,
				voiceStates,
				currentUserId: Users.getCurrentUser()?.id ?? null,
				isOwnCameraEnabled: cameraOn,
			}),
		});
		if (step === 'none') return;
		await this.setCameraEnabled(step === 'enable', {deviceId: VoiceSettings.getVideoDeviceId()});
	}

	private startTracking(roomOverride?: Room | null): void {
		const room = roomOverride ?? voiceEngineV2AppConnectionHostAdapter.room;
		if (!room) {
			logger.warn('No room available');
			return;
		}
		startVoiceMediaGraphTimerScheduler();
		this.statsHostAdapter.setRoom(room);
		this.statsHostAdapter.startLatencyTracking();
		this.statsHostAdapter.startStatsTracking();
		VoiceEngineV2AppSubscriptionAdapter.setRoom(room);
		reconcileWatchedStreamSubscriptions();
		VoiceEngineV2AppPermissionAdapter.initializeSubscriptions(room);
		this.outputDeviceSyncDisposer?.();
		this.outputDeviceSyncDisposer = bindOutputDeviceSync(room);
		this.cameraDeviceSyncDisposer?.();
		this.cameraDeviceSyncDisposer = bindCameraDeviceSync(room, () => this.refreshCameraCaptureFromSettings());
		this.audioPreferencesSyncDisposer?.();
		this.audioPreferencesSyncDisposer = this.bindAudioPreferencesSync(room);
		this.startAfkTracking();
		const channelId = voiceEngineV2AppConnectionHostAdapter.channelId;
		if (channelId) {
			voiceEngineV2AppDebugEventSinkHostAdapter.start({
				guildId: voiceEngineV2AppConnectionHostAdapter.guildId,
				channelId,
				connectionId: voiceEngineV2AppConnectionHostAdapter.connectionId,
				room,
			});
		}
		logger.debug('All tracking started');
	}

	private stopTracking(): void {
		voiceEngineV2AppDebugEventSinkHostAdapter.stop('tracking-stopped');
		this.statsHostAdapter.stopLatencyTracking();
		this.statsHostAdapter.stopStatsTracking();
		VoiceEngineV2AppRemoteSpeakingAdapter.clear();
		VoiceEngineV2AppSubscriptionAdapter.cleanup();
		VoiceEngineV2AppPermissionAdapter.reset();
		this.outputDeviceSyncDisposer?.();
		this.outputDeviceSyncDisposer = null;
		this.cameraDeviceSyncDisposer?.();
		this.cameraDeviceSyncDisposer = null;
		this.audioPreferencesSyncDisposer?.();
		this.audioPreferencesSyncDisposer = null;
		this.stopAfkTracking();
		logger.debug('All tracking stopped');
	}

	private abortVoiceConnection(): void {
		this.transitionFacadeState({type: 'screenShareReconnect.clear'});
		voiceEngineV2AppConnectionHostAdapter.abortConnection();
	}

	private bindAudioPreferencesSync(room: Room): () => void {
		return bindVoiceEngineV2AppAudioPreferencesSync(
			room,
			{
				requestMicrophoneRefresh: (targetRoom, request) =>
					voiceEngineV2AppMediaExecutionAdapter.requestMicrophoneRefresh(targetRoom, request),
				configureVoiceInput: (targetRoom) => voiceEngineV2AppMediaExecutionAdapter.configureVoiceInput(targetRoom),
				handleInputKeybindChange: (targetRoom) =>
					voiceEngineV2AppMediaExecutionAdapter.handlePushToTalkModeChange(targetRoom, () =>
						this.getCurrentUserVoiceState(),
					),
				applyAllLocalAudioPreferences: () => voiceEngineV2AppMediaExecutionAdapter.applyAllLocalAudioPreferences(room),
				handleMicrophoneAvailable: () => {
					voiceEngineV2AppMediaExecutionAdapter.resetMicrophoneFailureLatch();
					this.reconcileLocalAudioStateInBackground('microphone became available');
				},
			},
			logger,
		);
	}

	private startAfkTracking(): void {
		this.stopAfkTracking();
		this.syncVoiceAfkTimeout();
		this.afkIntervalId = setInterval(() => {
			this.syncVoiceAfkTimeout();
			if (
				!voiceEngineV2AppConnectionHostAdapter.connected ||
				!voiceEngineV2AppConnectionHostAdapter.guildId ||
				!voiceEngineV2AppConnectionHostAdapter.channelId
			)
				return;
			const guild = Guilds.getGuild(voiceEngineV2AppConnectionHostAdapter.guildId);
			const fluxerVoice = this.isInFluxerVoiceRoom();
			if (
				shouldMoveToAfkOnTick({
					hasRecentVoiceActivity: this.noteCurrentLocalVoiceActivity(),
					isStreaming: fluxerVoice && LocalVoiceState.getSelfStream(),
					isCameraOn: fluxerVoice && LocalVoiceState.getSelfVideo(),
					channelId: voiceEngineV2AppConnectionHostAdapter.channelId,
					afkChannelId: guild?.afkChannelId,
					afkTimeoutSeconds: guild?.afkTimeout,
					inactiveDurationMs: Idle.getInactiveDurationMs(),
				})
			) {
				void this.moveToAfkChannel();
			}
		}, AFK_CHECK_INTERVAL_MS);
	}

	private noteCurrentLocalVoiceActivity(): boolean {
		const livekitParticipant = voiceEngineV2AppConnectionHostAdapter.room?.localParticipant;
		if (noteLocalVoiceActivity(livekitParticipant)) return true;
		return noteLocalVoiceActivityFromSnapshot(this.voiceEngineV2Participants.getLocalParticipant());
	}

	private isInFluxerVoiceRoom(): boolean {
		const room = voiceEngineV2AppConnectionHostAdapter.room;
		return room != null && isFluxerVoiceRoom(room);
	}

	private syncVoiceAfkTimeout(): void {
		const {guildId, channelId, connected} = voiceEngineV2AppConnectionHostAdapter.connectionState;
		const guild = connected && guildId && this.isInFluxerVoiceRoom() ? Guilds.getGuild(guildId) : null;
		const timeoutSeconds = guild?.afkChannelId && guild.afkChannelId !== channelId ? guild.afkTimeout : null;
		Idle.setVoiceAfkTimeoutMs(timeoutSeconds != null && timeoutSeconds > 0 ? timeoutSeconds * 1000 : null);
	}

	private stopAfkTracking(): void {
		if (this.afkIntervalId !== null) {
			clearInterval(this.afkIntervalId);
			this.afkIntervalId = null;
		}
		Idle.setVoiceAfkTimeoutMs(null);
	}

	private playSpectatorSounds(oldStreamKeys: ReadonlyArray<string>, newStreamKeys: ReadonlyArray<string>): void {
		if (VoiceRegionTeleport.shouldSuppressRejoinSounds()) return;
		const {guildId, channelId, connectionId} = voiceEngineV2AppConnectionHostAdapter.connectionState;
		const userId = Users.currentUserId;
		if (!channelId || !connectionId || !userId) return;
		const sound = spectatorSound(oldStreamKeys, newStreamKeys, {
			guildId: normalizeStreamGuildId(guildId),
			channelId,
			userId,
			connectionId,
			watchedStreamKeys: LocalVoiceState.getViewerStreamKeys(),
			ownerOfConnection: (owner) =>
				voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(owner)?.user_id ?? null,
			streams: (stream) =>
				(stream.ownerId === userId && LocalVoiceState.getSelfStream()) ||
				Object.values(
					voiceEngineV2AppVoiceStateAdapter.getAllVoiceStatesInChannel(stream.guildId ?? ME, stream.channelId),
				).some(
					(state) =>
						state.user_id === stream.ownerId && state.connection_id !== connectionId && state.self_stream === true,
				),
		});
		if (sound === 'join') SoundCommands.playSound(SoundType.ViewerJoin);
		else if (sound === 'leave') SoundCommands.playSound(SoundType.ViewerLeave);
	}

	private replaceViewerStreamConnectionId(
		keys: ReadonlyArray<string>,
		guildId: string | null | undefined,
		channelId: string | null | undefined,
		previousConnectionId: string | null | undefined,
		nextConnectionId: string | null | undefined,
	): Array<string> {
		if (!channelId || !previousConnectionId || !nextConnectionId || previousConnectionId === nextConnectionId) {
			return [...keys];
		}
		const normalizedGuildId = normalizeStreamGuildId(guildId);
		const previousKey = getStreamKey(normalizedGuildId, channelId, previousConnectionId);
		const nextKey = getStreamKey(normalizedGuildId, channelId, nextConnectionId);
		let changed = false;
		const updated: Array<string> = [];
		for (const key of keys) {
			const migratedKey = key === previousKey ? nextKey : key;
			changed ||= migratedKey !== key;
			if (!updated.includes(migratedKey)) {
				updated.push(migratedKey);
			}
		}
		return changed ? updated : [...keys];
	}

	private migratePinnedScreenShareIdentity(
		userId: string,
		previousConnectionId: string | null | undefined,
		nextConnectionId: string | null | undefined,
	): void {
		if (!previousConnectionId || !nextConnectionId || previousConnectionId === nextConnectionId) return;
		if (VoiceCallLayout.pinnedParticipantSource !== VoiceTrackSource.ScreenShare) return;
		if (VoiceCallLayout.pinnedParticipantIdentity !== buildVoiceParticipantIdentity(userId, previousConnectionId))
			return;
		VoiceCallLayout.setPinnedParticipant(
			buildVoiceParticipantIdentity(userId, nextConnectionId),
			VoiceTrackSource.ScreenShare,
		);
	}

	private migrateWatchedRemoteStreamConnection(guildId: string | null, voiceState: VoiceState): Array<string> | null {
		const channelId = voiceState.channel_id;
		const nextConnectionId = voiceState.connection_id;
		if (!channelId || !nextConnectionId) return null;
		if (!voiceState.self_stream && !isFluxerVoiceSwitchOn()) return null;
		const normalizedGuildId = normalizeStreamGuildId(guildId ?? voiceState.guild_id);
		const previousStates = voiceEngineV2AppVoiceStateAdapter.getAllVoiceStatesInChannel(
			normalizedGuildId ?? ME,
			channelId,
		);
		const currentKeys = LocalVoiceState.getViewerStreamKeys();
		let updatedKeys: Array<string> = [...currentKeys];
		let migrated = false;
		for (const previousConnectionKey in previousStates) {
			const previousState = previousStates[previousConnectionKey];
			if (!previousState) continue;
			const previousConnectionId = previousState.connection_id;
			if (!previousConnectionId || !takesOverStream(previousState, voiceState)) {
				continue;
			}
			const nextKeys = this.replaceViewerStreamConnectionId(
				updatedKeys,
				normalizedGuildId,
				channelId,
				previousConnectionId,
				nextConnectionId,
			);
			if (!areOrderedStringArraysEqual(nextKeys, updatedKeys)) {
				this.migratePinnedScreenShareIdentity(voiceState.user_id, previousConnectionId, nextConnectionId);
				updatedKeys = nextKeys;
				migrated = true;
			}
		}
		const result = replaceWatchedStreamKeys(updatedKeys, {sync: false});
		if (!result.changed) return null;
		if (migrated) {
			logger.debug('Migrated watched stream connection id', {
				userId: voiceState.user_id,
				channelId,
				nextConnectionId,
			});
		}
		return result.keys;
	}

	disconnectRemoteDevice(guildId: string, connectionId: string): void {
		if (connectionId === voiceEngineV2AppConnectionHostAdapter.connectionId) {
			void this.disconnectFromVoiceChannel('user');
			return;
		}
		this.discardVoiceConnection(connectionId);
		sendVoiceStateDisconnect(guildId, connectionId);
	}

	async moveToAfkChannel(): Promise<void> {
		const {guildId, channelId, connected} = voiceEngineV2AppConnectionHostAdapter.connectionState;
		if (!connected || !guildId || !channelId) return;
		const guild = Guilds.getGuild(guildId);
		if (!guild?.afkChannelId || channelId === guild.afkChannelId) return;
		await this.connectToVoiceChannel(guildId, guild.afkChannelId);
	}

	getLastConnectedChannel(): {
		guildId: string;
		channelId: string;
	} | null {
		return voiceEngineV2AppConnectionHostAdapter.lastConnectedChannel;
	}

	getShouldReconnect(): boolean {
		if (this.fluxerVoiceRejoins.current !== null || this.pendingFluxerVoiceRejoin !== null) return false;
		return voiceEngineV2AppConnectionHostAdapter.shouldAutoReconnect;
	}

	getReconnectDelay(): number {
		return voiceEngineV2AppConnectionHostAdapter.reconnectDelay;
	}

	markReconnectionAttempted(): void {
		voiceEngineV2AppConnectionHostAdapter.markReconnectionAttempted();
	}

	async handleLogout(): Promise<void> {
		this.terminalUnloadVoiceDisconnectSent = false;
		this.cancelPendingServerDisconnect();
		this.transitionFacadeState({type: 'cleanup.logoutStarted'});
		this.clearViewerStreamKeys();
		this.stopTracking();
		await this.stopActiveScreenShareForTeardown('disconnect');
		VoiceSessionRestore.clearSnapshot();
		voiceEngineV2AppConnectionHostAdapter.cleanup();
		voiceEngineV2AppVoiceStateAdapter.clearAllVoiceStates();
		this.voiceEngineV2Participants.clear();
		VoiceEngineV2AppPermissionAdapter.reset();
		this.resetLocalMediaAndScreenShareTracking();
		voiceEngineV2AppMediaStateAdapter.resetLocalMediaState('logout');
		try {
			await voiceStatsDB.clear();
		} catch (error) {
			logger.error('Failed to clear voice stats DB during logout', error);
			throw error;
		} finally {
			logger.debug('Cleanup complete');
			this.transitionFacadeState({type: 'cleanup.complete'});
		}
	}

	handleGatewayError(error: GatewayErrorData): void {
		const {guildId, channelId} = voiceEngineV2AppConnectionHostAdapter;
		const decision = selectMediaEngineGatewayErrorDecision(this.facadeSnapshot, {
			code: error.code,
			connecting: voiceEngineV2AppConnectionHostAdapter.connecting,
			connected: voiceEngineV2AppConnectionHostAdapter.connected,
			channelId,
			fluxerVoiceRefusal: fluxerVoiceRefusalOfLastJoin(error),
			reconnectRetryLeft: voiceEngineV2AppConnectionHostAdapter.reconnectRetryLeft,
			grantConnecting: voiceEngineV2AppConnectionHostAdapter.holdsConnectingGrant,
			fluxerVoice: isFluxerVoiceSwitchOn(),
		});
		if (decision.type === 'answeredJoin') {
			logger.info('Ignoring the refusal of an older voice join while the granted room connects', {
				code: error.code,
				channelId,
			});
			return;
		}
		if (this.retryFluxerVoiceRejoin(error.code)) return;
		if (decision.type === 'ignore') return;
		if (decision.type === 'retryReconnect') {
			logger.info('The voice reconnect was refused for now, retrying', {code: error.code, channelId});
			this.abortVoiceConnection();
			voiceEngineV2AppConnectionHostAdapter.continueReconnect();
			return;
		}
		logger.warn(`Voice-related gateway error: [${error.code}] ${error.message}`);
		if (decision.clearPendingSessionRestore) {
			this.transitionFacadeState({type: 'sessionRestore.clear'});
		}
		if (decision.unavailableChannelId) {
			this.clearUnavailableVoiceTarget(decision.unavailableChannelId, 'gateway-error');
			if (decision.showUnavailableToast) this.showVoiceChannelUnavailableErrorModal();
		}
		if (decision.clearViewerStreamKeys) {
			this.clearViewerStreamKeys();
		}
		if (decision.abortConnection) {
			logger.debug('Gateway voice error while connecting, failing in place', {code: error.code});
			if (decision.unavailableChannelId || !isFluxerVoiceSwitchOn()) {
				this.abortVoiceConnection();
			} else {
				void this.failInPlace('refused', this.currentFailedAttemptTarget());
			}
		}
		if (decision.disconnectReason) {
			void this.endVoiceCall(decision.disconnectReason, false);
		}
		if (decision.toast) {
			if (!this.i18n) {
				throw new Error('MediaEngineFacade: i18n not initialized');
			}
			if (decision.toast === 'unclaimed-account') {
				this.promptAccountForVoice(TierGatedActions.VOICE);
				return;
			}
			if (decision.toast === 'age-restricted') {
				if (channelId) showVoiceAgeRestrictedNotice(guildId, channelId);
				return;
			}
			const e2eeRequiredDescriptor = isFluxerVoiceSwitchOn()
				? VOICE_E2EE_REQUIRED_CALL_DESCRIPTOR
				: VOICE_E2EE_REQUIRED_DESCRIPTOR;
			const descriptors = {
				'timed-out': YOU_CAN_T_JOIN_WHILE_YOU_RE_ON_DESCRIPTOR,
				'connection-limit': VOICE_CONNECTION_LIMIT_REACHED_DESCRIPTOR,
				'e2ee-required': isInsecureBrowserContext() ? VOICE_E2EE_NEEDS_HTTPS_DESCRIPTOR : e2eeRequiredDescriptor,
				'stage-full': STAGE_FULL_DESCRIPTOR,
				'stage-client-unsupported': STAGE_CLIENT_UNSUPPORTED_DESCRIPTOR,
				'stage-unavailable': STAGE_UNAVAILABLE_DESCRIPTOR,
				'engine-unavailable': VOICE_ENGINE_UNAVAILABLE_DESCRIPTOR,
				'not-configured': VOICE_NOT_CONFIGURED_DESCRIPTOR,
			};
			const descriptor = descriptors[decision.toast];
			this.showVoiceErrorModal(descriptor, `voice.media-engine-facade.gateway-${decision.toast}-error-modal`);
		}
		if (decision.fluxerVoiceRefusal) {
			showFluxerVoiceRefusalModal(decision.fluxerVoiceRefusal);
		}
		if (decision.p2pRefusal) {
			this.handleP2pRefusal(decision.p2pRefusal, decision.abortConnection && channelId ? {guildId, channelId} : null);
		}
	}

	private handleP2pRefusal(
		refusal: MediaEngineFacadeP2pRefusal,
		target: {guildId: string | null; channelId: string} | null,
	): void {
		if (refusal === 'consent-required' && target && !VoiceP2pConsent.isAgreed(target.channelId)) {
			const retry = () => void this.connectToVoiceChannel(target.guildId, target.channelId);
			const intent = p2pConsentIntent(
				{
					inChannel: (stateGuildId, stateChannelId) => this.getAllVoiceStatesInChannel(stateGuildId, stateChannelId),
					connectionId: voiceEngineV2AppConnectionHostAdapter.connectionId,
				},
				target.guildId,
				target.channelId,
			);
			if (requestP2pConsent(target.channelId, intent, retry, () => {})) retry();
			return;
		}
		VoiceP2pConsent.clear();
		switch (refusal) {
			case 'consent-required':
				this.showVoiceErrorModal(
					VOICE_P2P_CONSENT_REQUIRED_DESCRIPTOR,
					'voice.media-engine-facade.gateway-p2p-consent-required-error-modal',
				);
				return;
			case 'unavailable':
				this.showVoiceErrorModal(
					VOICE_P2P_UNAVAILABLE_DESCRIPTOR,
					'voice.media-engine-facade.gateway-p2p-unavailable-error-modal',
				);
				return;
			case 'native-required':
				this.showVoiceErrorModal(
					VOICE_P2P_NATIVE_REQUIRED_DESCRIPTOR,
					'voice.media-engine-facade.gateway-p2p-native-required-error-modal',
				);
				return;
			case 'channel-full':
				showVoiceChannelFullModal();
				return;
		}
	}

	cleanup(): void {
		this.cancelGatewayRebind?.();
		this.cancelGatewayRebind = null;
		this.terminalUnloadVoiceDisconnectSent = false;
		this.cancelPendingServerDisconnect();
		this.transitionFacadeState({type: 'cleanup.cleanupStarted'});
		this.clearViewerStreamKeys();
		this.stopTracking();
		this.statsHostAdapter.cleanup();
		VoiceEngineV2AppSubscriptionAdapter.cleanup();
		VoiceEngineV2AppPermissionAdapter.reset();
		this.resetLocalMediaAndScreenShareTracking();
		voiceEngineV2AppConnectionHostAdapter.cleanup();
		voiceEngineV2AppVoiceStateAdapter.clearAllVoiceStates();
		this.voiceEngineV2Participants.clear();
		voiceEngineV2AppMediaStateAdapter.resetLocalMediaState('cleanup');
		this.transitionFacadeState({type: 'cleanup.complete'});
	}

	private async reapplyVideoQualityLimits(room: Room): Promise<void> {
		try {
			if (room.localParticipant.isCameraEnabled) {
				await voiceEngineV2AppMediaExecutionAdapter.updateCameraEncoding(
					getCameraCaptureDimensions(VoiceSettings.getCameraResolution()),
				);
			}
			if (!room.localParticipant.isScreenShareEnabled) return;
			await executeScreenShareOperation(() =>
				pushActiveStreamSettings(
					ActiveScreenShareSource.getShareContext() ?? 'display',
					resolveDisplayShareEnvironment(isDesktop(), NativePermission.isLinuxWaylandDesktop),
				),
			);
		} catch (error) {
			logger.warn('Failed to reapply video quality limits after conversion', {error});
		}
	}

	private async finishMeshConversion(meshRoom: Room, room: Room): Promise<void> {
		await this.restoreLocalMedia({
			reason: 'mesh conversion',
			room,
			restoreCamera: false,
			restoreStream: false,
			screenShareSnapshot: voiceEngineV2AppScreenShareExecutionAdapter.prepareScreenShareReconnect(meshRoom),
			toastWhenStreamNotRestored: true,
			sendUpdateWhenStreamNotRestored: true,
		});
		await this.reapplyVideoQualityLimits(room);
	}

	private async restoreLocalMediaState(roomOverride?: Room | null): Promise<void> {
		const room = roomOverride ?? voiceEngineV2AppConnectionHostAdapter.room;
		const participant = room?.localParticipant ?? null;
		if (!participant) return;
		const pendingScreenShareReconnect = this.pendingScreenShareReconnect;
		this.transitionFacadeState({type: 'screenShareReconnect.consume'});
		await this.restoreLocalMedia({
			reason: 'voice room connected',
			room,
			restoreCamera: LocalVoiceState.getSelfVideo() && !participant.isCameraEnabled,
			restoreStream: LocalVoiceState.getSelfStream() && !participant.isScreenShareEnabled,
			screenShareSnapshot: pendingScreenShareReconnect,
			toastWhenStreamNotRestored: false,
			sendUpdateWhenStreamNotRestored: false,
		});
	}

	private async restorePendingSessionMedia(): Promise<void> {
		const pendingRestore = this.pendingSessionRestore;
		this.transitionFacadeState({type: 'sessionRestore.consume'});
		if (!pendingRestore) {
			return;
		}
		await this.restoreLocalMedia({
			reason: 'startup voice restore',
			room: this.room,
			restoreCamera: pendingRestore.restoreVideo,
			restoreStream: pendingRestore.restoreStream,
			screenShareSnapshot: null,
			toastWhenStreamNotRestored: true,
			sendUpdateWhenStreamNotRestored: false,
		});
	}

	private clearViewerStreamKeys(): void {
		if (LocalVoiceState.getViewerStreamKeys().length === 0) {
			return;
		}
		replaceWatchedStreamKeys([], {sync: false});
	}
}

type FluxerVoiceRejoinScreen = FluxerVoiceHeldScreen<ScreenShareReconnectSnapshot>;

function isPinnedScreenShare(userId: string, connectionId: string): boolean {
	return (
		VoiceCallLayout.pinnedParticipantSource === VoiceTrackSource.ScreenShare &&
		VoiceCallLayout.pinnedParticipantIdentity === buildVoiceParticipantIdentity(userId, connectionId)
	);
}

function stopKeptScreenTracks(kept: ScreenShareReconnectSnapshot, held: ScreenShareReconnectSnapshot): void {
	if (kept.videoTrack !== held.videoTrack) kept.videoTrack.stop();
	if (kept.audioTrack !== undefined && kept.audioTrack !== held.audioTrack) kept.audioTrack.stop();
}

function holdRejoinScreen(room: Room): FluxerVoiceRejoinScreen | null {
	if (!LocalVoiceState.getSelfStream()) return null;
	return holdFluxerVoiceRejoinScreen(voiceEngineV2AppScreenShareExecutionAdapter.prepareScreenShareReconnect(room));
}

const instance = new MediaEngineFacade();
VoiceRuntime.registerEngine(instance);

export function useMediaEngineVersion(enabled = true): number {
	return useStoreVersion(instance, enabled);
}

export function useVoiceEngineV2Model(): VoiceEngineV2Model {
	useMediaEngineVersion();
	return instance.voiceEngineV2Model;
}

(
	window as typeof window & {
		_mediaEngineFacade?: MediaEngineFacade;
	}
)._mediaEngineFacade = instance;

export default instance;

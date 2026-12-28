// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import Users from '@app/features/user/state/Users';
import {isTrackReference, type TrackReferenceOrPlaceholder} from '@app/features/voice/call/CallHooks';
import type {Participant, Track} from '@app/features/voice/call/CallModel';
import * as VoiceCallLayoutCommands from '@app/features/voice/commands/VoiceCallLayoutCommands';
import {getStreamKey} from '@app/features/voice/components/StreamKeys';
import {selectStreamTileConnectionIds} from '@app/features/voice/components/StreamTileConnections';
import {
	buildVoiceStageGridEntries,
	hiddenVoiceStageKeysFromConsolidation,
} from '@app/features/voice/components/stage/VoiceStageGridEntries';
import {usePinnedTrackRef} from '@app/features/voice/components/usePinnedTrackRef';
import {
	selectVisibleScreenShareTracks,
	selectWatchedStreamUserIds,
} from '@app/features/voice/components/VisibleScreenShareTracks';
import {
	dedupeScreenShareTracks,
	splitVoiceCallRenderableTracks,
} from '@app/features/voice/components/VoiceCallTrackPartition';
import {useVoiceCallRoomTrackRefs} from '@app/features/voice/components/VoiceCallTrackRefs';
import {
	createVoiceGridSpeakerLedger,
	orderVoiceGridTracksBySpeaker,
	resetVoiceGridSpeakerLedger,
} from '@app/features/voice/components/VoiceGridSpeakerOrder';
import {
	consolidateVoiceGridTracks,
	type VoiceGridEntry,
} from '@app/features/voice/components/VoiceParticipantConsolidation';
import {
	countKnownVoiceParticipants,
	isKnownVoiceParticipantIdentity,
	isKnownVoiceTrackRef,
} from '@app/features/voice/components/VoiceParticipantRenderUtils';
import {
	compareVoiceTrackReferencesWithSnapshot,
	createVoiceParticipantSortSnapshot,
	syncVoiceParticipantSortSnapshot,
} from '@app/features/voice/components/VoiceParticipantSortUtils';
import {streamStillListed} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceStreamOwners';
import MediaEngine, {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import ScreenSharePublicationMigration from '@app/features/voice/engine/ScreenSharePublicationMigration';
import {selectVoiceMediaGraphViewerStreamKeys} from '@app/features/voice/engine/VoiceMediaGraph';
import {voiceMediaGraphStore} from '@app/features/voice/engine/VoiceMediaGraphStore';
import {useVoiceSpeakingVersion} from '@app/features/voice/engine/VoiceSpeakingStore';
import type {VoiceStageEntry} from '@app/features/voice/engine/VoiceStageModel';
import {pruneInactiveWatchedStreamsForChannel} from '@app/features/voice/engine/VoiceStreamWatchState';
import {asVoiceTrackSource, VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import type {VoiceStageMode} from '@app/features/voice/presentation/VoiceStagePhase';
import CallMediaPrefs from '@app/features/voice/state/CallMediaPrefs';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import GoLiveStreams, {useGoLiveStreamsVersion} from '@app/features/voice/state/GoLiveStreams';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import ParticipantVolume from '@app/features/voice/state/ParticipantVolume';
import VoiceCallLayout from '@app/features/voice/state/VoiceCallLayout';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {isStageSpeakerState} from '@app/features/voice/utils/StageUtils';
import {
	buildVoiceParticipantIdentity,
	parseVoiceParticipantIdentity,
} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {useCallback, useEffect, useMemo, useRef} from 'react';

interface UseVoiceCallTracksAndLayoutArgs {
	channel: Channel;
	expandedUserIds: ReadonlySet<string>;
	stage?: {readonly entries: ReadonlyArray<VoiceStageEntry>; readonly mode: VoiceStageMode} | null;
}

const SCREEN_SHARE_SOURCE = VoiceTrackSource.ScreenShare as Track.Source;

const NO_CONNECTION_VOICE_STATES: typeof MediaEngine.connectionVoiceStates = {};
const NO_PARTICIPANT_SNAPSHOTS: typeof MediaEngine.participants = {};

export function useVoiceCallTracksAndLayout({channel, expandedUserIds, stage = null}: UseVoiceCallTracksAndLayoutArgs) {
	const tracksEnabled = stage?.mode !== 'lobby';
	useMediaEngineVersion(tracksEnabled);
	const {layoutMode, pinnedParticipantIdentity, pinnedParticipantSource} = VoiceCallLayout;
	const prioritizeSpeakingParticipants = VoiceSettings.prioritizeSpeakingParticipants;
	const followsActiveSpeaker =
		pinnedParticipantIdentity === null && (layoutMode === 'focus' || MobileLayout.isMobileLayout());
	useVoiceSpeakingVersion(tracksEnabled && (prioritizeSpeakingParticipants || followsActiveSpeaker));
	const trackSortSnapshotRef = useRef(createVoiceParticipantSortSnapshot());
	const speakerLedgerRef = useRef(createVoiceGridSpeakerLedger());
	const compareTracks = useCallback(
		(left: TrackReferenceOrPlaceholder, right: TrackReferenceOrPlaceholder) =>
			compareVoiceTrackReferencesWithSnapshot(
				left,
				right,
				trackSortSnapshotRef.current,
				channel.guildId ?? null,
				channel.id,
			),
		[channel.guildId, channel.id],
	);
	const liveKitTrackRefs = useVoiceCallRoomTrackRefs(tracksEnabled);
	const connectionVoiceStates = tracksEnabled ? MediaEngine.connectionVoiceStates : NO_CONNECTION_VOICE_STATES;
	const goLiveStreamsVersion = useGoLiveStreamsVersion();
	const participantSnapshots = tracksEnabled ? MediaEngine.participants : NO_PARTICIPANT_SNAPSHOTS;
	const isStage = channel.isStage();
	const {tracks, participants} = useMemo(() => {
		if (!isStage) return liveKitTrackRefs;
		const isOnStage = (participant: Participant) => {
			const {connectionId} = parseVoiceParticipantIdentity(participant.identity);
			return isStageSpeakerState(connectionId ? connectionVoiceStates[connectionId] : null);
		};
		return {
			tracks: liveKitTrackRefs.tracks.filter((trackRef) => isOnStage(trackRef.participant)),
			participants: liveKitTrackRefs.participants.filter(isOnStage),
		};
	}, [isStage, liveKitTrackRefs, connectionVoiceStates]);
	const userCacheSize = Users.usersList.length;
	const participantCount = useMemo(() => countKnownVoiceParticipants(participants), [participants, userCacheSize]);
	const renderableTracks = useMemo(() => tracks.filter(isKnownVoiceTrackRef), [tracks, userCacheSize]);
	const viewerStreamKeys = selectVoiceMediaGraphViewerStreamKeys(voiceMediaGraphStore.graph);
	const screenSharePublicationMigrationVersion = ScreenSharePublicationMigration.version;
	const localConnectionId = MediaEngine.connectionId;
	const localSelfStream = LocalVoiceState.getSelfStream();
	const {screenShareTracks, cameraTracksAll} = useMemo(() => {
		const split = splitVoiceCallRenderableTracks(renderableTracks);
		const activeScreenShareTracks = split.screenShareTracks.filter((tr) => {
			const connectionId = parseVoiceParticipantIdentity(tr.participant.identity).connectionId;
			if (!connectionId) return true;
			if (connectionId === localConnectionId) return localSelfStream;
			const voiceState = connectionVoiceStates[connectionId];
			return Boolean(voiceState?.self_stream && voiceState.channel_id === channel.id);
		});
		return {screenShareTracks: activeScreenShareTracks, cameraTracksAll: split.cameraTracksAll};
	}, [
		renderableTracks,
		screenSharePublicationMigrationVersion,
		connectionVoiceStates,
		localConnectionId,
		localSelfStream,
		channel.id,
	]);
	const activeScreenShareState = useMemo(() => {
		const connectionIds = new Set<string>();
		const participantIdentities = new Set<string>();
		for (const tr of screenShareTracks) {
			participantIdentities.add(tr.participant.identity);
			const parsedIdentity = parseVoiceParticipantIdentity(tr.participant.identity);
			if (parsedIdentity.connectionId) {
				connectionIds.add(parsedIdentity.connectionId);
			}
		}
		return {connectionIds, participantIdentities};
	}, [screenShareTracks]);
	const activeScreenShareConnectionIds = activeScreenShareState.connectionIds;
	const activeScreenShareParticipantIdentities = activeScreenShareState.participantIdentities;
	const participantsByIdentity = useMemo(() => {
		const map = new Map<string, TrackReferenceOrPlaceholder['participant']>();
		for (const participant of participants) {
			map.set(participant.identity, participant);
		}
		return map;
	}, [participants]);
	const virtualScreenShareTracks = useMemo<Array<TrackReferenceOrPlaceholder>>(() => {
		const virtualTracks: Array<TrackReferenceOrPlaceholder> = [];
		for (const connectionId of selectStreamTileConnectionIds(viewerStreamKeys, connectionVoiceStates, channel)) {
			const voiceState = connectionVoiceStates[connectionId];
			if (!voiceState?.user_id) continue;
			if (voiceState.channel_id !== channel.id) continue;
			const isLocalStream = connectionId === localConnectionId;
			const isStreamActive =
				activeScreenShareConnectionIds.has(connectionId) || (isLocalStream ? localSelfStream : voiceState.self_stream);
			if (!isStreamActive) continue;
			const identity = buildVoiceParticipantIdentity(voiceState.user_id, connectionId);
			if (!isKnownVoiceParticipantIdentity(identity)) continue;
			if (activeScreenShareParticipantIdentities.has(identity)) continue;
			const participant = participantsByIdentity.get(identity);
			if (!participant) continue;
			virtualTracks.push({participant, source: SCREEN_SHARE_SOURCE});
		}
		return virtualTracks;
	}, [
		activeScreenShareConnectionIds,
		activeScreenShareParticipantIdentities,
		channel.id,
		channel.guildId,
		connectionVoiceStates,
		localConnectionId,
		localSelfStream,
		participantsByIdentity,
		userCacheSize,
		viewerStreamKeys,
	]);
	const screenShareTracksWithVirtual = useMemo(
		() =>
			dedupeScreenShareTracks(
				virtualScreenShareTracks.length > 0 ? [...screenShareTracks, ...virtualScreenShareTracks] : screenShareTracks,
			),
		[screenShareTracks, virtualScreenShareTracks, screenSharePublicationMigrationVersion],
	);
	const trackSnapshotMembers = useMemo(
		() =>
			[...cameraTracksAll, ...screenShareTracksWithVirtual].map((trackRef) => {
				const identity = parseVoiceParticipantIdentity(trackRef.participant.identity);
				return {
					participantKey: `${identity.userId}:${identity.connectionId}`,
					userId: identity.userId,
				};
			}),
		[cameraTracksAll, screenShareTracksWithVirtual],
	);
	syncVoiceParticipantSortSnapshot(
		trackSortSnapshotRef.current,
		trackSnapshotMembers,
		channel.guildId ?? null,
		channel.id,
	);
	const videoCameraTracks = useMemo(
		() =>
			cameraTracksAll.filter((tr) => {
				if (!isTrackReference(tr)) return false;
				if (!tr.publication) return false;
				return !tr.publication.isMuted;
			}),
		[cameraTracksAll],
	);
	const mediaCameraTracks = isStage ? videoCameraTracks : cameraTracksAll;
	const sortedCameraTracksAll = useMemo(
		() => [...mediaCameraTracks].sort(compareTracks),
		[mediaCameraTracks, compareTracks],
	);
	const filteredCameraTracks = VoiceSettings.showNonVideoParticipants && !isStage ? cameraTracksAll : videoCameraTracks;
	const sortedFilteredCameraTracks = useMemo(
		() => [...filteredCameraTracks].sort(compareTracks),
		[filteredCameraTracks, compareTracks],
	);
	const showScreenSharePreviews = VoiceSettings.showScreenSharePreviews;
	const showMyOwnScreenShare = VoiceSettings.showMyOwnScreenShare;
	const hiddenStreamTileUserIdsKey = CallMediaPrefs.hiddenStreamTileUserIds().join('\n');
	const visibleScreenShareTracks = useMemo(
		() =>
			selectVisibleScreenShareTracks(screenShareTracksWithVirtual, {
				showScreenSharePreviews,
				showMyOwnScreenShare,
				localConnectionId,
				watchedStreamKeys: viewerStreamKeys,
				streamKeyFor: (connectionId) => getStreamKey(channel.guildId ?? null, channel.id, connectionId),
				hiddenStreamTileUserIds: new Set(
					hiddenStreamTileUserIdsKey === '' ? [] : hiddenStreamTileUserIdsKey.split('\n'),
				),
			}),
		[
			screenShareTracksWithVirtual,
			showScreenSharePreviews,
			showMyOwnScreenShare,
			localConnectionId,
			viewerStreamKeys,
			channel.guildId,
			channel.id,
			hiddenStreamTileUserIdsKey,
		],
	);
	useEffect(() => {
		if (isFluxerVoiceSwitchOn()) return;
		const callId = MediaEngine.connectionId ?? '';
		const currentUserId = Users.currentUser?.id;
		if (!callId || !currentUserId) return;
		for (const tr of cameraTracksAll) {
			if (!isTrackReference(tr)) continue;
			if (asVoiceTrackSource(tr.source) !== VoiceTrackSource.Camera) continue;
			const identity = tr.participant.identity || '';
			if (!identity.startsWith(`user_${currentUserId}_`)) continue;
			const {connectionId} = parseVoiceParticipantIdentity(identity);
			if (connectionId !== localConnectionId) continue;
			const isPublishing = Boolean(tr.publication && !tr.publication.isMuted);
			const disabled = !VoiceSettings.showMyOwnCamera && isPublishing;
			CallMediaPrefs.setLiveKitVideoDisabled(callId, identity, disabled);
		}
	}, [cameraTracksAll, VoiceSettings.showMyOwnCamera, localConnectionId]);
	useEffect(() => {
		if (!tracksEnabled || hiddenStreamTileUserIdsKey === '') return;
		CallMediaPrefs.retainHiddenStreamTiles(
			selectWatchedStreamUserIds({
				watchedStreamKeys: viewerStreamKeys,
				voiceStatesByConnectionId: connectionVoiceStates,
				streamKeyFor: (connectionId) => getStreamKey(channel.guildId ?? null, channel.id, connectionId),
			}),
		);
	}, [tracksEnabled, hiddenStreamTileUserIdsKey, viewerStreamKeys, connectionVoiceStates, channel.guildId, channel.id]);
	const sortedScreenShareTracksWithVirtual = useMemo(
		() => [...visibleScreenShareTracks].sort(compareTracks),
		[visibleScreenShareTracks, compareTracks],
	);
	const hasScreenShare = sortedScreenShareTracksWithVirtual.length > 0;
	const localMutes = ParticipantVolume.localMutes;
	const gridTracks = useMemo(() => {
		const ledger = speakerLedgerRef.current;
		const trackRefs = hasScreenShare
			? [...sortedScreenShareTracksWithVirtual, ...sortedFilteredCameraTracks]
			: sortedFilteredCameraTracks;
		if (!prioritizeSpeakingParticipants) {
			resetVoiceGridSpeakerLedger(ledger);
			return trackRefs;
		}
		return orderVoiceGridTracksBySpeaker(ledger, trackRefs, {
			nowMs: Date.now(),
			participantSnapshots,
			connectionVoiceStates,
			localMutes,
			compareTracks,
		});
	}, [
		compareTracks,
		connectionVoiceStates,
		hasScreenShare,
		localMutes,
		participantSnapshots,
		prioritizeSpeakingParticipants,
		sortedFilteredCameraTracks,
		sortedScreenShareTracksWithVirtual,
	]);
	useEffect(() => {
		if (!tracksEnabled) return;
		pruneInactiveWatchedStreamsForChannel({
			guildId: channel.guildId,
			channelId: channel.id,
			isStreamActive: (connectionId) => {
				if (activeScreenShareConnectionIds.has(connectionId)) return true;
				if (connectionId === localConnectionId) return localSelfStream;
				const voiceState = connectionVoiceStates[connectionId];
				if (voiceState?.channel_id !== channel.id) return false;
				return (
					voiceState.self_stream ||
					streamStillListed(GoLiveStreams.all(), channel.guildId ?? null, channel.id, voiceState.user_id)
				);
			},
		});
	}, [
		activeScreenShareConnectionIds,
		channel.guildId,
		channel.id,
		connectionVoiceStates,
		goLiveStreamsVersion,
		localConnectionId,
		localSelfStream,
		tracksEnabled,
		viewerStreamKeys,
	]);
	useEffect(() => {
		if (!tracksEnabled || showMyOwnScreenShare || !localConnectionId || !pinnedParticipantIdentity) return;
		if (pinnedParticipantSource !== VoiceTrackSource.ScreenShare) return;
		if (parseVoiceParticipantIdentity(pinnedParticipantIdentity).connectionId !== localConnectionId) return;
		VoiceCallLayoutCommands.setPinnedParticipant(null);
	}, [tracksEnabled, showMyOwnScreenShare, localConnectionId, pinnedParticipantIdentity, pinnedParticipantSource]);
	useEffect(() => {
		if (!pinnedParticipantIdentity) return;
		if (cameraTracksAll.length === 0) return;
		if (cameraTracksAll.some((tr) => tr.participant.identity === pinnedParticipantIdentity)) return;
		const {connectionId} = parseVoiceParticipantIdentity(pinnedParticipantIdentity);
		if (connectionVoiceStates[connectionId]?.channel_id === channel.id) return;
		VoiceCallLayoutCommands.setPinnedParticipant(null);
	}, [cameraTracksAll, channel.id, connectionVoiceStates, pinnedParticipantIdentity]);
	const {
		mainTrack: focusMainTrack,
		carouselTracks,
		pipTrack,
	} = usePinnedTrackRef({
		layoutMode,
		pinnedParticipantIdentity,
		pinnedParticipantSource,
		filteredCameraTracks: sortedFilteredCameraTracks,
		cameraTracksAll: sortedCameraTracksAll,
		screenShareTracks: sortedScreenShareTracksWithVirtual,
		compareTracks,
		participantSnapshots,
	});
	const trackGridEntries = useMemo(
		() => consolidateVoiceGridTracks({tracks: gridTracks, expandedUserIds}),
		[gridTracks, expandedUserIds],
	);
	const currentUserId = Users.currentUserId;
	const showNonVideoParticipants = VoiceSettings.showNonVideoParticipants;
	const stageEntries = stage?.entries ?? null;
	const stageMode = stage?.mode ?? null;
	const gridEntries = useMemo<Array<VoiceGridEntry>>(() => {
		if (stageEntries === null || stageMode === null) return trackGridEntries;
		const cameraIdentities = gridTracks
			.filter((trackRef) => asVoiceTrackSource(trackRef.source) !== VoiceTrackSource.ScreenShare)
			.map((trackRef) => trackRef.participant.identity);
		const cameraEntries = trackGridEntries.filter(
			(entry) => asVoiceTrackSource(entry.trackRef.source) !== VoiceTrackSource.ScreenShare,
		);
		return buildVoiceStageGridEntries({
			mode: stageMode,
			stageEntries,
			trackEntries: trackGridEntries,
			hiddenStageKeys: hiddenVoiceStageKeysFromConsolidation(
				cameraIdentities,
				cameraEntries,
				currentUserId,
				localConnectionId,
			),
			currentUserId,
			localConnectionId,
			showNonVideoParticipants,
			speakerOrder: prioritizeSpeakingParticipants,
		});
	}, [
		currentUserId,
		gridTracks,
		localConnectionId,
		prioritizeSpeakingParticipants,
		showNonVideoParticipants,
		stageEntries,
		stageMode,
		trackGridEntries,
	]);
	return {
		tracks: renderableTracks,
		screenShareTracks: sortedScreenShareTracksWithVirtual,
		cameraTracksAll: sortedCameraTracksAll,
		filteredCameraTracks: sortedFilteredCameraTracks,
		hasScreenShare,
		gridEntries,
		participantCount,
		layoutMode,
		pinnedParticipantIdentity,
		pinnedParticipantSource,
		focusMainTrack,
		carouselTracks,
		pipTrack,
		channel,
	};
}

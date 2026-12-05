// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceBadgeActivity} from '@app/features/app/components/layout/sidebar_nav/VoiceBadge';
import Channels from '@app/features/channel/state/Channels';
import Permission from '@app/features/permissions/state/Permission';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import {
	createVoiceParticipantSortSnapshot,
	sortVoiceParticipantItemsWithSnapshot,
} from '@app/features/voice/components/VoiceParticipantSortUtils';
import type {NormalizedVoiceState} from '@app/features/voice/engine/VoiceGatewayStateMachine';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import StageChannels from '@app/features/voice/state/StageChannels';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {useRef} from 'react';

export const SidebarVoiceSummaryScope = Object.freeze({
	GUILD: 'guild',
	CHANNEL: 'channel',
} as const);

export type SidebarVoiceSummaryScope = (typeof SidebarVoiceSummaryScope)[keyof typeof SidebarVoiceSummaryScope];

type SidebarVoiceStatesByChannel = Readonly<Record<string, Readonly<Record<string, NormalizedVoiceState>>>>;
type SidebarVoiceStatesByConnection = Readonly<Record<string, NormalizedVoiceState>>;

interface GuildSidebarVoiceSummaryInput {
	readonly scope: typeof SidebarVoiceSummaryScope.GUILD;
	readonly voiceStates: SidebarVoiceStatesByChannel | undefined;
	readonly guildId: string;
}

interface ChannelSidebarVoiceSummaryInput {
	readonly scope: typeof SidebarVoiceSummaryScope.CHANNEL;
	readonly voiceStates: SidebarVoiceStatesByConnection | undefined;
	readonly channelId: string;
}

type SidebarVoiceSummaryInput = GuildSidebarVoiceSummaryInput | ChannelSidebarVoiceSummaryInput;

export interface SidebarVoiceRow {
	readonly key: 'voice' | 'stage' | 'screenshare';
	readonly users: ReadonlyArray<User>;
}

export interface SidebarStageLine {
	readonly channelId: string;
	readonly title: string;
	readonly speakers: ReadonlyArray<User>;
	readonly listenerCount: number;
}

export interface SidebarVoiceSummary {
	readonly voiceRows: ReadonlyArray<SidebarVoiceRow>;
	readonly stageLines: ReadonlyArray<SidebarStageLine>;
	readonly hasVoiceActivity: boolean;
	readonly badgeActivity: VoiceBadgeActivity | null;
}

const EMPTY_SIDEBAR_VOICE_ROWS: ReadonlyArray<SidebarVoiceRow> = Object.freeze([]);
const EMPTY_SIDEBAR_STAGE_LINES: ReadonlyArray<SidebarStageLine> = Object.freeze([]);
const EMPTY_SIDEBAR_VOICE_SUMMARY: SidebarVoiceSummary = Object.freeze({
	voiceRows: EMPTY_SIDEBAR_VOICE_ROWS,
	stageLines: EMPTY_SIDEBAR_STAGE_LINES,
	hasVoiceActivity: false,
	badgeActivity: null,
});

function getUserId(user: User): string {
	return user.id;
}

interface VisibleLiveStage {
	readonly channelId: string;
	readonly title: string;
	readonly position: number;
}

function isChannelVisible(channelId: string): boolean {
	const channel = Channels.getChannel(channelId);
	return channel != null && Permission.can(Permissions.VIEW_CHANNEL, channel);
}

function resolveVisibleLiveStages(guildId: string): Array<VisibleLiveStage> {
	const stages: Array<VisibleLiveStage> = [];
	for (const instance of StageChannels.getLiveInstances(guildId)) {
		const channel = Channels.getChannel(instance.channelId);
		if (!channel?.isStage() || !isChannelVisible(channel.id)) continue;
		stages.push({
			channelId: channel.id,
			title: instance.topic.trim() || (channel.name ?? ''),
			position: channel.position ?? 0,
		});
	}
	stages.sort((left, right) => left.position - right.position);
	return stages;
}

function hasAnySidebarVoiceState(input: SidebarVoiceSummaryInput): boolean {
	const voiceStates = input.voiceStates;
	if (voiceStates == null) return false;
	for (const key in voiceStates) {
		if (voiceStates[key] != null) return true;
	}
	return false;
}

function resolveVoiceBadgeActivity(
	hasVoiceActivity: boolean,
	hasScreenshare: boolean,
	hasVideo: boolean,
	onlyStages: boolean,
	liveStage: boolean,
): VoiceBadgeActivity | null {
	if (liveStage) {
		return 'stage';
	}
	if (!hasVoiceActivity) {
		return null;
	}
	if (hasScreenshare) {
		return 'screenshare';
	}
	if (hasVideo) {
		return 'video';
	}
	return onlyStages ? 'stage' : 'voice';
}

function isHiddenDraftConnection(voiceState: NormalizedVoiceState): boolean {
	return (
		StageStartDraft.hidesConnection(voiceState.channel_id) && voiceState.connection_id === VoiceRuntime.connectionId
	);
}

class SidebarVoiceParticipantCollector {
	private readonly seenUserIds = new Set<string>();
	private readonly collectedVoiceUsers: Array<User> = [];
	private readonly collectedStreamingUsers: Array<User> = [];
	private readonly collectedStageUsers: Array<User> = [];
	private readonly collectedLiveStageSpeakers = new Map<string, Array<User>>();
	private screensharePresent = false;
	private videoPresent = false;

	constructor(private readonly liveStageChannelIds: ReadonlySet<string>) {}

	liveStageSpeakers(channelId: string): ReadonlyArray<User> {
		return this.collectedLiveStageSpeakers.get(channelId) ?? [];
	}

	get voiceUsers(): ReadonlyArray<User> {
		return this.collectedVoiceUsers;
	}

	get streamingUsers(): ReadonlyArray<User> {
		return this.collectedStreamingUsers;
	}

	get stageUsers(): ReadonlyArray<User> {
		return this.collectedStageUsers;
	}

	get hasScreenshare(): boolean {
		return this.screensharePresent;
	}

	get hasVideo(): boolean {
		return this.videoPresent;
	}

	collectByConnection(voiceStates: SidebarVoiceStatesByConnection, stage: boolean): void {
		for (const connectionId in voiceStates) {
			const voiceState = voiceStates[connectionId];
			if (!voiceState) continue;
			this.collectVoiceState(voiceState, stage);
		}
	}

	collectByChannel(voiceStates: SidebarVoiceStatesByChannel): void {
		for (const channelId in voiceStates) {
			const channelStates = voiceStates[channelId];
			if (!channelStates || !isChannelVisible(channelId)) continue;
			if (this.liveStageChannelIds.has(channelId)) {
				this.collectLiveStage(channelId, channelStates);
				continue;
			}
			if (isStageChannelId(channelId)) continue;
			this.collectByConnection(channelStates, false);
		}
	}

	private collectLiveStage(channelId: string, voiceStates: SidebarVoiceStatesByConnection): void {
		const speakers: Array<User> = [];
		const speakerIds = new Set<string>();
		for (const connectionId in voiceStates) {
			const voiceState = voiceStates[connectionId];
			if (!voiceState || isHiddenDraftConnection(voiceState)) continue;
			if (!StageOptimisticRoles.isSpeaker(voiceState) || speakerIds.has(voiceState.user_id)) continue;
			const user = Users.getUser(voiceState.user_id);
			if (!user) continue;
			speakers.push(user);
			speakerIds.add(user.id);
		}
		this.collectedLiveStageSpeakers.set(channelId, speakers);
	}

	private collectVoiceState(voiceState: NormalizedVoiceState, stage: boolean): void {
		if (isHiddenDraftConnection(voiceState)) {
			return;
		}
		const isScreensharing = !stage && voiceState.self_stream === true;
		const isVideo = !stage && voiceState.self_video === true;
		if (isScreensharing) {
			this.screensharePresent = true;
		}
		if (isVideo) {
			this.videoPresent = true;
		}
		if (this.seenUserIds.has(voiceState.user_id)) {
			return;
		}
		const user = Users.getUser(voiceState.user_id);
		if (!user) {
			return;
		}
		if (isScreensharing) {
			this.collectedStreamingUsers.push(user);
		} else if (stage) {
			this.collectedStageUsers.push(user);
		} else {
			this.collectedVoiceUsers.push(user);
		}
		this.seenUserIds.add(user.id);
	}
}

export function useSidebarVoiceSummary(input: SidebarVoiceSummaryInput): SidebarVoiceSummary {
	let guildId: string | null = null;
	let channelId: string | null = null;
	if (input.scope === SidebarVoiceSummaryScope.GUILD) {
		guildId = input.guildId;
	} else {
		channelId = input.channelId;
	}
	const voiceUserSortSnapshotRef = useRef(createVoiceParticipantSortSnapshot());
	const streamingUserSortSnapshotRef = useRef(createVoiceParticipantSortSnapshot());
	const stageUserSortSnapshotRef = useRef(createVoiceParticipantSortSnapshot());
	const liveStageSortSnapshotsRef = useRef(new Map<string, ReturnType<typeof createVoiceParticipantSortSnapshot>>());
	let liveStages: Array<VisibleLiveStage> = [];
	if (input.scope === SidebarVoiceSummaryScope.GUILD) {
		liveStages = resolveVisibleLiveStages(input.guildId);
	}
	const liveStageChannelIds = new Set(liveStages.map((stage) => stage.channelId));
	for (const channelIdWithSnapshot of liveStageSortSnapshotsRef.current.keys()) {
		if (!liveStageChannelIds.has(channelIdWithSnapshot))
			liveStageSortSnapshotsRef.current.delete(channelIdWithSnapshot);
	}
	if (liveStages.length === 0 && !hasAnySidebarVoiceState(input)) {
		voiceUserSortSnapshotRef.current.entries.clear();
		streamingUserSortSnapshotRef.current.entries.clear();
		stageUserSortSnapshotRef.current.entries.clear();
		return EMPTY_SIDEBAR_VOICE_SUMMARY;
	}
	const participantCollector = new SidebarVoiceParticipantCollector(liveStageChannelIds);
	if (input.voiceStates != null) {
		if (input.scope === SidebarVoiceSummaryScope.GUILD) {
			participantCollector.collectByChannel(input.voiceStates);
		} else {
			participantCollector.collectByConnection(input.voiceStates, isStageChannelId(input.channelId));
		}
	}
	const sortedVoiceUsers = sortVoiceParticipantItemsWithSnapshot(participantCollector.voiceUsers, {
		snapshot: voiceUserSortSnapshotRef.current,
		getParticipantKey: getUserId,
		getUserId,
		guildId,
		channelId,
		getTieBreaker: undefined,
	});
	const sortedStreamingUsers = sortVoiceParticipantItemsWithSnapshot(participantCollector.streamingUsers, {
		snapshot: streamingUserSortSnapshotRef.current,
		getParticipantKey: getUserId,
		getUserId,
		guildId,
		channelId,
		getTieBreaker: undefined,
	});
	const sortedStageUsers = sortVoiceParticipantItemsWithSnapshot(participantCollector.stageUsers, {
		snapshot: stageUserSortSnapshotRef.current,
		getParticipantKey: getUserId,
		getUserId,
		guildId,
		channelId,
		getTieBreaker: undefined,
	});
	const voiceRows: Array<SidebarVoiceRow> = [];
	if (sortedVoiceUsers.length > 0) {
		voiceRows.push({key: 'voice', users: sortedVoiceUsers});
	}
	if (sortedStageUsers.length > 0) {
		voiceRows.push({key: 'stage', users: sortedStageUsers});
	}
	if (sortedStreamingUsers.length > 0) {
		voiceRows.push({key: 'screenshare', users: sortedStreamingUsers});
	}
	const stageLines: Array<SidebarStageLine> = liveStages.map((stage) => {
		let snapshot = liveStageSortSnapshotsRef.current.get(stage.channelId);
		if (snapshot == null) {
			snapshot = createVoiceParticipantSortSnapshot();
			liveStageSortSnapshotsRef.current.set(stage.channelId, snapshot);
		}
		return {
			channelId: stage.channelId,
			title: stage.title,
			speakers: sortVoiceParticipantItemsWithSnapshot(participantCollector.liveStageSpeakers(stage.channelId), {
				snapshot,
				getParticipantKey: getUserId,
				getUserId,
				guildId,
				channelId: stage.channelId,
				getTieBreaker: undefined,
			}),
			listenerCount: StageStartDraft.listeners(stage.channelId, StageChannels.getListenerCount(stage.channelId)),
		};
	});
	const hasVoiceActivity = voiceRows.length > 0 || stageLines.length > 0;
	const badgeActivity = resolveVoiceBadgeActivity(
		hasVoiceActivity,
		participantCollector.hasScreenshare,
		participantCollector.hasVideo,
		sortedVoiceUsers.length === 0 && sortedStageUsers.length > 0,
		stageLines.length > 0,
	);
	return {voiceRows, stageLines, hasVoiceActivity, badgeActivity};
}

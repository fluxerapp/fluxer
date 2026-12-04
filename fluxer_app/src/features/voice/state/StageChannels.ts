// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import type {GuildReadyData} from '@app/features/gateway/types/GatewayGuildTypes';
import Guilds from '@app/features/guild/state/Guilds';
import Users from '@app/features/user/state/Users';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import type {
	StageAudienceListUpdatePayload,
	StageAudienceRowWire,
	StageCountsWire,
	StageInstanceWire,
} from '@app/features/voice/state/StageWireTypes';
import {isStageSpeakerState, resolveStageRole, type StageRole} from '@app/features/voice/utils/StageUtils';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {makeAutoObservable, observable} from 'mobx';

export interface StageInstance {
	readonly id: string;
	readonly guildId: string;
	readonly channelId: string;
	readonly topic: string;
	readonly privacyLevel: number;
}

interface StageCounts {
	readonly listenerCount: number;
	readonly speakerCount: number;
	readonly requestCount: number;
	readonly videoEnabled: boolean | null;
}

export interface StageAudienceRow {
	readonly userId: string;
	readonly connectionId: string;
	readonly role: StageRole;
	readonly nick: string | null;
	readonly memberAvatar: string | null;
}

type AudienceRanges = Array<[number, number]>;

export interface StageCountsView {
	readonly speakers: number;
	readonly listeners: number;
}

interface JoinedStage {
	readonly guildId: string;
	readonly channelId: string;
}

const AUDIENCE_RANGE_SPAN = 100;
const AUDIENCE_MAX_RANGES = 3;

export function buildStageAudienceRanges(firstVisibleIndex: number, lastVisibleIndex: number): AudienceRanges {
	const ranges: AudienceRanges = [[0, AUDIENCE_RANGE_SPAN - 1]];
	const firstChunk = Math.floor(Math.max(0, firstVisibleIndex) / AUDIENCE_RANGE_SPAN);
	const lastChunk = Math.floor(Math.max(0, lastVisibleIndex) / AUDIENCE_RANGE_SPAN);
	for (let chunk = Math.max(1, firstChunk); chunk <= lastChunk && ranges.length < AUDIENCE_MAX_RANGES; chunk++) {
		ranges.push([chunk * AUDIENCE_RANGE_SPAN, chunk * AUDIENCE_RANGE_SPAN + AUDIENCE_RANGE_SPAN - 1]);
	}
	return ranges;
}

function rangesEqual(left: AudienceRanges, right: AudienceRanges): boolean {
	return (
		left.length === right.length &&
		left.every(([start, end], index) => right[index]?.[0] === start && right[index]?.[1] === end)
	);
}

export interface StageAudienceList {
	readonly guildId: string;
	readonly channelId: string;
	readonly count: number;
	readonly items: ReadonlyArray<StageAudienceRow | null>;
	readonly loaded: boolean;
	readonly fresh: boolean;
}

const DEFAULT_AUDIENCE_RANGES: AudienceRanges = [[0, AUDIENCE_RANGE_SPAN - 1]];

const STAGE_ENDED_NOTICE_MS = 5 * 60 * 1000;
const EMPTY_COUNTS: StageCounts = {listenerCount: 0, speakerCount: 0, requestCount: 0, videoEnabled: null};

function toInstance(wire: StageInstanceWire, guildId?: string): StageInstance {
	return {
		id: wire.id,
		guildId: wire.guild_id ?? guildId ?? '',
		channelId: wire.channel_id,
		topic: wire.topic,
		privacyLevel: wire.privacy_level,
	};
}

function toCounts(wire: StageCountsWire): StageCounts {
	return {
		listenerCount: Math.max(0, wire.listener_count),
		speakerCount: Math.max(0, wire.speaker_count),
		requestCount: Math.max(0, wire.request_count),
		videoEnabled: typeof wire.video_enabled === 'boolean' ? wire.video_enabled : null,
	};
}

function countsEqual(left: StageCounts, right: StageCounts): boolean {
	return (
		left.listenerCount === right.listenerCount &&
		left.speakerCount === right.speakerCount &&
		left.requestCount === right.requestCount &&
		left.videoEnabled === right.videoEnabled
	);
}

function toAudienceRow(wire: StageAudienceRowWire): StageAudienceRow {
	if (!Users.getUser(wire.user_id) && wire.user.username) {
		Users.cacheUsers([
			{
				id: wire.user_id,
				username: wire.user.username,
				discriminator: wire.user.discriminator ?? '0',
				global_name: wire.user.global_name ?? null,
				avatar: wire.user.avatar ?? null,
				avatar_color: wire.user.avatar_color ?? null,
				bot: wire.user.bot ?? false,
				flags: wire.user.flags ?? 0,
			},
		]);
	}
	return {
		userId: wire.user_id,
		connectionId: wire.connection_id,
		role: resolveStageRole(wire),
		nick: wire.nick ?? null,
		memberAvatar: wire.avatar ?? null,
	};
}

class StageChannels {
	supported = false;
	private readonly instances = observable.map<string, StageInstance>(undefined, {deep: false});
	private readonly counts = observable.map<string, StageCounts>(undefined, {deep: false});
	private readonly guildChannels = new Map<string, Set<string>>();
	private readonly ended = observable.set<string>();
	private readonly endedTimers = new Map<string, ReturnType<typeof setTimeout>>();
	private readonly audienceLists = observable.map<string, StageAudienceList>(undefined, {deep: false});
	private joinedStage: JoinedStage | null = null;
	private audienceRanges: AudienceRanges = DEFAULT_AUDIENCE_RANGES;
	private sentAudience: JoinedStage | null = null;
	private readonly viewing = new Map<string, string>();
	private readonly sentWatch = new Map<string, string>();

	constructor() {
		makeAutoObservable<
			StageChannels,
			| 'instances'
			| 'counts'
			| 'guildChannels'
			| 'ended'
			| 'endedTimers'
			| 'audienceLists'
			| 'audienceRanges'
			| 'sentAudience'
			| 'viewing'
			| 'sentWatch'
		>(
			this,
			{
				instances: false,
				counts: false,
				guildChannels: false,
				ended: false,
				endedTimers: false,
				audienceLists: false,
				audienceRanges: false,
				sentAudience: false,
				viewing: false,
				sentWatch: false,
			},
			{autoBind: true},
		);
	}

	isGuildEnabled(guildId: string | null | undefined): boolean {
		if (!this.supported || !guildId) return false;
		const guild = Guilds.getGuild(guildId);
		if (!guild) return false;
		return (
			guild.features.has(GuildFeatures.STAGE_CHANNELS) && !guild.features.has(GuildFeatures.STAGE_CHANNELS_DISABLED)
		);
	}

	getInstance(channelId: string | null | undefined): StageInstance | null {
		if (!channelId) return null;
		return this.instances.get(channelId) ?? null;
	}

	getLiveInstances(guildId: string | null | undefined): Array<StageInstance> {
		if (!guildId) return [];
		return [...this.instances.values()].filter((instance) => instance.guildId === guildId);
	}

	isLive(channelId: string | null | undefined): boolean {
		return this.getInstance(channelId) !== null;
	}

	hasEnded(channelId: string | null | undefined): boolean {
		if (!channelId) return false;
		return this.ended.has(channelId) && !this.isLive(channelId);
	}

	getCounts(channelId: string | null | undefined): StageCounts {
		if (!channelId) return EMPTY_COUNTS;
		return this.counts.get(channelId) ?? EMPTY_COUNTS;
	}

	getAudienceList(channelId: string | null | undefined): StageAudienceList | null {
		if (!channelId) return null;
		return this.audienceLists.get(channelId) ?? null;
	}

	getListenerCount(channelId: string | null | undefined): number {
		const list = this.getAudienceList(channelId);
		if (list?.loaded && this.joinedStage?.channelId === channelId) return list.count;
		return this.getCounts(channelId).listenerCount;
	}

	getSpeakerCount(guildId: string | null | undefined, channelId: string | null | undefined): number {
		if (!guildId || !channelId) return 0;
		const speakers = new Set<string>();
		for (const voiceState of Object.values(VoiceRuntime.getAllVoiceStatesInChannel(guildId, channelId))) {
			if (voiceState.user_id && isStageSpeakerState(voiceState)) speakers.add(voiceState.user_id);
		}
		return speakers.size;
	}

	getStageCounts(guildId: string | null | undefined, channelId: string | null | undefined): StageCountsView {
		return {speakers: this.getSpeakerCount(guildId, channelId), listeners: this.getListenerCount(channelId)};
	}

	handleGatewayReady(supported: boolean, guilds: ReadonlyArray<GuildReadyData>): void {
		this.supported = supported;
		this.clearEnded();
		this.instances.clear();
		this.counts.clear();
		this.guildChannels.clear();
		for (const guild of guilds) {
			if (guild.unavailable) continue;
			this.ingestGuild(guild);
		}
		this.sentAudience = null;
		this.markAudienceStale();
		this.sendAudienceSubscription();
		this.sentWatch.clear();
		for (const guildId of this.viewing.keys()) {
			this.sendWatch(guildId);
		}
	}

	watchStage(guildId: string, channelId: string): void {
		if (this.viewing.get(guildId) === channelId) return;
		this.viewing.set(guildId, channelId);
		this.sendWatch(guildId);
	}

	unwatchStage(guildId: string, channelId: string): void {
		if (this.viewing.get(guildId) !== channelId) return;
		this.viewing.delete(guildId);
		this.sendWatch(guildId);
	}

	private sendWatch(guildId: string): void {
		const channelId = this.viewing.get(guildId);
		const wanted = channelId ? [channelId] : [];
		const key = wanted.join(',');
		if ((this.sentWatch.get(guildId) ?? '') === key) return;
		if (!this.supported) return;
		const socket = GatewaySessions.foregroundConnection.socket;
		if (!socket?.isConnected()) return;
		socket.updateGuildSubscriptions({subscriptions: {[guildId]: {stage_watch: wanted}}});
		if (wanted.length === 0) {
			this.sentWatch.delete(guildId);
		} else {
			this.sentWatch.set(guildId, key);
		}
	}

	handleSnapshotHydration(guilds: ReadonlyArray<GuildReadyData>): void {
		if (guilds.some((guild) => guild.stage_instances !== undefined)) {
			this.supported = true;
		}
		for (const guild of guilds) {
			this.ingestGuild(guild);
		}
	}

	handleGuildCreate(guild: GuildReadyData): void {
		this.dropGuild(guild.id);
		this.ingestGuild(guild);
		if (this.joinedStage?.guildId === guild.id) {
			this.sentAudience = null;
			this.markAudienceStale();
			this.sendAudienceSubscription();
		}
	}

	handleGuildDelete(guildId: string): void {
		this.dropGuild(guildId);
	}

	handleChannelDelete(channelId: string): void {
		this.instances.delete(channelId);
		this.counts.delete(channelId);
		this.forgetEnded(channelId);
		for (const channels of this.guildChannels.values()) {
			channels.delete(channelId);
		}
		this.audienceLists.delete(channelId);
	}

	upsertInstance(wire: StageInstanceWire): void {
		const instance = toInstance(wire);
		this.instances.set(instance.channelId, instance);
		this.forgetEnded(instance.channelId);
		this.trackChannel(instance.guildId, instance.channelId);
	}

	deleteInstance(wire: Pick<StageInstanceWire, 'id' | 'channel_id'>): void {
		const current = this.instances.get(wire.channel_id);
		if (current && current.id !== wire.id) return;
		this.instances.delete(wire.channel_id);
		this.forgetEnded(wire.channel_id);
		this.ended.add(wire.channel_id);
		const channelId = wire.channel_id;
		this.endedTimers.set(
			channelId,
			setTimeout(() => this.forgetEnded(channelId), STAGE_ENDED_NOTICE_MS),
		);
	}

	private forgetEnded(channelId: string): void {
		const timer = this.endedTimers.get(channelId);
		if (timer !== undefined) {
			clearTimeout(timer);
			this.endedTimers.delete(channelId);
		}
		this.ended.delete(channelId);
	}

	private clearEnded(): void {
		for (const timer of this.endedTimers.values()) {
			clearTimeout(timer);
		}
		this.endedTimers.clear();
		this.ended.clear();
	}

	applyCounts(guildId: string, wire: StageCountsWire): void {
		const next = toCounts(wire);
		const current = this.counts.get(wire.channel_id);
		if (current && countsEqual(current, next)) return;
		this.counts.set(wire.channel_id, next);
		this.trackChannel(guildId, wire.channel_id);
	}

	applyPassiveCounts(guildId: string, counts: ReadonlyArray<StageCountsWire>): void {
		for (const wire of counts) {
			this.applyCounts(guildId, wire);
		}
	}

	setJoinedStage(guildId: string | null, channelId: string | null): void {
		const next = guildId && channelId ? {guildId, channelId} : null;
		const current = this.joinedStage;
		if (current?.guildId === next?.guildId && current?.channelId === next?.channelId) return;
		if (current && this.sentAudience) {
			this.sendAudienceRanges(current.guildId, current.channelId, []);
		}
		if (current) this.audienceLists.delete(current.channelId);
		this.joinedStage = next;
		this.sentAudience = null;
		this.audienceRanges = DEFAULT_AUDIENCE_RANGES;
		if (next) {
			this.audienceLists.set(next.channelId, {
				guildId: next.guildId,
				channelId: next.channelId,
				count: this.getCounts(next.channelId).listenerCount,
				items: [],
				loaded: false,
				fresh: false,
			});
		}
		this.markAudienceStale();
		this.sendAudienceSubscription();
	}

	setAudienceRanges(channelId: string, ranges: AudienceRanges): void {
		if (this.joinedStage?.channelId !== channelId || rangesEqual(this.audienceRanges, ranges)) return;
		this.audienceRanges = ranges;
		this.sentAudience = null;
		this.sendAudienceSubscription();
	}

	private markAudienceStale(): void {
		const joined = this.joinedStage;
		const list = joined ? this.audienceLists.get(joined.channelId) : undefined;
		if (!joined || !list?.fresh) return;
		this.audienceLists.set(joined.channelId, {...list, fresh: false});
	}

	private sendAudienceSubscription(): void {
		const joined = this.joinedStage;
		if (!joined || this.sentAudience) return;
		if (this.sendAudienceRanges(joined.guildId, joined.channelId, this.audienceRanges)) {
			this.sentAudience = joined;
		}
	}

	private sendAudienceRanges(guildId: string, channelId: string, ranges: AudienceRanges): boolean {
		if (!this.supported) return false;
		const socket = GatewaySessions.foregroundConnection.socket;
		if (!socket?.isConnected()) return false;
		socket.updateGuildSubscriptions({subscriptions: {[guildId]: {stage_audience: {[channelId]: ranges}}}});
		return true;
	}

	applyAudienceListUpdate(payload: StageAudienceListUpdatePayload): void {
		if (this.joinedStage?.channelId !== payload.channel_id) return;
		const current = this.audienceLists.get(payload.channel_id);
		const items = current?.fresh ? current.items.slice() : [];
		for (const op of payload.ops) {
			const [start, end] = op.range;
			for (let index = start; index <= end; index++) {
				const item = op.items[index - start];
				items[index] = item ? toAudienceRow(item) : null;
			}
		}
		const count = Math.max(0, payload.count);
		items.length = Math.min(items.length, count);
		this.audienceLists.set(payload.channel_id, {
			guildId: payload.guild_id,
			channelId: payload.channel_id,
			count,
			items,
			loaded: true,
			fresh: true,
		});
	}

	reset(): void {
		this.supported = false;
		this.joinedStage = null;
		this.sentAudience = null;
		this.audienceRanges = DEFAULT_AUDIENCE_RANGES;
		this.audienceLists.clear();
		this.viewing.clear();
		this.sentWatch.clear();
		this.clearEnded();
		this.instances.clear();
		this.counts.clear();
		this.guildChannels.clear();
	}

	private ingestGuild(guild: GuildReadyData): void {
		for (const instance of guild.stage_instances ?? []) {
			const record = toInstance(instance, guild.id);
			this.instances.set(record.channelId, record);
			this.trackChannel(guild.id, record.channelId);
		}
		for (const counts of guild.stage_counts ?? []) {
			this.applyCounts(guild.id, counts);
		}
	}

	private dropGuild(guildId: string): void {
		const channels = this.guildChannels.get(guildId);
		if (channels) {
			for (const channelId of channels) {
				this.instances.delete(channelId);
				this.counts.delete(channelId);
			}
		}
		for (const [channelId, instance] of this.instances) {
			if (instance.guildId === guildId) this.instances.delete(channelId);
		}
		this.guildChannels.delete(guildId);
		for (const [channelId, list] of this.audienceLists) {
			if (list.guildId === guildId) this.audienceLists.delete(channelId);
		}
	}

	private trackChannel(guildId: string, channelId: string): void {
		if (!guildId) return;
		let channels = this.guildChannels.get(guildId);
		if (!channels) {
			channels = new Set();
			this.guildChannels.set(guildId, channels);
		}
		channels.add(channelId);
	}
}

const stageChannels = new StageChannels();

export function useStageCounts(
	guildId: string | null | undefined,
	channelId: string | null | undefined,
): StageCountsView {
	useVoiceRuntimeVersion();
	return stageChannels.getStageCounts(guildId, channelId);
}

ResettableStates.register(stageChannels, () => stageChannels.reset());

export default stageChannels;

// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import type {GuildReadyData} from '@app/features/gateway/types/GatewayGuildTypes';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import Guilds from '@app/features/guild/state/Guilds';
import GuildMembers from '@app/features/member/state/GuildMembers';
import type {
	StageAudienceItemWire,
	StageAudienceListUpdatePayload,
	StageCountsWire,
	StageInstanceWire,
} from '@app/features/voice/state/StageWireTypes';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {makeAutoObservable, observable} from 'mobx';

interface StageInstance {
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

export interface StageAudienceEntry {
	readonly userId: string;
	readonly voiceState: VoiceState;
}

type AudienceRanges = Array<[number, number]>;

interface AudienceSubscription {
	readonly guildId: string;
	readonly channelId: string;
	readonly ranges: AudienceRanges;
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

interface StageAudienceList {
	readonly guildId: string;
	readonly channelId: string;
	count: number;
	items: Array<StageAudienceEntry | null>;
}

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

class StageChannels {
	supported = false;
	private readonly instances = observable.map<string, StageInstance>(undefined, {deep: false});
	private readonly counts = observable.map<string, StageCounts>(undefined, {deep: false});
	private readonly guildChannels = new Map<string, Set<string>>();
	private readonly ended = observable.set<string>();
	private readonly endedTimers = new Map<string, ReturnType<typeof setTimeout>>();
	audienceList: StageAudienceList | null = null;
	private audienceSubscription: AudienceSubscription | null = null;
	private readonly viewing = new Map<string, string>();
	private readonly sentWatch = new Map<string, string>();
	private readonly barsShown = observable.map<string, number>();

	constructor() {
		makeAutoObservable<
			StageChannels,
			| 'instances'
			| 'counts'
			| 'guildChannels'
			| 'ended'
			| 'endedTimers'
			| 'audienceSubscription'
			| 'viewing'
			| 'sentWatch'
			| 'barsShown'
		>(
			this,
			{
				instances: false,
				counts: false,
				guildChannels: false,
				ended: false,
				endedTimers: false,
				audienceSubscription: false,
				viewing: false,
				sentWatch: false,
				barsShown: false,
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
		if (!channelId || this.audienceList?.channelId !== channelId) return null;
		return this.audienceList;
	}

	handleGatewayReady(supported: boolean, guilds: ReadonlyArray<GuildReadyData>): void {
		this.supported = supported;
		this.clearEnded();
		this.instances.clear();
		this.counts.clear();
		this.guildChannels.clear();
		this.audienceList = null;
		for (const guild of guilds) {
			if (guild.unavailable) continue;
			this.ingestGuild(guild);
		}
		this.resendAudienceSubscription();
		this.sentWatch.clear();
		for (const guildId of this.viewing.keys()) {
			this.sendWatch(guildId);
		}
	}

	isBarShown(channelId: string): boolean {
		return (this.barsShown.get(channelId) ?? 0) > 0;
	}

	showBar(channelId: string): void {
		this.barsShown.set(channelId, (this.barsShown.get(channelId) ?? 0) + 1);
	}

	hideBar(channelId: string): void {
		const shown = (this.barsShown.get(channelId) ?? 0) - 1;
		if (shown > 0) {
			this.barsShown.set(channelId, shown);
		} else {
			this.barsShown.delete(channelId);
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
		if (this.audienceSubscription?.guildId === guild.id) {
			this.resendAudienceSubscription();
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
		if (this.audienceList?.channelId === channelId) {
			this.audienceList = null;
		}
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

	subscribeAudience(guildId: string, channelId: string, ranges: AudienceRanges): void {
		const current = this.audienceSubscription;
		if (
			current &&
			current.channelId === channelId &&
			current.guildId === guildId &&
			rangesEqual(current.ranges, ranges)
		) {
			return;
		}
		if (current && (current.channelId !== channelId || current.guildId !== guildId)) {
			this.sendAudienceSubscription(current.guildId, current.channelId, []);
		}
		if (this.audienceList?.channelId !== channelId || this.audienceList.guildId !== guildId) {
			this.audienceList = {guildId, channelId, count: 0, items: []};
		}
		this.audienceSubscription = {guildId, channelId, ranges};
		this.sendAudienceSubscription(guildId, channelId, ranges);
	}

	unsubscribeAudience(guildId: string, channelId: string): void {
		const current = this.audienceSubscription;
		if (!current || current.channelId !== channelId || current.guildId !== guildId) return;
		this.audienceSubscription = null;
		this.sendAudienceSubscription(guildId, channelId, []);
		if (this.audienceList?.channelId === channelId) {
			this.audienceList = null;
		}
	}

	private resendAudienceSubscription(): void {
		const current = this.audienceSubscription;
		if (!current) return;
		this.audienceList = {guildId: current.guildId, channelId: current.channelId, count: 0, items: []};
		this.sendAudienceSubscription(current.guildId, current.channelId, current.ranges);
	}

	private sendAudienceSubscription(guildId: string, channelId: string, ranges: AudienceRanges): void {
		if (!this.supported) return;
		const socket = GatewaySessions.foregroundConnection.socket;
		if (!socket?.isConnected()) return;
		socket.updateGuildSubscriptions({subscriptions: {[guildId]: {stage_audience: {[channelId]: ranges}}}});
	}

	applyAudienceListUpdate(payload: StageAudienceListUpdatePayload): void {
		const list = this.audienceList;
		if (!list || list.channelId !== payload.channel_id || list.guildId !== payload.guild_id) return;
		const items = list.items.slice();
		for (const op of payload.ops) {
			switch (op.op) {
				case 'SYNC': {
					const [start, end] = op.range;
					for (let index = start; index <= end; index++) {
						const item = op.items[index - start];
						items[index] = item ? this.toAudienceEntry(payload.guild_id, item) : null;
					}
					break;
				}
				case 'INSERT':
					items.splice(op.index, 0, this.toAudienceEntry(payload.guild_id, op.item));
					break;
				case 'UPDATE':
					items[op.index] = this.toAudienceEntry(payload.guild_id, op.item);
					break;
				case 'DELETE':
					items.splice(op.index, 1);
					break;
			}
		}
		const count = Math.max(0, payload.count);
		items.length = Math.min(items.length, count);
		list.items = items;
		list.count = count;
	}

	reset(): void {
		this.supported = false;
		this.audienceSubscription = null;
		this.viewing.clear();
		this.sentWatch.clear();
		this.clearEnded();
		this.instances.clear();
		this.counts.clear();
		this.guildChannels.clear();
		this.audienceList = null;
	}

	private toAudienceEntry(guildId: string, item: StageAudienceItemWire): StageAudienceEntry {
		const member = item.member ?? item.voice_state.member;
		if (member) {
			GuildMembers.hydrateIfMissing(guildId, member);
		}
		return {userId: item.voice_state.user_id, voiceState: item.voice_state};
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
		if (this.audienceList?.guildId === guildId) {
			this.audienceList = null;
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

ResettableStates.register(stageChannels, () => stageChannels.reset());

export default stageChannels;

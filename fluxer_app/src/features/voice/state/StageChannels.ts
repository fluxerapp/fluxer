// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import Channels from '@app/features/channel/state/Channels';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import type {GuildReadyData} from '@app/features/gateway/types/GatewayGuildTypes';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import Guilds from '@app/features/guild/state/Guilds';
import Permission from '@app/features/permissions/state/Permission';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import Users from '@app/features/user/state/Users';
import type {NormalizedVoiceState} from '@app/features/voice/engine/VoiceGatewayStateMachine';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import {isStageVoiceStatesSession, setStageVoiceStatesSession} from '@app/features/voice/state/StageVoiceStatesSession';
import type {
	StageAudienceListUpdatePayload,
	StageAudienceRowWire,
	StageCountsWire,
	StageInstanceWire,
} from '@app/features/voice/state/StageWireTypes';
import {StageJoinOrder, sortStageAudience} from '@app/features/voice/utils/StageAudienceOrder';
import {isStageChannelId, resolveStageRole, type StageRole} from '@app/features/voice/utils/StageUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {isStageModerator} from '@fluxer/constants/src/StageConstants';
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
	readonly moderator: boolean;
}

interface StageAudienceArrival extends StageAudienceRow {
	readonly channelId: string;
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

interface StageAudienceList {
	readonly guildId: string;
	readonly channelId: string;
	readonly count: number;
	readonly items: ReadonlyArray<StageAudienceRow | null>;
	readonly loaded: boolean;
	readonly fresh: boolean;
}

export interface StageAudienceView {
	readonly count: number;
	readonly items: ReadonlyArray<StageAudienceRow | null>;
	readonly loaded: boolean;
}

function insertAtGroupEnd(items: Array<StageAudienceRow | null>, row: StageAudienceRow, count: number): void {
	let index = count;
	if (row.moderator) {
		index = 0;
		for (let position = 0; position < items.length; position++) {
			if (items[position]?.moderator) index = position + 1;
		}
	}
	while (items.length < index) items.push(null);
	items.splice(index, 0, row);
}

const DEFAULT_AUDIENCE_RANGES: AudienceRanges = [[0, AUDIENCE_RANGE_SPAN - 1]];

type ChannelVoiceStates = Readonly<Record<string, NormalizedVoiceState>>;

const STAGE_ENDED_NOTICE_MS = 5 * 60 * 1000;
const STAGE_CLOSING_HOLD_MS = 400;
const ARRIVAL_TIMEOUT_MS = 10_000;
const SELF_PENDING_CONNECTION = 'self';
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
		moderator: wire.moderator ?? false,
	};
}

function isChannelModerator(userId: string, channelId: string): boolean {
	const channel = Channels.getChannel(channelId);
	if (!channel) return false;
	return isStageModerator(PermissionUtils.computePermissions(userId, channel.toJSON()));
}

const joinOrder = new StageJoinOrder();

function noteJoin(voiceState: VoiceState): void {
	const {channel_id: channelId, connection_id: connectionId} = voiceState;
	if (!connectionId) return;
	if (channelId && isStageChannelId(channelId)) joinOrder.at(channelId, connectionId);
	else joinOrder.forget(connectionId);
}

function stageRoleOf(state: NormalizedVoiceState | null): StageRole {
	return state ? StageOptimisticRoles.roleOf(state) : resolveStageRole(null);
}

export function deriveStageAudience(
	channelId: string,
	states: ChannelVoiceStates,
	self: {readonly userId: string; readonly connectionId: string | null; readonly hidden: boolean} | null,
): ReadonlyArray<StageAudienceRow> {
	const speakerUsers = new Set<string>();
	const roles = new Map<string, StageRole>();
	for (const [connectionId, state] of Object.entries(states)) {
		const role = stageRoleOf(state);
		roles.set(connectionId, role);
		if (role === 'speaker' && state.user_id) speakerUsers.add(state.user_id);
	}
	const rows: Array<StageAudienceRow> = [];
	for (const [connectionId, state] of Object.entries(states)) {
		const role = roles.get(connectionId) ?? 'audience';
		if (role === 'speaker' || speakerUsers.has(state.user_id)) continue;
		if (self?.hidden && state.user_id === self.userId && connectionId === self.connectionId) continue;
		rows.push({
			userId: state.user_id,
			connectionId,
			role,
			nick: state.member?.nick ?? null,
			memberAvatar: state.member?.avatar ?? null,
			moderator: isChannelModerator(state.user_id, channelId),
		});
	}
	const selfConnection = self?.connectionId ?? SELF_PENDING_CONNECTION;
	if (self && !self.hidden && !speakerUsers.has(self.userId) && !(selfConnection in states)) {
		rows.push({
			userId: self.userId,
			connectionId: selfConnection,
			role: resolveStageRole(null),
			nick: null,
			memberAvatar: null,
			moderator: isChannelModerator(self.userId, channelId),
		});
	}
	return sortStageAudience(channelId, rows, joinOrder);
}

interface CachedAudience {
	readonly channelId: string;
	readonly revision: number;
	readonly self: string;
	readonly rows: ReadonlyArray<StageAudienceRow>;
}

const audienceCache = new WeakMap<ChannelVoiceStates, CachedAudience>();

function audienceOf(channelId: string, states: ChannelVoiceStates): ReadonlyArray<StageAudienceRow> {
	const userId = Users.getCurrentUser()?.id ?? null;
	const joined = userId !== null && VoiceRuntime.channelId === channelId;
	const self = joined
		? {userId, connectionId: VoiceRuntime.connectionId, hidden: StageStartDraft.hidesConnection(channelId)}
		: null;
	const selfKey = self ? `${self.connectionId ?? ''}:${self.hidden}` : '';
	const revision = StageOptimisticRoles.revision;
	const cached = audienceCache.get(states);
	if (cached && cached.channelId === channelId && cached.revision === revision && cached.self === selfKey) {
		return cached.rows;
	}
	const rows = deriveStageAudience(channelId, states, self);
	audienceCache.set(states, {channelId, revision, self: selfKey, rows});
	return rows;
}

const listenerCountCache = new WeakMap<ReadonlyArray<StageAudienceRow>, number>();

function listenerCountOf(rows: ReadonlyArray<StageAudienceRow>): number {
	const cached = listenerCountCache.get(rows);
	if (cached !== undefined) return cached;
	const count = new Set(rows.map((row) => row.userId)).size;
	listenerCountCache.set(rows, count);
	return count;
}

class StageChannels {
	supported = false;
	everyone = false;
	private readonly instances = observable.map<string, StageInstance>(undefined, {deep: false});
	private readonly counts = observable.map<string, StageCounts>(undefined, {deep: false});
	private readonly guildChannels = new Map<string, Set<string>>();
	private readonly ended = observable.set<string>();
	private readonly endedTimers = new Map<string, ReturnType<typeof setTimeout>>();
	private readonly closing = observable.map<string, StageInstance>(undefined, {deep: false});
	private readonly closingTimers = new Map<string, ReturnType<typeof setTimeout>>();
	private readonly endingInPlace = new Set<string>();
	private readonly audienceLists = observable.map<string, StageAudienceList>(undefined, {deep: false});
	private readonly arrivals = observable.map<string, StageAudienceArrival>(undefined, {deep: false});
	private readonly arrivalTimers = new Map<string, ReturnType<typeof setTimeout>>();
	private joinedStage: JoinedStage | null = null;
	private selfPresent = false;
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
			| 'closing'
			| 'closingTimers'
			| 'endingInPlace'
			| 'audienceLists'
			| 'arrivals'
			| 'arrivalTimers'
			| 'selfPresent'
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
				closing: false,
				closingTimers: false,
				endingInPlace: false,
				audienceLists: false,
				arrivals: false,
				arrivalTimers: false,
				selfPresent: false,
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
		if (guild.features.has(GuildFeatures.STAGE_CHANNELS_DISABLED)) return false;
		return this.everyone || guild.features.has(GuildFeatures.STAGE_CHANNELS);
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

	hasVisibleLiveStage(guildId: string | null | undefined): boolean {
		return this.getLiveInstances(guildId).some((instance) => {
			const channel = Channels.getChannel(instance.channelId);
			return channel != null && Permission.can(Permissions.VIEW_CHANNEL, channel);
		});
	}

	getShownInstance(channelId: string | null | undefined): StageInstance | null {
		if (!channelId) return null;
		return this.getInstance(channelId) ?? this.closing.get(channelId) ?? null;
	}

	hasEnded(channelId: string | null | undefined): boolean {
		if (!channelId) return false;
		return this.ended.has(channelId) && !this.isLive(channelId);
	}

	getCounts(channelId: string | null | undefined): StageCounts {
		if (!channelId) return EMPTY_COUNTS;
		return this.counts.get(channelId) ?? EMPTY_COUNTS;
	}

	getAudienceView(channelId: string | null | undefined): StageAudienceView | null {
		if (!isStageVoiceStatesSession()) return this.legacyAudienceView(channelId);
		const items = this.voiceStateAudience(channelId);
		return items ? {count: items.length, items, loaded: true} : null;
	}

	private voiceStateAudience(channelId: string | null | undefined): ReadonlyArray<StageAudienceRow> | null {
		if (!channelId) return null;
		const guildId = Channels.getChannel(channelId)?.guildId;
		if (!guildId) return null;
		return audienceOf(channelId, VoiceRuntime.getAllVoiceStatesInChannel(guildId, channelId));
	}

	private legacyAudienceView(channelId: string | null | undefined): StageAudienceView | null {
		const joined = this.joinedStage;
		if (!channelId || joined?.channelId !== channelId) return null;
		const list = this.audienceLists.get(channelId);
		if (!list) return null;
		const states = VoiceRuntime.getAllVoiceStatesInChannel(joined.guildId, channelId);
		const speakerUsers = new Set<string>();
		const speakerConnections = new Set<string>();
		const roles = new Map<string, StageRole>();
		for (const [connectionId, voiceState] of Object.entries(states)) {
			const role = StageOptimisticRoles.roleOf(voiceState);
			roles.set(connectionId, role);
			if (role === 'speaker' && voiceState.user_id) {
				speakerUsers.add(voiceState.user_id);
				speakerConnections.add(connectionId);
			}
		}
		const moves = StageOptimisticRoles.inChannel(channelId);
		for (const move of moves) {
			roles.set(move.connectionId, move.role);
			if (move.role === 'speaker') speakerConnections.add(move.connectionId);
			else speakerConnections.delete(move.connectionId);
		}
		const items: Array<StageAudienceRow | null> = [];
		const listed = new Set<string>();
		const pending: Array<StageAudienceRow> = [];
		let dropped = 0;
		for (const row of list.items) {
			if (!row) {
				items.push(null);
				continue;
			}
			listed.add(row.connectionId);
			if (speakerConnections.has(row.connectionId) || speakerUsers.has(row.userId)) {
				dropped++;
				continue;
			}
			const role = roles.get(row.connectionId) ?? row.role;
			if (role === row.role) {
				items.push(row);
				continue;
			}
			items.push({...row, role});
		}
		const hiddenSelf = StageStartDraft.hidesConnection(channelId) ? VoiceRuntime.connectionId : null;
		const candidates: Array<StageAudienceRow> = [];
		for (const arrival of this.arrivals.values()) {
			if (arrival.channelId === channelId && arrival.connectionId !== hiddenSelf) candidates.push(arrival);
		}
		for (const move of moves) {
			if (move.role === 'speaker' || this.arrivals.has(move.connectionId)) continue;
			candidates.push({
				userId: move.userId,
				connectionId: move.connectionId,
				role: move.role,
				nick: null,
				memberAvatar: null,
				moderator: isChannelModerator(move.userId, channelId),
			});
		}
		const self = this.selfAudienceRow(joined, states);
		if (self && !this.arrivals.has(self.connectionId)) candidates.push(self);
		for (const candidate of candidates) {
			if (listed.has(candidate.connectionId) || speakerConnections.has(candidate.connectionId)) continue;
			if (speakerUsers.has(candidate.userId)) continue;
			const role = roles.get(candidate.connectionId) ?? candidate.role;
			pending.push(role === candidate.role ? candidate : {...candidate, role});
			listed.add(candidate.connectionId);
		}
		let count = Math.max(items.length, list.count - dropped);
		for (const row of pending) {
			insertAtGroupEnd(items, row, count);
			count++;
		}
		return {count, items, loaded: list.loaded};
	}

	private selfAudienceRow(joined: JoinedStage, states: Readonly<Record<string, VoiceState>>): StageAudienceRow | null {
		const connectionId = VoiceRuntime.connectionId ?? SELF_PENDING_CONNECTION;
		const userId = Users.getCurrentUser()?.id;
		if (!userId || VoiceRuntime.channelId !== joined.channelId) return null;
		if (StageStartDraft.hidesConnection(joined.channelId)) return null;
		const state = states[connectionId];
		const role = state ? StageOptimisticRoles.roleOf(state) : resolveStageRole(null);
		if (role === 'speaker') return null;
		return {
			userId,
			connectionId,
			role,
			nick: null,
			memberAvatar: null,
			moderator: isChannelModerator(userId, joined.channelId),
		};
	}

	hasModeratorHere(guildId: string, channelId: string): boolean {
		const selfId = Users.getCurrentUser()?.id;
		if (isStageVoiceStatesSession()) {
			const states = VoiceRuntime.getAllVoiceStatesInChannel(guildId, channelId);
			for (const state of Object.values(states)) {
				if (stageRoleOf(state) !== 'speaker' || state.user_id === selfId) continue;
				if (isChannelModerator(state.user_id, channelId)) return true;
			}
			return audienceOf(channelId, states).some((row) => row.moderator && row.userId !== selfId);
		}
		for (const voiceState of Object.values(VoiceRuntime.getAllVoiceStatesInChannel(guildId, channelId))) {
			if (voiceState.user_id && voiceState.user_id !== selfId && isChannelModerator(voiceState.user_id, channelId)) {
				return true;
			}
		}
		return this.getAudienceView(channelId)?.items.some((row) => row?.moderator && row.userId !== selfId) ?? false;
	}

	isAudienceListed(channelId: string, connectionId: string): boolean {
		if (isStageVoiceStatesSession()) {
			const guildId = Channels.getChannel(channelId)?.guildId;
			if (!guildId) return false;
			const state = VoiceRuntime.getAllVoiceStatesInChannel(guildId, channelId)[connectionId];
			return state !== undefined && stageRoleOf(state) !== 'speaker';
		}
		const list = this.audienceLists.get(channelId);
		return list?.fresh === true && list.items.some((row) => row?.connectionId === connectionId);
	}

	getListenerCount(channelId: string | null | undefined): number {
		if (isStageVoiceStatesSession()) {
			const items = this.voiceStateAudience(channelId);
			return items ? listenerCountOf(items) : 0;
		}
		const view = this.legacyAudienceView(channelId);
		const passive = this.getCounts(channelId).listenerCount;
		if (!view) return passive;
		return view.loaded ? view.count : Math.max(passive, view.count);
	}

	getSpeakerCount(guildId: string | null | undefined, channelId: string | null | undefined): number {
		if (!guildId || !channelId) return 0;
		const speakers = new Set<string>();
		for (const voiceState of Object.values(VoiceRuntime.getAllVoiceStatesInChannel(guildId, channelId))) {
			if (voiceState.user_id && StageOptimisticRoles.isSpeaker(voiceState)) speakers.add(voiceState.user_id);
		}
		return speakers.size;
	}

	noteVoiceState(voiceState: VoiceState): void {
		const connectionId = voiceState.connection_id;
		const joined = this.joinedStage;
		if (!connectionId) return;
		noteJoin(voiceState);
		StageOptimisticRoles.observe(voiceState);
		if (isStageVoiceStatesSession()) return;
		const inJoined = joined !== null && voiceState.channel_id === joined.channelId;
		if (inJoined && !this.selfPresent && voiceState.user_id === Users.getCurrentUser()?.id) {
			this.selfPresent = true;
			this.sentAudience = null;
			this.sendAudienceSubscription();
		}
		const role = resolveStageRole(voiceState);
		if (!joined || !inJoined || role === 'speaker') {
			this.dropArrival(connectionId);
			return;
		}
		const listed = this.audienceLists.get(joined.channelId)?.items.some((row) => row?.connectionId === connectionId);
		if (listed) {
			this.dropArrival(connectionId);
			return;
		}
		this.clearArrivalTimer(connectionId);
		this.arrivals.set(connectionId, {
			channelId: joined.channelId,
			userId: voiceState.user_id,
			connectionId,
			role,
			nick: voiceState.member?.nick ?? null,
			memberAvatar: voiceState.member?.avatar ?? null,
			moderator: isChannelModerator(voiceState.user_id, joined.channelId),
		});
		this.arrivalTimers.set(
			connectionId,
			setTimeout(() => this.dropArrival(connectionId), ARRIVAL_TIMEOUT_MS),
		);
	}

	private dropArrival(connectionId: string): void {
		this.clearArrivalTimer(connectionId);
		this.arrivals.delete(connectionId);
	}

	private clearArrivalTimer(connectionId: string): void {
		const timer = this.arrivalTimers.get(connectionId);
		if (timer === undefined) return;
		clearTimeout(timer);
		this.arrivalTimers.delete(connectionId);
	}

	private clearArrivals(): void {
		for (const timer of this.arrivalTimers.values()) clearTimeout(timer);
		this.arrivalTimers.clear();
		this.arrivals.clear();
	}

	getStageCounts(guildId: string | null | undefined, channelId: string | null | undefined): StageCountsView {
		const listeners = this.getListenerCount(channelId);
		return {
			speakers: this.getSpeakerCount(guildId, channelId),
			listeners: channelId ? StageStartDraft.listeners(channelId, listeners) : listeners,
		};
	}

	handleGatewayReady(
		supported: boolean,
		everyone: boolean,
		stageVoiceStates: boolean,
		guilds: ReadonlyArray<GuildReadyData>,
	): void {
		this.supported = supported;
		this.everyone = supported && everyone;
		setStageVoiceStatesSession(stageVoiceStates);
		joinOrder.clear();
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
		if (!this.supported || isStageVoiceStatesSession()) return;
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
		StageStartDraft.reveal(instance.channelId);
	}

	deleteInstance(wire: Pick<StageInstanceWire, 'id' | 'channel_id'>): void {
		const current = this.instances.get(wire.channel_id);
		if (current && current.id !== wire.id) return;
		this.instances.delete(wire.channel_id);
		if (current && !this.endingInPlace.has(wire.channel_id)) this.holdClosing(current);
		this.forgetEnded(wire.channel_id);
		this.ended.add(wire.channel_id);
		const channelId = wire.channel_id;
		this.endedTimers.set(
			channelId,
			setTimeout(() => this.forgetEnded(channelId), STAGE_ENDED_NOTICE_MS),
		);
	}

	setEndingInPlace(channelId: string, ending: boolean): void {
		if (ending) this.endingInPlace.add(channelId);
		else this.endingInPlace.delete(channelId);
	}

	private holdClosing(instance: StageInstance): void {
		const channelId = instance.channelId;
		this.closing.set(channelId, instance);
		clearTimeout(this.closingTimers.get(channelId));
		this.closingTimers.set(
			channelId,
			setTimeout(() => {
				this.closingTimers.delete(channelId);
				this.closing.delete(channelId);
			}, STAGE_CLOSING_HOLD_MS),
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
		for (const timer of this.closingTimers.values()) {
			clearTimeout(timer);
		}
		this.closingTimers.clear();
		this.closing.clear();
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
		this.clearArrivals();
		this.joinedStage = next;
		this.selfPresent = false;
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
		if (!this.supported || isStageVoiceStatesSession()) return false;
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
		for (const row of items) {
			if (row) this.dropArrival(row.connectionId);
		}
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
		this.everyone = false;
		setStageVoiceStatesSession(false);
		joinOrder.clear();
		this.joinedStage = null;
		this.selfPresent = false;
		this.sentAudience = null;
		this.audienceRanges = DEFAULT_AUDIENCE_RANGES;
		this.audienceLists.clear();
		this.clearArrivals();
		this.viewing.clear();
		this.sentWatch.clear();
		this.clearEnded();
		this.instances.clear();
		this.counts.clear();
		this.guildChannels.clear();
	}

	private ingestGuild(guild: GuildReadyData): void {
		for (const voiceState of guild.voice_states ?? []) noteJoin(voiceState);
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

// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ChannelID, createChannelID, createGuildID, createUserID, type GuildID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {IFluxerVoiceRoomStore} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import type {FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import {isDMRoom, parseRoomName, voiceRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {getCachedInstancePremiumMode} from '@app/api/limits/InstancePremiumModeCache';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import type {User} from '@app/api/models/User';
import {checkHasActivePaidPremium, getPaidPremiumAccessEndsAt} from '@app/api/user/UserHelpers';
import type {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import type {FluxerVoicePlacementRequest} from '@app/api/voice/FluxerVoicePlacement';
import {buildVoiceQosClaim, voiceQosCapBounds} from '@app/api/voice/qos/VoiceQosClaim';
import {
	VoiceQosControlClient,
	type VoiceQosNodePolicy,
	type VoiceQosNodeRef,
	type VoiceQosRoomPolicy,
	type VoiceQosVersion,
} from '@app/api/voice/qos/VoiceQosControlClient';
import type {VoiceQosEpochClock, VoiceQosRefreshScope} from '@app/api/voice/qos/VoiceQosEpoch';
import {VoiceQosEventIngest} from '@app/api/voice/qos/VoiceQosEventIngest';
import type {VoiceQosEventRepository} from '@app/api/voice/qos/VoiceQosEventRepository';
import type {VoiceQosDirection, VoiceQosEnqueuer, VoiceQosScope} from '@app/api/voice/qos/VoiceQosHooks';
import {observeVoiceQosResolve, setVoiceQosOutboxDepth} from '@app/api/voice/qos/VoiceQosMetrics';
import {
	type VoiceQosNodePolicyPatch,
	VoiceQosNodePolicyStore,
	voiceQosNodePolicyDirection,
	voiceQosPolicyDigest,
} from '@app/api/voice/qos/VoiceQosNodePolicyStore';
import {VoiceQosOutbox, type VoiceQosOutboxRetryResult} from '@app/api/voice/qos/VoiceQosOutbox';
import {type VoiceQosProfileRepository, voiceQosProfilePolicy} from '@app/api/voice/qos/VoiceQosProfileRepository';
import {
	SYSTEM_VOICE_QOS_TIMERS,
	type VoiceQosNodeDirectory,
	type VoiceQosPolicyResolver,
	VoiceQosPush,
	type VoiceQosResolvedNode,
	type VoiceQosResolvedRoom,
	type VoiceQosResolvedSession,
	VoiceQosRoomAcks,
	type VoiceQosRoomLookups,
	type VoiceQosSessionKey,
	type VoiceQosTimers,
	VoiceQosValidUntilSchedule,
} from '@app/api/voice/qos/VoiceQosPush';
import {type VoiceQosReconcileResult, VoiceQosReconciler} from '@app/api/voice/qos/VoiceQosReconciler';
import {VoiceQosRoomIndex, type VoiceQosRoomRef} from '@app/api/voice/qos/VoiceQosRoomIndex';
import {isMissingVoiceQosRulesTable, type VoiceQosRuleIndex} from '@app/api/voice/qos/VoiceQosRuleIndex';
import type {VoiceQosStoredRule} from '@app/api/voice/qos/VoiceQosRuleModel';
import type {VoiceQosRuleRepository} from '@app/api/voice/qos/VoiceQosRuleRepository';
import {type VoiceQosStreamGateway, VoiceQosStreamGuard} from '@app/api/voice/qos/VoiceQosStreamGuard';
import type {VoiceAvailabilityService} from '@app/api/voice/VoiceAvailabilityService';
import {
	projectVoiceMediaCaps,
	resolveVoiceQos,
	type VoiceMediaCapsProjection,
	type VoiceQosClaim,
	type VoiceQosPolicyRule,
	type VoiceQosResolution,
	type VoiceQosSessionContext,
	voiceQosEntitlementFromLimits,
	voiceQosRuleActiveAt,
} from '@fluxer/limits/src/VoiceQos';
import type {VoiceQosProfile} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const ROOM_DIGEST_DOMAIN = 'fluxer-voice-qos-room-v1\0';
const ROOM_SUBJECT_USER_ID = '0';
const PREMIUM_TRAIT = 'premium';

export interface VoiceQosServiceDeps {
	kv: IKVProvider;
	fluxerVoice: Pick<FluxerVoiceService, 'control' | 'ping'>;
	nodeLoad: Pick<FluxerVoiceNodeLoad, 'ensureCapability' | 'resample' | 'capability'>;
	availability: Pick<VoiceAvailabilityService, 'listUpFluxerVoiceServers'>;
	affinity: Pick<IFluxerVoiceRoomStore, 'get'>;
	users: {findUnique(userId: ReturnType<typeof createUserID>): Promise<User | null>};
	channels: {
		findUnique(channelId: ChannelID): Promise<{guildId: GuildID | null} | null>;
		listChannels(channelIds: Array<ChannelID>): Promise<Array<{id: ChannelID; bitrate: number | null}>>;
	};
	guilds: {listGuilds(guildIds: Array<GuildID>): Promise<Array<{id: GuildID; features: ReadonlySet<string>}>>};
	limits: Pick<LimitConfigService, 'getConfigSnapshot'>;
	rules: Pick<VoiceQosRuleIndex, 'rulesFor' | 'awaitEpoch' | 'epoch'>;
	ruleRepository: Pick<VoiceQosRuleRepository, 'delete' | 'listAll'>;
	profiles: Pick<VoiceQosProfileRepository, 'get'>;
	epochs: Pick<VoiceQosEpochClock, 'current' | 'publishWrite'>;
	events: Pick<VoiceQosEventRepository, 'write'>;
	gateway: VoiceQosStreamGateway;
	timers?: VoiceQosTimers;
}

export interface VoiceQosJoinInput {
	user: User;
	guildId: GuildID | undefined;
	channelId: ChannelID;
	guildFeatures: ReadonlySet<string>;
	channelBitrate: number | null;
	server: VoiceQosNodeRef;
}

export interface VoiceQosJoinGrant {
	mediaCaps: VoiceMediaCapsProjection;
	claim: VoiceQosClaim | null;
	validUntil: number | null;
}

export interface VoiceQosExpireResult {
	rules: number;
	sessions: number;
}

export interface VoiceQosSessionInputs {
	user: User | null;
	session: VoiceQosSessionContext;
	guildFeatures: ReadonlySet<string>;
	channelBitrate: number | null;
}

export interface VoiceQosSessionResolveInput extends VoiceQosSessionInputs {
	now: number;
	profile: VoiceQosProfile;
	limits: ReturnType<LimitConfigService['getConfigSnapshot']>;
	rules: ReadonlyArray<VoiceQosPolicyRule>;
}

export function resolveVoiceQosSession(input: VoiceQosSessionResolveInput): VoiceQosResolution {
	const ctx = createLimitMatchContext({user: input.user, guildFeatures: input.guildFeatures});
	return resolveVoiceQos({
		now: input.now,
		session: input.session,
		entitlement: voiceQosEntitlementFromLimits(input.limits, ctx),
		entitlementWithoutPremium: voiceQosEntitlementFromLimits(input.limits, ctx, {withoutTraits: [PREMIUM_TRAIT]}),
		premiumAccessEndsAt: input.user === null ? null : voiceQosPremiumAccessEndsAt(input.user),
		channelBitrate: input.channelBitrate,
		guildFeatures: input.guildFeatures,
		traits: ctx.traits,
		rules: input.rules,
		profile: voiceQosProfilePolicy(input.profile),
	});
}

function voiceQosPremiumAccessEndsAt(user: User): number | null {
	if (Config.instance.selfHosted && getCachedInstancePremiumMode() === 'everyone') return null;
	if (!checkHasActivePaidPremium(user)) return null;
	return getPaidPremiumAccessEndsAt(user)?.getTime() ?? null;
}

function roomPolicyOf(room: string, rv: VoiceQosVersion, resolution: VoiceQosResolution): VoiceQosRoomPolicy {
	return {
		room,
		rv,
		...(resolution.room.video_ceiling_bps !== null && {video_ceiling_bps: resolution.room.video_ceiling_bps}),
		...(resolution.room.egress_budget_bps !== null && {egress_budget_bps: resolution.room.egress_budget_bps}),
		...(resolution.room.ingress_budget_bps !== null && {ingress_budget_bps: resolution.room.ingress_budget_bps}),
		mode: resolution.mode,
	};
}

function roomInputsOf(
	lookups: VoiceQosRoomLookups,
	guildId: GuildID | undefined,
	channelId: ChannelID,
): VoiceQosSessionInputs | null {
	const channel = lookups.channels.get(channelId.toString());
	if (channel === undefined) return null;
	return {
		user: null,
		session: {user_id: ROOM_SUBJECT_USER_ID, guild_id: guildId?.toString() ?? null, channel_id: channelId.toString()},
		guildFeatures: guildId === undefined ? new Set() : (lookups.guilds.get(guildId.toString())?.features ?? new Set()),
		channelBitrate: channel.bitrate,
	};
}

function voiceQosRoomPolicyDigest(policy: VoiceQosRoomPolicy): string {
	const {room: _room, rv: _rv, ...content} = policy;
	return voiceQosPolicyDigest(ROOM_DIGEST_DOMAIN, content);
}

export function voiceQosRefreshScopeOf(scope: VoiceQosScope): VoiceQosRefreshScope {
	switch (scope.kind) {
		case 'user':
			return {kind: 'user', id: scope.userId};
		case 'guild':
			return {kind: 'guild', id: scope.guildId};
		case 'channel':
			return {kind: 'channel', id: scope.channelId};
		default:
			return {kind: 'all'};
	}
}

export function voiceQosRuleScope(rule: Pick<VoiceQosStoredRule, 'subject' | 'scope' | 'effect'>): VoiceQosScope {
	if (rule.subject.kind === 'user' && rule.subject.id !== null) return {kind: 'user', userId: rule.subject.id};
	if (rule.scope.kind === 'channel' && rule.scope.id !== null) {
		return {kind: 'channel', channelId: rule.scope.id, guildId: null, channelEdit: false};
	}
	if (rule.subject.kind === 'channel' && rule.subject.id !== null) {
		return {kind: 'channel', channelId: rule.subject.id, guildId: null, channelEdit: false};
	}
	if (rule.subject.kind === 'guild' && rule.subject.id !== null) return {kind: 'guild', guildId: rule.subject.id};
	if (rule.scope.kind === 'guild' && rule.scope.id !== null) return {kind: 'guild', guildId: rule.scope.id};
	return {kind: 'everyone', direction: rule.effect === 'raise' ? 'lower' : 'raise'};
}

export class VoiceQosService implements VoiceQosEnqueuer, VoiceQosPolicyResolver, VoiceQosNodeDirectory {
	readonly control: VoiceQosControlClient;
	readonly streams: VoiceQosStreamGuard;
	readonly outbox: VoiceQosOutbox;
	readonly push: VoiceQosPush;
	readonly reconciler: VoiceQosReconciler;
	readonly roomIndex: VoiceQosRoomIndex;
	readonly validUntil: VoiceQosValidUntilSchedule;
	readonly nodePolicies: VoiceQosNodePolicyStore;
	readonly roomAcks: VoiceQosRoomAcks;
	private lastHlc = 0;
	private readonly timers: VoiceQosTimers;

	constructor(private readonly deps: VoiceQosServiceDeps) {
		this.timers = deps.timers ?? SYSTEM_VOICE_QOS_TIMERS;
		this.control = new VoiceQosControlClient(deps.fluxerVoice, deps.nodeLoad);
		this.streams = new VoiceQosStreamGuard(this.control, deps.gateway);
		this.outbox = new VoiceQosOutbox(deps.kv, this.control, this.streams, () => this.timers.now());
		this.roomIndex = new VoiceQosRoomIndex(deps.kv);
		this.validUntil = new VoiceQosValidUntilSchedule(deps.kv, () => this.timers.now());
		this.nodePolicies = new VoiceQosNodePolicyStore(deps.kv);
		this.roomAcks = new VoiceQosRoomAcks(deps.kv);
		this.push = new VoiceQosPush(
			this.control,
			this.outbox,
			this,
			this,
			this.roomIndex,
			this.validUntil,
			this.roomAcks,
			this.streams,
			this.timers,
		);
		const ingest = new VoiceQosEventIngest(
			deps.kv,
			this.control,
			{store: (rows) => deps.events.write(rows)},
			this.streams,
		);
		this.reconciler = new VoiceQosReconciler(
			deps.kv,
			this.control,
			this.push,
			this.roomAcks,
			{get: (node) => this.nodePolicies.get(node), adopt: (node) => this.adoptNodePolicy(node)},
			this,
			ingest,
			{currentEpoch: () => deps.epochs.current()},
			() => this.timers.now(),
		);
	}

	enqueue(scope: VoiceQosScope, epoch?: number): Promise<void> {
		return this.push.enqueue(scope, epoch);
	}

	publishWrite(scope: VoiceQosScope): Promise<number> {
		return this.deps.epochs.publishWrite(voiceQosRefreshScopeOf(scope));
	}

	async qosNodes(): Promise<Array<VoiceQosNodeRef>> {
		const nodes = this.deps.availability.listUpFluxerVoiceServers();
		const supported = await Promise.all(nodes.map((node) => this.control.supports(node)));
		return nodes
			.filter((_node, index) => supported[index])
			.map((node) => ({regionId: node.regionId, serverId: node.serverId}));
	}

	async channelRoom(channelId: string, guildId: string | null): Promise<VoiceQosRoomRef | null> {
		if (!/^[0-9]{1,20}$/.test(channelId)) return null;
		const channel = createChannelID(BigInt(channelId));
		const resolvedGuild = guildId ?? (await this.deps.channels.findUnique(channel))?.guildId?.toString() ?? null;
		const guild = resolvedGuild === null ? undefined : createGuildID(BigInt(resolvedGuild));
		const affinity = await this.deps.affinity.get(guild, channel);
		if (affinity === null) return null;
		return {regionId: affinity.regionId, serverId: affinity.serverId, room: voiceRoomName(guild, channel)};
	}

	async resolveJoin(input: VoiceQosJoinInput): Promise<VoiceQosJoinGrant> {
		await this.catchUp(await this.deps.epochs.current());
		const session: VoiceQosSessionContext = {
			user_id: input.user.id.toString(),
			guild_id: input.guildId?.toString() ?? null,
			channel_id: input.channelId.toString(),
		};
		const resolution = await this.resolve({
			user: input.user,
			session,
			guildFeatures: input.guildFeatures,
			channelBitrate: input.channelBitrate,
		});
		const room = voiceRoomName(input.guildId, input.channelId);
		const supports = await this.control.supports(input.server);
		const roomResolution = supports
			? await this.resolve({
					user: null,
					session: {...session, user_id: ROOM_SUBJECT_USER_ID},
					guildFeatures: input.guildFeatures,
					channelBitrate: input.channelBitrate,
				})
			: null;
		const claim = roomResolution === null ? null : this.claimFor(resolution, this.nextVersion(), roomResolution);
		if (supports && resolution.valid_until !== null) {
			await this.validUntil.schedule(input.server, {room, userId: session.user_id}, resolution.valid_until);
		}
		return {mediaCaps: projectVoiceMediaCaps(resolution), claim, validUntil: resolution.valid_until};
	}

	async roomClass(request: FluxerVoicePlacementRequest): Promise<number> {
		const room = voiceRoomName(request.guildId, request.channelId);
		const inputs = roomInputsOf(await this.lookupRooms([room]), request.guildId, request.channelId);
		return inputs === null ? 1 : (await this.resolve(inputs)).class;
	}

	async lookupRooms(rooms: ReadonlyArray<string>): Promise<VoiceQosRoomLookups> {
		const hlc = this.nextHlc();
		const channelIds = new Map<string, ChannelID>();
		const guildIds = new Map<string, GuildID>();
		for (const room of rooms) {
			const context = parseRoomName(room);
			if (context === null) continue;
			channelIds.set(context.channelId.toString(), context.channelId);
			if (!isDMRoom(context)) guildIds.set(context.guildId.toString(), context.guildId);
		}
		const [channels, guilds] = await Promise.all([
			this.deps.channels.listChannels([...channelIds.values()]),
			this.deps.guilds.listGuilds([...guildIds.values()]),
		]);
		return {
			hlc,
			channels: new Map(channels.map((channel) => [channel.id.toString(), {bitrate: channel.bitrate}])),
			guilds: new Map(guilds.map((guild) => [guild.id.toString(), {features: guild.features}])),
		};
	}

	async resolveSession(
		key: VoiceQosSessionKey,
		epoch: number | undefined,
		lookups?: VoiceQosRoomLookups,
	): Promise<VoiceQosResolvedSession | null> {
		const context = parseRoomName(key.room);
		if (context === null || !/^[0-9]{1,20}$/.test(key.userId)) return null;
		await this.catchUp(epoch);
		const guildId = isDMRoom(context) ? undefined : context.guildId;
		const pending = lookups ?? this.lookupRooms([key.room]);
		const [facts, user] = await Promise.all([pending, this.deps.users.findUnique(createUserID(BigInt(key.userId)))]);
		if (user === null) return null;
		const resolution = await this.resolve({
			user,
			session: {user_id: key.userId, guild_id: guildId?.toString() ?? null, channel_id: context.channelId.toString()},
			guildFeatures: guildId === undefined ? new Set() : (facts.guilds.get(guildId.toString())?.features ?? new Set()),
			channelBitrate: facts.channels.get(context.channelId.toString())?.bitrate ?? null,
		});
		return {
			claim: this.claimFor(resolution, this.versionOf(facts)),
			validUntil: resolution.valid_until,
			caps: voiceQosCapBounds(resolution.explain),
		};
	}

	async resolveRoom(
		room: string,
		epoch: number | undefined,
		lookups?: VoiceQosRoomLookups,
	): Promise<VoiceQosResolvedRoom | null> {
		const context = parseRoomName(room);
		if (context === null) return null;
		await this.catchUp(epoch);
		const guildId = isDMRoom(context) ? undefined : context.guildId;
		const facts = lookups ?? (await this.lookupRooms([room]));
		const inputs = roomInputsOf(facts, guildId, context.channelId);
		if (inputs === null) return null;
		const policy = roomPolicyOf(room, this.versionOf(facts), await this.resolve(inputs));
		return {policy, digest: voiceQosRoomPolicyDigest(policy)};
	}

	async resolveNode(node: VoiceQosNodeRef): Promise<VoiceQosResolvedNode | null> {
		const policy = await this.nodePolicies.get(node);
		return policy === null ? null : {policy};
	}

	private async adoptNodePolicy(node: VoiceQosNodeRef): Promise<VoiceQosNodePolicy> {
		const nv = this.nextVersion(await this.deps.epochs.current());
		return (await this.nodePolicies.patch(node, {}, nv)).after;
	}

	async setNodePolicy(
		nodes: ReadonlyArray<VoiceQosNodeRef>,
		patch: VoiceQosNodePolicyPatch,
	): Promise<Array<VoiceQosNodePolicy>> {
		const nv = this.nextVersion(await this.deps.epochs.current());
		const written = await Promise.all(nodes.map((node) => this.nodePolicies.patch(node, patch, nv)));
		const directions = new Set(written.map(({before, after}) => voiceQosNodePolicyDirection(before, after)));
		const direction: VoiceQosDirection = directions.size === 1 ? [...directions][0]! : 'unknown';
		await this.push.pushNodePolicies(direction, nodes);
		return written.map(({after}) => after);
	}

	async retryPushes(): Promise<VoiceQosOutboxRetryResult> {
		const result = await this.outbox.retryDue();
		setVoiceQosOutboxDepth(await this.outbox.depth());
		return result;
	}

	reconcile(): Promise<VoiceQosReconcileResult> {
		return this.reconciler.reconcile();
	}

	async expire(signal?: AbortSignal): Promise<VoiceQosExpireResult> {
		const now = this.timers.now();
		const result: VoiceQosExpireResult = {rules: 0, sessions: 0};
		for (const rule of await this.storedRules()) {
			if (voiceQosRuleActiveAt(rule, now)) continue;
			signal?.throwIfAborted();
			if (!(await this.deps.ruleRepository.delete(BigInt(rule.rule_id), rule.version))) continue;
			result.rules += 1;
			const scope = voiceQosRuleScope(rule);
			await this.push.run(scope, await this.deps.epochs.publishWrite(voiceQosRefreshScopeOf(scope)));
		}
		signal?.throwIfAborted();
		const due = await this.validUntil.takeDue(now);
		const epoch = due.length === 0 ? undefined : await this.deps.epochs.current();
		for (const scope of due) {
			result.sessions += 1;
			await this.push.run(scope, epoch);
		}
		return result;
	}

	private async storedRules(): Promise<Array<VoiceQosStoredRule>> {
		try {
			return await this.deps.ruleRepository.listAll();
		} catch (error) {
			if (isMissingVoiceQosRulesTable(error)) return [];
			throw error;
		}
	}

	private async catchUp(epoch: number | undefined): Promise<void> {
		if (epoch !== undefined && this.deps.rules.epoch < epoch) await this.deps.rules.awaitEpoch(epoch);
	}

	private async resolve(inputs: VoiceQosSessionInputs): Promise<VoiceQosResolution> {
		const started = performance.now();
		const now = this.timers.now();
		const resolution = resolveVoiceQosSession({
			...inputs,
			now,
			profile: await this.deps.profiles.get(),
			limits: this.deps.limits.getConfigSnapshot(),
			rules: this.deps.rules.rulesFor(inputs.session, now),
		});
		observeVoiceQosResolve((performance.now() - started) / 1000);
		return resolution;
	}

	private claimFor(resolution: VoiceQosResolution, ver: VoiceQosVersion, room?: VoiceQosResolution): VoiceQosClaim {
		if (room === undefined) return buildVoiceQosClaim(resolution, ver);
		return buildVoiceQosClaim({...resolution, room: room.room}, ver, {rv: ver, mode: room.mode});
	}

	private versionOf(lookups: VoiceQosRoomLookups): VoiceQosVersion {
		return [this.deps.rules.epoch, lookups.hlc];
	}

	private nextVersion(epoch: number = this.deps.rules.epoch): VoiceQosVersion {
		return [epoch, this.nextHlc()];
	}

	private nextHlc(): number {
		this.lastHlc = Math.max(this.timers.now(), this.lastHlc + 1);
		return this.lastHlc;
	}
}

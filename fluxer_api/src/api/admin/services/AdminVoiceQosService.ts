// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import type {UserID} from '@app/api/BrandedTypes';
import type {FluxerVoiceControlResult} from '@app/api/infrastructure/FluxerVoiceService';
import {hasAdminACL, requireGrantedAdminACLs} from '@app/api/middleware/AdminMiddleware';
import {
	compareVoiceQosVersion,
	type VoiceQosActionResult,
	type VoiceQosNodePolicy,
	type VoiceQosNodeRef,
	type VoiceQosSessionsPage,
	type VoiceQosSessionsQuery,
	type VoiceQosSummary,
	voiceQosVersionOf,
} from '@app/api/voice/qos/VoiceQosControlClient';
import type {VoiceQosScope} from '@app/api/voice/qos/VoiceQosHooks';
import type {VoiceQosNodePolicyPatch} from '@app/api/voice/qos/VoiceQosNodePolicyStore';
import type {VoiceQosNodeDrift} from '@app/api/voice/qos/VoiceQosReconciler';
import {
	buildVoiceQosStoredRule,
	reviseVoiceQosStoredRule,
	type VoiceQosStoredRule,
	voiceQosRuleToResponse,
} from '@app/api/voice/qos/VoiceQosRuleModel';
import {voiceQosRuleScope} from '@app/api/voice/qos/VoiceQosService';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {
	VOICE_QOS_LADDER_LEVELS,
	VOICE_QOS_MODES,
	VOICE_QOS_ROOM_FIELDS,
	VOICE_QOS_SESSION_NUMERIC_FIELDS,
	VOICE_QOS_SOURCES,
	type VoiceQosLadderLevel,
	type VoiceQosMode,
} from '@fluxer/constants/src/VoiceQosConstants';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingACLError} from '@fluxer/errors/src/domains/core/MissingACLError';
import {UnknownVoiceQosRuleError} from '@fluxer/errors/src/domains/voice/UnknownVoiceQosRuleError';
import {UnknownVoiceServerError} from '@fluxer/errors/src/domains/voice/UnknownVoiceServerError';
import {VoiceQosRuleVersionConflictError} from '@fluxer/errors/src/domains/voice/VoiceQosRuleVersionConflictError';
import type {VoiceQosFieldExplain, VoiceQosResolution, VoiceQosSessionContext} from '@fluxer/limits/src/VoiceQos';
import type {
	CreateVoiceQosRuleRequest,
	DeleteVoiceQosRuleResponse,
	GetVoiceQosRuleResponse,
	ListVoiceQosEventsQuery,
	ListVoiceQosEventsResponse,
	ListVoiceQosLiveRoomsQuery,
	ListVoiceQosLiveRoomsResponse,
	ListVoiceQosNodesResponse,
	ListVoiceQosPremiumStreamsResponse,
	ListVoiceQosRulesQuery,
	ListVoiceQosRulesResponse,
	PreviewVoiceQosRuleRequest,
	PreviewVoiceQosRuleResponse,
	PutVoiceQosProfileRequest,
	ReconcileVoiceQosRequest,
	ReconcileVoiceQosResponse,
	ResolveVoiceQosQuery,
	ResolveVoiceQosResponse,
	SaveVoiceQosRuleResponse,
	UpdateVoiceQosNodeRequest,
	UpdateVoiceQosNodeResponse,
	UpdateVoiceQosRuleRequest,
	VoiceQosAdminRuleResponse,
	VoiceQosFieldDiff,
	VoiceQosLiveActionRequest,
	VoiceQosLiveActionResponse,
	VoiceQosLiveRoom,
	VoiceQosLiveSession,
	VoiceQosLiveSessionsResponse,
	VoiceQosLiveTopology,
	VoiceQosLiveUserSessionsResponse,
	VoiceQosModeReport,
	VoiceQosNodePolicyResponse,
	VoiceQosNodeResponse,
	VoiceQosNodeStatusResponse,
	VoiceQosPremiumStream,
	VoiceQosProfileResponse,
	VoiceQosSummaryResponse,
	VoiceQosTraceEntry,
} from '@fluxer/schema/src/domains/voice/VoiceQosAdminSchemas';
import {
	VOICE_QOS_EVENTS_DAYS_MAX,
	VOICE_QOS_PREVIEW_DIFFS_MAX,
} from '@fluxer/schema/src/domains/voice/VoiceQosAdminSchemas';
import {
	normalizeVoiceQosRule,
	type VoiceQosNormalizedRule,
	type VoiceQosProfile,
	type VoiceQosRuleIssue,
	type VoiceQosSessionTelemetry,
	type VoiceQosStoredEvent,
	voiceQosRuleExtraAcls,
} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';

const DAY_MS = 24 * 60 * 60 * 1000;
const NODE_SESSION_PAGES_MAX = 50;
const PREVIEW_RESOLVE_CONCURRENCY = 8;
const CHANNEL_LOOKUP_CONCURRENCY = 8;
const OBSERVE_MODES: ReadonlySet<VoiceQosMode> = new Set(['off', 'observe']);
const DM_ROOM_PREFIX = 'dm_channel_';
const UNREACHABLE_CODES: ReadonlySet<string> = new Set(['unreachable', 'timeout', 'server_missing', 'no_ping']);

export type {VoiceQosNodeRef};

export type VoiceQosCapability = 'supported' | 'unsupported' | 'unknown';

interface VoiceQosRuleTarget {
	kind: string;
	id: string | null;
}

interface VoiceQosAdminRuleStore {
	listAll(): Promise<Array<VoiceQosStoredRule>>;
	get(ruleId: bigint): Promise<VoiceQosStoredRule | null>;
	create(rule: VoiceQosStoredRule): Promise<boolean>;
	update(next: VoiceQosStoredRule, expectedVersion: number): Promise<boolean>;
	delete(ruleId: bigint, expectedVersion: number): Promise<boolean>;
}

export interface VoiceQosAdminResolver<TInputs = unknown> {
	inputs(session: VoiceQosSessionContext): Promise<TInputs>;
	resolve(inputs: TInputs, rules: ReadonlyArray<VoiceQosStoredRule>): VoiceQosResolution;
}

export interface VoiceQosAdminNodes {
	list(): Promise<Array<VoiceQosNodeRef>>;
	capability(node: VoiceQosNodeRef): Promise<VoiceQosCapability>;
	sessions(
		node: VoiceQosNodeRef,
		query: VoiceQosSessionsQuery,
	): Promise<FluxerVoiceControlResult<VoiceQosSessionsPage>>;
	summary(node: VoiceQosNodeRef): Promise<FluxerVoiceControlResult<VoiceQosSummary>>;
	action(
		node: VoiceQosNodeRef,
		params: {actionId: string; room: string; userId: string; action: VoiceQosLiveActionRequest['action']},
	): Promise<FluxerVoiceControlResult<VoiceQosActionResult>>;
	roomNode(room: string): Promise<VoiceQosNodeRef | null>;
	outboxDepth(): Promise<number | null>;
	drift(): Promise<ReadonlyMap<string, VoiceQosNodeDrift>>;
}

export interface VoiceQosAdminNodePolicyStore {
	get(node: VoiceQosNodeRef): Promise<VoiceQosNodePolicy | null>;
	set(
		node: VoiceQosNodeRef,
		patch: VoiceQosNodePolicyPatch,
	): Promise<{before: VoiceQosNodePolicy | null; after: VoiceQosNodePolicy}>;
}

interface VoiceQosAdminProfileStore {
	get(): Promise<VoiceQosProfile>;
	replace(next: VoiceQosProfile): Promise<VoiceQosProfile>;
}

interface VoiceQosAdminEventStore {
	listByUser(userId: bigint, query: VoiceQosAdminEventQuery): Promise<Array<VoiceQosStoredEvent>>;
	listByScope(scopeId: bigint, query: VoiceQosAdminEventQuery): Promise<Array<VoiceQosStoredEvent>>;
}

interface VoiceQosAdminEventQuery {
	since: number;
	until: number;
	limit: number;
	accept?: (event: VoiceQosStoredEvent) => boolean;
}

type VoiceQosAdminReconcileScope = VoiceQosScope | {kind: 'node'; node: VoiceQosNodeRef};

export interface VoiceQosAdminPublisher {
	ruleWritten(scope: VoiceQosScope): Promise<void>;
	reconcile(scope: VoiceQosAdminReconcileScope): Promise<boolean>;
}

interface VoiceQosAdminChannelLookup {
	guildOfChannel(channelId: string): Promise<{exists: boolean; guildId: string | null}>;
}

export interface VoiceQosAdminRoomTopology {
	home: string;
	home_epoch: number;
	topology_epoch: number;
	satellites: Array<string>;
	moving: boolean;
	owners: Readonly<Record<string, string>>;
	connectionOwners: Readonly<Record<string, string>>;
}

interface VoiceQosAdminTopologyReader {
	read(room: string, withOwners: boolean): Promise<VoiceQosAdminRoomTopology | null>;
}

function voiceQosSessionOwner(
	session: Pick<VoiceQosLiveSession, 'user_id' | 'connection_id' | 'server_id'>,
	topology: VoiceQosAdminRoomTopology | null,
): string {
	if (topology === null) return session.server_id;
	return topology.connectionOwners[session.connection_id] ?? topology.owners[`u:${session.user_id}`] ?? topology.home;
}

function withOwners(
	sessions: ReadonlyArray<VoiceQosLiveSession>,
	topologies: ReadonlyMap<string, VoiceQosAdminRoomTopology | null>,
): Array<VoiceQosLiveSession> {
	return sessions.map((session) => ({
		...session,
		owner: voiceQosSessionOwner(session, topologies.get(session.room) ?? null),
	}));
}

function liveTopology(topology: VoiceQosAdminRoomTopology | null): VoiceQosLiveTopology | null {
	if (topology === null) return null;
	const {owners: _owners, connectionOwners: _connectionOwners, ...rest} = topology;
	return {...rest, satellites: [...rest.satellites]};
}

export interface AdminVoiceQosServiceDeps {
	rules: VoiceQosAdminRuleStore;
	resolver: VoiceQosAdminResolver;
	profiles: VoiceQosAdminProfileStore;
	events: VoiceQosAdminEventStore;
	nodes: VoiceQosAdminNodes;
	nodePolicies: VoiceQosAdminNodePolicyStore;
	publisher: VoiceQosAdminPublisher;
	channels: VoiceQosAdminChannelLookup;
	topology?: VoiceQosAdminTopologyReader;
	generateRuleId(): Promise<bigint>;
	auditService: Pick<AdminAuditService, 'createAuditLog'>;
	now?: () => number;
}

export interface VoiceQosAdminActor {
	acls: ReadonlySet<string>;
	adminUserId: UserID;
	auditLogReason: string | null;
}

export interface VoiceQosEventsTarget {
	targetType: 'user' | 'guild' | 'channel';
	targetId: bigint;
	userId?: bigint;
	scopeId?: bigint;
	accept?: (event: VoiceQosStoredEvent) => boolean;
}

type RuleDraft = Parameters<typeof normalizeVoiceQosRule>[0];

type NodeStatus = VoiceQosNodeStatusResponse['status'];

function voiceQosRoomName(guildId: string | null, channelId: string): string {
	return guildId === null ? `${DM_ROOM_PREFIX}${channelId}` : `guild_${guildId}_channel_${channelId}`;
}

function voiceQosRoomLocation(room: string): {guildId: string | null; channelId: string | null; dm: boolean} {
	if (room.startsWith(DM_ROOM_PREFIX)) {
		return {guildId: null, channelId: room.slice(DM_ROOM_PREFIX.length), dm: true};
	}
	const match = /^guild_(\d+)_channel_(\d+)$/.exec(room);
	return match === null
		? {guildId: null, channelId: null, dm: false}
		: {guildId: match[1] ?? null, channelId: match[2] ?? null, dm: false};
}

function parseVoiceQosFilterTarget(raw: string): VoiceQosRuleTarget {
	const [kind, id] = raw.split(':');
	return {kind: kind ?? raw, id: id ?? null};
}

function sameTarget(left: VoiceQosRuleTarget, right: VoiceQosRuleTarget): boolean {
	return left.kind === right.kind && (left.id ?? null) === (right.id ?? null);
}

function voiceQosModeRank(mode: string | null | undefined): number {
	return mode === null || mode === undefined ? -1 : (VOICE_QOS_MODES as ReadonlyArray<string>).indexOf(mode);
}

function voiceQosLadderRank(level: VoiceQosLadderLevel): number {
	return VOICE_QOS_LADDER_LEVELS.indexOf(level);
}

function isVoiceQosRuleActive(rule: Pick<VoiceQosStoredRule, 'expires_at'>, now: number): boolean {
	return rule.expires_at === null || rule.expires_at > now;
}

function voiceQosAdminRuleResponse(rule: VoiceQosStoredRule, now: number): VoiceQosAdminRuleResponse {
	return {...voiceQosRuleToResponse(rule), active: isVoiceQosRuleActive(rule, now)};
}

const VOICE_QOS_ISSUE_MESSAGES: Record<VoiceQosRuleIssue['problem'], string> = {
	subject_id: 'A user, guild or channel subject needs an ID, and everyone takes none',
	scope_id: 'A guild or channel scope needs an ID, and global takes none',
	pair: 'A guild takes a global or its own guild scope, and a channel takes a global or its own channel scope',
	channel_outside_guild: 'The channel is not in that guild',
	channel_unknown: 'The channel does not exist',
	fields_empty: 'Set at least one field',
	below_floor: 'The value is below the floor for this field. Use 0 on a cap to stop the source',
	above_maximum: 'The value is above the highest any plan can get',
	zero_not_deny: 'Only a cap on a screen, camera or audio field takes 0',
	room_field: 'Room fields only go on a cap for a guild or a channel',
	deny_on_raise: 'Only a cap can stop a source',
	cap_class: 'A cap needs cap_class and a raise takes none',
	exempt_caps: 'Only a raise for a person can skip caps',
	bypass_community: 'Only a raise that sets those audio fields can lift them past the channel bitrate',
	expiry_past: 'The expiry must be in the future',
	expiry_too_far: 'The expiry must be at most 365 days ahead',
};

function voiceQosRuleIssuesError(issues: ReadonlyArray<VoiceQosRuleIssue>): InputValidationError {
	return InputValidationError.createMultiple(
		issues.map((issue) => ({path: issue.path.join('.'), message: VOICE_QOS_ISSUE_MESSAGES[issue.problem]})),
	);
}

function flattenVoiceQosResolution(
	resolution: VoiceQosResolution,
): Record<string, number | string | Array<string> | null> {
	const deny = VOICE_QOS_SOURCES.filter((_source, index) => (resolution.deny & (1 << index)) !== 0);
	return {
		class: resolution.class,
		screen_max_bitrate_bps: resolution.screen.max_bitrate_bps,
		screen_max_framerate: resolution.screen.max_framerate,
		screen_max_pixels: resolution.screen.max_pixels,
		screen_max_long_edge: resolution.screen.max_long_edge,
		screen_max_layers: resolution.screen.max_layers,
		camera_max_bitrate_bps: resolution.camera.max_bitrate_bps,
		camera_max_framerate: resolution.camera.max_framerate,
		camera_max_pixels: resolution.camera.max_pixels,
		camera_max_long_edge: resolution.camera.max_long_edge,
		camera_max_layers: resolution.camera.max_layers,
		mic_max_bitrate_bps: resolution.audio.mic_max_bitrate_bps,
		screen_audio_max_bitrate_bps: resolution.audio.screen_audio_max_bitrate_bps,
		egress_max_bps: resolution.egress_max_bps,
		room_video_ceiling_bps: resolution.room.video_ceiling_bps,
		room_egress_budget_bps: resolution.room.egress_budget_bps,
		room_ingress_budget_bps: resolution.room.ingress_budget_bps,
		resolution_trust: resolution.resolution_trust,
		mode: resolution.mode,
		deny,
	};
}

function diffVoiceQosResolutions(before: VoiceQosResolution, after: VoiceQosResolution): Array<VoiceQosFieldDiff> {
	const left = flattenVoiceQosResolution(before);
	const right = flattenVoiceQosResolution(after);
	const changes: Array<VoiceQosFieldDiff> = [];
	for (const field of Object.keys(left)) {
		const was = left[field] ?? null;
		const now = right[field] ?? null;
		if (JSON.stringify(was) !== JSON.stringify(now)) changes.push({field, before: was, after: now});
	}
	return changes;
}

function voiceQosEffectiveFields(resolution: VoiceQosResolution): ResolveVoiceQosResponse['effective'] {
	const effective: Record<string, unknown> = {};
	for (const [field, value] of Object.entries(flattenVoiceQosResolution(resolution))) {
		if (value === null) continue;
		if (field === 'deny' && Array.isArray(value) && value.length === 0) continue;
		effective[field] = value;
	}
	return effective as ResolveVoiceQosResponse['effective'];
}

function raiseNote(raise: VoiceQosFieldExplain['raises'][number]): string | null {
	if (raise.mode === 'observe') return 'observe only';
	return raise.bypass_community ? 'past the channel bitrate' : null;
}

function capNote(cap: VoiceQosFieldExplain['caps'][number]): string | null {
	if (cap.mode === 'observe') return 'observe only';
	if (cap.exempted) return `skipped by an exempt raise (${cap.cap_class ?? 'cap'})`;
	return cap.cap_class ?? null;
}

function fieldTrace(field: string, explain: VoiceQosFieldExplain): VoiceQosTraceEntry {
	const winner = explain.winner;
	const candidates: VoiceQosTraceEntry['candidates'] = [];
	if (explain.entitlement !== null) {
		const source = explain.entitlement_source;
		candidates.push({
			input: 'entitlement',
			rule_id: null,
			limit_rule_id: source?.rule_id ?? null,
			value: explain.entitlement,
			applied: winner.kind === 'entitlement',
			note: source?.limit_key ? `${source.limit_key}, ${source.matched_on}` : null,
		});
	}
	for (const raise of explain.raises) {
		candidates.push({
			input: 'raise',
			rule_id: raise.rule_id,
			limit_rule_id: null,
			value: raise.value,
			applied: winner.kind === 'raise' && winner.rule_id === raise.rule_id,
			note: raiseNote(raise),
		});
	}
	for (const cap of explain.caps) {
		candidates.push({
			input: 'cap',
			rule_id: cap.rule_id,
			limit_rule_id: null,
			value: cap.value,
			applied: winner.kind === 'cap' && winner.rule_id === cap.rule_id,
			note: capNote(cap),
		});
	}
	if (explain.community !== null) {
		candidates.push({
			input: 'community',
			rule_id: null,
			limit_rule_id: null,
			value: explain.community,
			applied: winner.kind === 'community',
			note: 'channel bitrate',
		});
	}
	if (explain.node !== null) {
		candidates.push({
			input: 'node',
			rule_id: null,
			limit_rule_id: null,
			value: explain.node,
			applied: winner.kind === 'node',
			note: 'voice server bound',
		});
	}
	if (explain.denied) {
		candidates.push({
			input: 'deny',
			rule_id: winner.kind === 'deny' ? winner.rule_id : null,
			limit_rule_id: null,
			value: 0,
			applied: winner.kind === 'deny',
			note: null,
		});
	}
	return {field, value: explain.value, winner: winner.kind, candidates};
}

function modeWinner(mode: VoiceQosResolution['explain']['mode']): string {
	if (mode.value !== mode.default) return 'node';
	return mode.source_rule_id === null ? 'profile' : 'rule';
}

function tierWinner(tier: VoiceQosResolution['explain']['tier']): string {
	if (tier.limit_key !== null) return 'entitlement';
	return tier.rule_id === null ? 'none' : 'raise';
}

function voiceQosExplainTrace(resolution: VoiceQosResolution): Array<VoiceQosTraceEntry> {
	const explainFields = resolution.explain.fields as Readonly<Record<string, VoiceQosFieldExplain | undefined>>;
	const trace: Array<VoiceQosTraceEntry> = [];
	for (const field of [...VOICE_QOS_SESSION_NUMERIC_FIELDS, 'class', ...VOICE_QOS_ROOM_FIELDS]) {
		const explain = explainFields[field];
		if (explain !== undefined) trace.push(fieldTrace(field, explain));
	}
	const {trust, mode, deny, tier} = resolution.explain;
	trace.push({
		field: 'resolution_trust',
		value: trust.value,
		winner: trust.rule_ids.length > 0 ? 'cap' : 'profile',
		candidates: trust.rule_ids.map((ruleId) => ({
			input: 'rule',
			rule_id: ruleId,
			limit_rule_id: null,
			value: trust.value,
			applied: true,
			note: 'the strictest wins',
		})),
	});
	trace.push({
		field: 'mode',
		value: mode.value,
		winner: modeWinner(mode),
		candidates: [
			{
				input: 'default',
				rule_id: mode.source_rule_id,
				limit_rule_id: null,
				value: mode.default,
				applied: mode.value === mode.default,
				note: 'most specific rule, else the profile',
			},
			{
				input: 'node',
				rule_id: null,
				limit_rule_id: null,
				value: mode.ceiling,
				applied: mode.value !== mode.default,
				note: 'ceiling',
			},
		],
	});
	trace.push({
		field: 'deny',
		value: flattenVoiceQosResolution(resolution).deny ?? [],
		winner: deny.rule_ids.length > 0 ? 'cap' : 'none',
		candidates: deny.rule_ids.map((ruleId) => ({
			input: 'cap',
			rule_id: ruleId,
			limit_rule_id: null,
			value: null,
			applied: true,
			note: null,
		})),
	});
	trace.push({
		field: 'tier',
		value: tier.value,
		winner: tierWinner(tier),
		candidates:
			tier.rule_id === null && tier.limit_key === null
				? []
				: [
						{
							input: tier.limit_key === null ? 'raise' : 'entitlement',
							rule_id: tier.limit_key === null ? tier.rule_id : null,
							limit_rule_id: tier.limit_key === null ? null : tier.rule_id,
							value: tier.value,
							applied: true,
							note: tier.limit_key,
						},
					],
	});
	return trace;
}

const ROLE_RANK: Record<string, number> = {home: 0, satellite: 1, preparing: 2};

function withoutSatelliteCopies(sessions: ReadonlyArray<VoiceQosLiveSession>): Array<VoiceQosLiveSession> {
	const kept = new Map<string, VoiceQosLiveSession>();
	for (const session of sessions) {
		const key = `${session.room}\u0000${session.connection_id}`;
		const current = kept.get(key);
		if (current === undefined || ROLE_RANK[session.role ?? 'home']! < ROLE_RANK[current.role ?? 'home']!) {
			kept.set(key, session);
		}
	}
	return [...kept.values()];
}

function locate(node: VoiceQosNodeRef, session: VoiceQosSessionTelemetry): VoiceQosLiveSession {
	const location = voiceQosRoomLocation(session.room);
	return {
		...session,
		server_id: node.serverId,
		region_id: node.regionId,
		guild_id: location.guildId,
		channel_id: location.channelId,
		dm: location.dm,
	};
}

type LiveSource = VoiceQosLiveSession['sources'][number];

function isPremiumStream(
	session: VoiceQosLiveSession,
	source: LiveSource,
): source is LiveSource & {
	source: 'screen' | 'camera';
} {
	if (source.source !== 'screen' && source.source !== 'camera') return false;
	if (source.layers.length === 0) return false;
	return source.premium || session.tier !== 'standard' || source.hold_until_ms !== undefined;
}

function aggregateVoiceQosRooms(sessions: ReadonlyArray<VoiceQosLiveSession>): Array<VoiceQosLiveRoom> {
	const rooms = new Map<string, VoiceQosLiveRoom & {userSet: Set<string>; modeSet: Set<VoiceQosMode>}>();
	for (const session of sessions) {
		const key = `${session.server_id}\u0000${session.room}`;
		let room = rooms.get(key);
		if (room === undefined) {
			room = {
				server_id: session.server_id,
				region_id: session.region_id,
				guild_id: session.guild_id,
				channel_id: session.channel_id,
				dm: session.dm,
				room: session.room,
				sessions: 0,
				users: 0,
				premium_streams: 0,
				highest_ladder_level: VOICE_QOS_LADDER_LEVELS[0],
				modes: [],
				userSet: new Set(),
				modeSet: new Set(),
			};
			rooms.set(key, room);
		}
		room.sessions += 1;
		room.userSet.add(session.user_id);
		room.modeSet.add(session.mode);
		for (const source of session.sources) {
			if (voiceQosLadderRank(source.level) > voiceQosLadderRank(room.highest_ladder_level)) {
				room.highest_ladder_level = source.level;
			}
			if (isPremiumStream(session, source)) room.premium_streams += 1;
		}
	}
	return [...rooms.values()]
		.map(({userSet, modeSet, ...room}) => ({
			...room,
			users: userSet.size,
			modes: VOICE_QOS_MODES.filter((mode) => modeSet.has(mode)),
		}))
		.sort((left, right) => roomKey(left).localeCompare(roomKey(right)));
}

function roomKey(room: Pick<VoiceQosLiveRoom, 'server_id' | 'room'>): string {
	return `${room.server_id}/${room.room}`;
}

function voiceQosPremiumStreams(sessions: ReadonlyArray<VoiceQosLiveSession>): Array<VoiceQosPremiumStream> {
	const streams: Array<VoiceQosPremiumStream> = [];
	for (const session of sessions) {
		for (const source of session.sources) {
			if (!isPremiumStream(session, source)) continue;
			streams.push({
				server_id: session.server_id,
				region_id: session.region_id,
				guild_id: session.guild_id,
				channel_id: session.channel_id,
				dm: session.dm,
				room: session.room,
				user_id: session.user_id,
				connection_id: session.connection_id,
				tier: session.tier,
				source: source.source,
				codec: source.codec,
				premium: source.premium,
				granted_bps: source.layers.reduce((sum, layer) => sum + layer.granted_bps, 0),
				granted_framerate: Math.max(...source.layers.map((layer) => layer.granted_framerate)),
				granted_pixels: Math.max(...source.layers.map((layer) => layer.granted_pixels)),
				observed_bps: source.observed?.bps ?? null,
				observed_framerate: source.observed?.framerate ?? null,
				observed_pixels: source.observed?.verified_pixels ?? null,
				size_grade: source.observed?.grade ?? null,
				level: source.level,
				cause: source.cause ?? null,
				strikes: source.strikes,
				hold_until_ms: source.hold_until_ms ?? null,
			});
		}
	}
	return streams.sort((left, right) => right.granted_bps - left.granted_bps);
}

interface VoiceQosModeEntry {
	server_id: string;
	mode: VoiceQosMode | null;
	frozen_by: 'local' | 'node' | null;
	hosts_targets: boolean;
}

function voiceQosModeReport(ruleMode: string, nodes: ReadonlyArray<VoiceQosModeEntry>): VoiceQosModeReport {
	const hosting = nodes.filter((node) => node.hosts_targets);
	const pool = hosting.length > 0 ? hosting : nodes;
	const effective = pool.reduce<VoiceQosMode>(
		(best, node) => (node.mode !== null && voiceQosModeRank(node.mode) > voiceQosModeRank(best) ? node.mode : best),
		'off',
	);
	return {
		effective_mode: effective,
		node_modes: nodes.map((node) => ({...node})),
		warning: ruleMode === 'enforce' && OBSERVE_MODES.has(effective) ? 'targets_only_on_observe_nodes' : null,
	};
}

function callStatus(errorCode: string): NodeStatus {
	if (errorCode === 'unsupported') return 'unsupported';
	return UNREACHABLE_CODES.has(errorCode) ? 'unreachable' : 'error';
}

function capabilityStatus(node: VoiceQosNodeRef, capability: VoiceQosCapability): VoiceQosNodeStatusResponse {
	return {
		server_id: node.serverId,
		region_id: node.regionId,
		status: capability === 'unsupported' ? 'unsupported' : 'unreachable',
		error: capability === 'unsupported' ? 'unsupported' : 'no_ping',
	};
}

function nodeStatus(node: VoiceQosNodeRef, call: FluxerVoiceControlResult<unknown>): VoiceQosNodeStatusResponse {
	if (call.status === 'ok') return {server_id: node.serverId, region_id: node.regionId, status: 'ok', error: null};
	return {
		server_id: node.serverId,
		region_id: node.regionId,
		status: callStatus(call.errorCode),
		error: call.errorCode,
	};
}

function voiceQosNodePolicyResponse(policy: VoiceQosNodePolicy | null): VoiceQosNodePolicyResponse {
	return {
		version: policy === null ? null : {epoch: policy.nv[0], hlc: policy.nv[1]},
		mode: policy?.mode ?? null,
		frozen: policy?.freeze === true,
		egress_budget_bps: policy?.egress_budget_bps ?? null,
		ingress_budget_bps: policy?.ingress_budget_bps ?? null,
		thresholds: {...(policy?.thresholds ?? {}), ...(policy?.ladder ?? {})},
		reserves: {...(policy?.reserves ?? {})},
		guard: {...(policy?.guard ?? {})},
		protected_share_max: policy?.protected_share_max ?? null,
		attestation_streams_max: policy?.attestation_streams_max ?? null,
	};
}

function definedEntries<T extends object>(value: T): Partial<T> {
	return Object.fromEntries(Object.entries(value).filter(([, entry]) => entry !== undefined)) as Partial<T>;
}

function voiceQosNodePolicyPatch(
	current: VoiceQosNodePolicy | null,
	update: UpdateVoiceQosNodeRequest,
): VoiceQosNodePolicyPatch {
	const patch: VoiceQosNodePolicyPatch = {};
	if (update.mode !== undefined) patch.mode = update.mode;
	if (update.freeze !== undefined) patch.freeze = update.freeze ? true : null;
	if (update.egress_budget_bps !== undefined) patch.egress_budget_bps = update.egress_budget_bps;
	if (update.ingress_budget_bps !== undefined) patch.ingress_budget_bps = update.ingress_budget_bps;
	if (update.protected_share_max !== undefined) patch.protected_share_max = update.protected_share_max;
	if (update.attestation_streams_max !== undefined) patch.attestation_streams_max = update.attestation_streams_max;
	if (update.thresholds !== undefined) {
		patch.thresholds = null;
		patch.ladder =
			update.thresholds === null
				? null
				: {...(current?.thresholds ?? {}), ...(current?.ladder ?? {}), ...definedEntries(update.thresholds)};
	}
	if (update.reserves !== undefined) {
		patch.reserves =
			update.reserves === null ? null : {...(current?.reserves ?? {}), ...definedEntries(update.reserves)};
	}
	if (update.guard !== undefined) {
		patch.guard = update.guard === null ? null : {...(current?.guard ?? {}), ...definedEntries(update.guard)};
	}
	return patch;
}

const BOOKKEEPING_KEYS: ReadonlySet<string> = new Set(['updated_at', 'updated_by', 'version', 'active']);

function changedKeys(before: object, after: object): Array<string> {
	const left = before as Record<string, unknown>;
	const right = after as Record<string, unknown>;
	return [...new Set([...Object.keys(left), ...Object.keys(right)])]
		.filter((key) => !BOOKKEEPING_KEYS.has(key))
		.filter((key) => JSON.stringify(left[key]) !== JSON.stringify(right[key]))
		.sort();
}

function sameScope(left: VoiceQosScope, right: VoiceQosScope): boolean {
	return JSON.stringify(left) === JSON.stringify(right);
}

function targetLabel(target: VoiceQosRuleTarget): string {
	return target.id === null ? target.kind : `${target.kind}:${target.id}`;
}

function canListDm(acls: ReadonlySet<string>): boolean {
	return hasAdminACL(acls, AdminACLs.VOICE_QOS_DM_LIST);
}

function isDmScoped(rule: Pick<VoiceQosNormalizedRule, 'scope'>, dmChannels: ReadonlySet<string>): boolean {
	return rule.scope.kind === 'channel' && rule.scope.id !== null && dmChannels.has(rule.scope.id);
}

function hostsSessions(summary: VoiceQosSummary): boolean {
	return Object.values(summary.sessions_by_tier).some((count) => count > 0);
}

async function mapBounded<T, R>(
	items: ReadonlyArray<T>,
	limit: number,
	run: (item: T) => Promise<R>,
): Promise<Array<R>> {
	const results = new Array<R>(items.length);
	let next = 0;
	const workers = Array.from({length: Math.min(limit, items.length)}, async () => {
		while (next < items.length) {
			const index = next++;
			results[index] = await run(items[index]!);
		}
	});
	await Promise.all(workers);
	return results;
}

export class AdminVoiceQosService {
	constructor(private readonly deps: AdminVoiceQosServiceDeps) {}

	private now(): number {
		return this.deps.now?.() ?? Date.now();
	}

	async listRules(query: ListVoiceQosRulesQuery, acls: ReadonlySet<string>): Promise<ListVoiceQosRulesResponse> {
		const now = this.now();
		const subject = query.subject === undefined ? null : parseVoiceQosFilterTarget(query.subject);
		const scope = query.scope === undefined ? null : parseVoiceQosFilterTarget(query.scope);
		const cursor = query.cursor === undefined ? null : BigInt(query.cursor);
		const stored = await this.deps.rules.listAll();
		const dmChannels = canListDm(acls) ? new Set<string>() : await this.dmChannelsOf(stored);
		const visible = stored.filter((rule) => !isDmScoped(rule, dmChannels));
		const matching = visible
			.filter((rule) => subject === null || sameTarget(rule.subject, subject))
			.filter((rule) => scope === null || sameTarget(rule.scope, scope))
			.filter((rule) => query.effect === undefined || rule.effect === query.effect)
			.filter((rule) => query.active === undefined || isVoiceQosRuleActive(rule, now) === (query.active === 'true'))
			.filter((rule) => cursor === null || BigInt(rule.rule_id) > cursor)
			.sort((left, right) => (BigInt(left.rule_id) < BigInt(right.rule_id) ? -1 : 1));
		const page = matching.slice(0, query.limit);
		return {
			rules: page.map((rule) => voiceQosAdminRuleResponse(rule, now)),
			next_cursor: matching.length > query.limit ? (page[page.length - 1]?.rule_id ?? null) : null,
			hidden_dm_rules: stored.length - visible.length,
		};
	}

	async getRule(ruleId: bigint, acls: ReadonlySet<string>): Promise<GetVoiceQosRuleResponse> {
		const rule = await this.deps.rules.get(ruleId);
		if (rule === null) throw new UnknownVoiceQosRuleError();
		if (!canListDm(acls) && isDmScoped(rule, await this.dmChannelsOf([rule]))) throw new UnknownVoiceQosRuleError();
		return {rule: voiceQosAdminRuleResponse(rule, this.now())};
	}

	private async normalize(draft: RuleDraft, acls: ReadonlySet<string>): Promise<VoiceQosNormalizedRule> {
		const channelGuilds = new Map<string, string | null>();
		if (draft.subject.kind === 'channel' && draft.scope.kind === 'guild' && draft.subject.id) {
			const channel = await this.deps.channels.guildOfChannel(draft.subject.id);
			if (channel.exists) channelGuilds.set(draft.subject.id, channel.guildId);
		}
		const normalized = normalizeVoiceQosRule(draft, {
			now: this.now(),
			channelGuildId: (channelId) => (channelGuilds.has(channelId) ? channelGuilds.get(channelId) : undefined),
		});
		if (!normalized.ok) throw voiceQosRuleIssuesError(normalized.issues);
		requireGrantedAdminACLs(acls, voiceQosRuleExtraAcls(normalized.rule));
		return normalized.rule;
	}

	async createRule(body: CreateVoiceQosRuleRequest, actor: VoiceQosAdminActor): Promise<SaveVoiceQosRuleResponse> {
		const rule = await this.normalize(body, actor.acls);
		if (!canListDm(actor.acls)) await this.refuseDmScopes([rule]);
		const now = this.now();
		const ruleId = await this.deps.generateRuleId();
		const stored = buildVoiceQosStoredRule(ruleId, rule, actor.adminUserId, now);
		if (!(await this.deps.rules.create(stored))) throw new VoiceQosRuleVersionConflictError();
		const response = voiceQosAdminRuleResponse(stored, now);
		await this.audit(actor, 'voice_qos_rule', ruleId, 'create_voice_qos_rule', {
			subject: targetLabel(stored.subject),
			scope: targetLabel(stored.scope),
			effect: stored.effect,
			version: stored.version,
			after: JSON.stringify(response),
		});
		await this.deps.publisher.ruleWritten(voiceQosRuleScope(stored));
		return {rule: response, mode_report: await this.modeReportFor(stored, canListDm(actor.acls))};
	}

	async updateRule(
		ruleId: bigint,
		body: UpdateVoiceQosRuleRequest,
		actor: VoiceQosAdminActor,
	): Promise<SaveVoiceQosRuleResponse> {
		const existing = await this.deps.rules.get(ruleId);
		if (existing === null) throw new UnknownVoiceQosRuleError();
		if (!canListDm(actor.acls)) await this.refuseDmScopes([existing]);
		if (existing.version !== body.version) throw new VoiceQosRuleVersionConflictError();
		const draft: RuleDraft = {
			subject: body.subject ?? existing.subject,
			scope: body.scope ?? existing.scope,
			effect: body.effect ?? existing.effect,
			fields: body.fields ?? {...existing.fields, deny: existing.fields.deny ? [...existing.fields.deny] : undefined},
			cap_class: body.cap_class === undefined ? existing.cap_class : body.cap_class,
			exempt_caps: body.exempt_caps === undefined ? [...existing.exempt_caps] : body.exempt_caps,
			bypass_community: body.bypass_community === undefined ? [...existing.bypass_community] : body.bypass_community,
			mode: body.mode ?? existing.mode,
			note: body.note === undefined ? existing.note : body.note,
			public_reason: body.public_reason ?? existing.public_reason,
			expires_at: body.expires_at === undefined ? existing.expires_at : body.expires_at,
		};
		const rule = await this.normalize(draft, actor.acls);
		if (!canListDm(actor.acls)) await this.refuseDmScopes([rule]);
		const now = this.now();
		const next = reviseVoiceQosStoredRule(existing, rule, actor.adminUserId, now);
		if (!(await this.deps.rules.update(next, body.version))) throw new VoiceQosRuleVersionConflictError();
		const before = voiceQosAdminRuleResponse(existing, now);
		const after = voiceQosAdminRuleResponse(next, now);
		await this.audit(actor, 'voice_qos_rule', ruleId, 'update_voice_qos_rule', {
			subject: targetLabel(next.subject),
			scope: targetLabel(next.scope),
			effect: next.effect,
			version: next.version,
			changed: changedKeys(before, after).join(','),
			before: JSON.stringify(before),
			after: JSON.stringify(after),
		});
		await this.publishBoth(existing, next);
		return {rule: after, mode_report: await this.modeReportFor(next, canListDm(actor.acls))};
	}

	async deleteRule(ruleId: bigint, version: number, actor: VoiceQosAdminActor): Promise<DeleteVoiceQosRuleResponse> {
		const existing = await this.deps.rules.get(ruleId);
		if (existing === null) throw new UnknownVoiceQosRuleError();
		if (!canListDm(actor.acls)) await this.refuseDmScopes([existing]);
		if (existing.version !== version) throw new VoiceQosRuleVersionConflictError();
		if (!(await this.deps.rules.delete(ruleId, version))) {
			if ((await this.deps.rules.get(ruleId)) === null) throw new UnknownVoiceQosRuleError();
			throw new VoiceQosRuleVersionConflictError();
		}
		const before = voiceQosAdminRuleResponse(existing, this.now());
		await this.audit(actor, 'voice_qos_rule', ruleId, 'delete_voice_qos_rule', {
			subject: targetLabel(existing.subject),
			scope: targetLabel(existing.scope),
			effect: existing.effect,
			version: existing.version,
			before: JSON.stringify(before),
		});
		await this.deps.publisher.ruleWritten(voiceQosRuleScope(existing));
		return {deleted: true, rule: before};
	}

	async previewRule(body: PreviewVoiceQosRuleRequest, acls: ReadonlySet<string>): Promise<PreviewVoiceQosRuleResponse> {
		if (body.rule === undefined && body.replaces_rule_id === undefined) {
			throw InputValidationError.create('rule', 'Send a rule, a rule ID to take out, or both');
		}
		const replaced =
			body.replaces_rule_id === undefined ? null : await this.deps.rules.get(BigInt(body.replaces_rule_id));
		if (body.replaces_rule_id !== undefined && replaced === null) throw new UnknownVoiceQosRuleError();
		const proposed = body.rule === undefined ? null : await this.normalize(body.rule, acls);
		const now = this.now();
		const current = (await this.deps.rules.listAll()).filter((rule) => isVoiceQosRuleActive(rule, now));
		const candidate = current.filter((rule) => rule.rule_id !== replaced?.rule_id);
		if (proposed !== null) {
			candidate.push({
				...buildVoiceQosStoredRule(BigInt(replaced?.rule_id ?? '0'), proposed, null, now),
				version: (replaced?.version ?? 0) + 1,
			});
		}
		const targets = [proposed, replaced].filter((rule): rule is VoiceQosNormalizedRule | VoiceQosStoredRule => {
			return rule !== null;
		});
		const includeDm = canListDm(acls);
		if (!includeDm) await this.refuseDmScopes(targets);
		const {sessions, nodes} = await this.sessionsMatching(targets, includeDm);
		const contexts = new Map<string, VoiceQosSessionContext>();
		for (const session of sessions) {
			if (session.channel_id === null) continue;
			contexts.set(`${session.room}\u0000${session.user_id}`, {
				user_id: session.user_id,
				guild_id: session.guild_id,
				channel_id: session.channel_id,
			});
		}
		const changes = new Map<string, Array<VoiceQosFieldDiff>>();
		await mapBounded([...contexts.entries()], PREVIEW_RESOLVE_CONCURRENCY, async ([key, context]) => {
			const inputs = await this.deps.resolver.inputs(context);
			const diff = diffVoiceQosResolutions(
				this.deps.resolver.resolve(inputs, current),
				this.deps.resolver.resolve(inputs, candidate),
			);
			if (diff.length > 0) changes.set(key, diff);
		});
		const diffs: PreviewVoiceQosRuleResponse['diffs'] = [];
		const users = new Set<string>();
		let affected = 0;
		for (const session of sessions) {
			const diff = changes.get(`${session.room}\u0000${session.user_id}`);
			if (diff === undefined) continue;
			affected += 1;
			users.add(session.user_id);
			if (diffs.length < VOICE_QOS_PREVIEW_DIFFS_MAX) {
				diffs.push({server_id: session.server_id, room: session.room, user_id: session.user_id, changes: diff});
			}
		}
		const modeSource = proposed ?? replaced;
		return {
			affected_sessions: affected,
			affected_users: users.size,
			diffs,
			truncated: affected > diffs.length,
			nodes,
			mode_report:
				modeSource === null
					? voiceQosModeReport('observe', [])
					: await this.modeReportFor(modeSource, includeDm, new Set(sessions.map((session) => session.server_id))),
		};
	}

	async resolve(query: ResolveVoiceQosQuery): Promise<ResolveVoiceQosResponse> {
		const channelId = query.channel_id.toString();
		const guildId = query.guild_id?.toString() ?? null;
		const channel = await this.deps.channels.guildOfChannel(channelId);
		if (channel.exists && channel.guildId !== guildId) {
			throw InputValidationError.create(
				'guild_id',
				channel.guildId === null ? 'The channel is a direct message call' : 'Send the guild ID of this channel',
			);
		}
		const context = {user_id: query.user_id.toString(), guild_id: guildId, channel_id: channelId};
		const now = this.now();
		const rules = (await this.deps.rules.listAll()).filter((rule) => isVoiceQosRuleActive(rule, now));
		const resolution = this.deps.resolver.resolve(await this.deps.resolver.inputs(context), rules);
		return {
			effective: voiceQosEffectiveFields(resolution),
			tier: resolution.tier,
			labels: [...resolution.labels],
			mode: resolution.mode,
			valid_until: resolution.valid_until === null ? null : new Date(resolution.valid_until).toISOString(),
			trace: voiceQosExplainTrace(resolution),
			matched_rule_ids: [...new Set([...resolution.explain.matched_rule_ids, ...resolution.explain.observe_rule_ids])],
		};
	}

	async getProfile(): Promise<VoiceQosProfileResponse> {
		return {profile: await this.deps.profiles.get()};
	}

	async putProfile(body: PutVoiceQosProfileRequest, actor: VoiceQosAdminActor): Promise<VoiceQosProfileResponse> {
		const before = await this.deps.profiles.get();
		const after = await this.deps.profiles.replace(body);
		await this.audit(actor, 'voice_qos_profile', 0n, 'update_voice_qos_profile', {
			changed: changedKeys(before, after).join(','),
			before: JSON.stringify(before),
			after: JSON.stringify(after),
		});
		return {profile: after};
	}

	async listLiveRooms(query: ListVoiceQosLiveRoomsQuery, includeDm: boolean): Promise<ListVoiceQosLiveRoomsResponse> {
		const nodeQuery: VoiceQosSessionsQuery = {include_dm: includeDm};
		if (query.tier !== undefined) nodeQuery.tier = query.tier;
		if (query.min_class !== undefined) nodeQuery.min_class = query.min_class;
		let nodes = (await this.deps.nodes.list()).filter(
			(node) => query.server_id === undefined || node.serverId === query.server_id,
		);
		if (query.channel_id !== undefined) {
			const channelId = query.channel_id.toString();
			const channel = await this.deps.channels.guildOfChannel(channelId);
			if (!channel.exists) throw new UnknownChannelError();
			const guildId = channel.guildId;
			if (query.guild_id !== undefined && query.guild_id.toString() !== guildId) {
				throw InputValidationError.create(
					'guild_id',
					guildId === null ? 'The channel is a direct message call' : 'Send the guild ID of this channel',
				);
			}
			if (guildId === null && !includeDm) throw new MissingACLError(AdminACLs.VOICE_QOS_DM_LIST);
			nodeQuery.room = voiceQosRoomName(guildId, channelId);
			const owner = await this.deps.nodes.roomNode(nodeQuery.room);
			if (owner !== null) nodes = nodes.filter((node) => node.serverId === owner.serverId);
		} else if (query.guild_id !== undefined) {
			nodeQuery.guild_prefix = query.guild_id.toString();
		}
		const {sessions, statuses} = await this.collectSessions(nodes, nodeQuery);
		const rooms = aggregateVoiceQosRooms(sessions.filter((session) => includeDm || !session.dm)).filter(
			(room) => query.cursor === undefined || roomKey(room) > query.cursor,
		);
		const page = rooms.slice(0, query.limit);
		const last = page[page.length - 1];
		const topologies = await this.topologies(
			page.map((room) => room.room),
			false,
		);
		return {
			rooms: page.map((room) => ({...room, topology: liveTopology(topologies.get(room.room) ?? null)})),
			next_cursor: rooms.length > query.limit && last !== undefined ? roomKey(last) : null,
			nodes: statuses,
		};
	}

	async getLiveRoom(room: string): Promise<VoiceQosLiveSessionsResponse> {
		const owner = await this.deps.nodes.roomNode(room);
		const nodes = owner === null ? await this.deps.nodes.list() : [owner];
		const {sessions, statuses} = await this.collectSessions(nodes, {room, include_dm: room.startsWith(DM_ROOM_PREFIX)});
		const topologies = await this.topologies([room], true);
		return {
			sessions: withOwners(
				sessions.filter((session) => session.room === room),
				topologies,
			),
			topology: liveTopology(topologies.get(room) ?? null),
			nodes: statuses,
		};
	}

	async getLiveUser(userId: bigint, includeDm: boolean): Promise<VoiceQosLiveUserSessionsResponse> {
		const id = userId.toString();
		const {sessions, statuses} = await this.collectSessions(await this.deps.nodes.list(), {
			user_id: id,
			include_dm: true,
		});
		const own = sessions.filter((session) => session.user_id === id);
		const visible = own.filter((session) => includeDm || !session.dm);
		const topologies = await this.topologies(
			visible.map((session) => session.room),
			true,
		);
		return {
			sessions: withOwners(visible, topologies),
			nodes: statuses,
			hidden_dm_sessions: own.length - visible.length,
		};
	}

	async listPremiumStreams(includeDm: boolean): Promise<ListVoiceQosPremiumStreamsResponse> {
		const {sessions, statuses} = await this.collectSessions(await this.deps.nodes.list(), {include_dm: includeDm});
		return {
			streams: voiceQosPremiumStreams(sessions.filter((session) => includeDm || !session.dm)),
			nodes: statuses,
		};
	}

	async actOnLiveUser(
		userId: bigint,
		body: VoiceQosLiveActionRequest,
		actor: VoiceQosAdminActor,
		includeDm: boolean,
	): Promise<VoiceQosLiveActionResponse> {
		if (body.room !== undefined && voiceQosRoomLocation(body.room).dm && !includeDm) {
			throw new MissingACLError(AdminACLs.VOICE_QOS_DM_LIST);
		}
		const id = userId.toString();
		const {sessions, statuses} = await this.collectSessions(await this.deps.nodes.list(), {
			user_id: id,
			include_dm: true,
			...(body.room !== undefined && {room: body.room}),
		});
		const targets = new Map<string, {node: VoiceQosNodeRef; room: string}>();
		const hiddenRooms = new Set<string>();
		for (const session of sessions) {
			if (session.user_id !== id || (body.room !== undefined && session.room !== body.room)) continue;
			if (!includeDm && session.dm) {
				hiddenRooms.add(session.room);
				continue;
			}
			targets.set(`${session.server_id}\u0000${session.room}`, {
				node: {regionId: session.region_id, serverId: session.server_id},
				room: session.room,
			});
		}
		const results = await Promise.all(
			[...targets.values()].map(async ({node, room}) => {
				const call = await this.deps.nodes.action(node, {
					actionId: randomUUID(),
					room,
					userId: id,
					action: body.action,
				});
				const status = nodeStatus(node, call);
				return {server_id: node.serverId, room, status: status.status, error: status.error};
			}),
		);
		await this.audit(
			actor,
			'user',
			userId,
			body.action === 'reset_strikes' ? 'reset_voice_qos_strikes' : 'clear_voice_qos_ladder',
			{
				room: body.room,
				rooms: results.length,
				applied: results.filter((result) => result.status === 'ok').length,
				unreachable_nodes: statuses.filter((status) => status.status !== 'ok').length,
				include_dm: includeDm,
				hidden_dm_rooms: hiddenRooms.size,
			},
		);
		return {results, nodes: statuses, hidden_dm_rooms: hiddenRooms.size};
	}

	async validateEventsQuery(query: ListVoiceQosEventsQuery, canListDm: boolean): Promise<VoiceQosEventsTarget> {
		const given = [query.user_id, query.guild_id, query.channel_id].filter((value) => value !== undefined);
		if (given.length !== 1) {
			throw InputValidationError.create('user_id', 'Send exactly one of user_id, guild_id or channel_id');
		}
		if (query.since !== undefined && Date.parse(query.since) < this.now() - VOICE_QOS_EVENTS_DAYS_MAX * DAY_MS) {
			throw InputValidationError.create('since', 'Events are kept for 30 days');
		}
		if (query.user_id !== undefined) {
			return {
				targetType: 'user',
				targetId: query.user_id,
				userId: query.user_id,
				...(!canListDm && {accept: (event: VoiceQosStoredEvent) => !voiceQosRoomLocation(event.room).dm}),
			};
		}
		if (query.guild_id !== undefined) {
			const guildId = query.guild_id;
			const channel = await this.deps.channels.guildOfChannel(guildId.toString());
			if (channel.exists && channel.guildId === null) return this.dmEventsTarget(guildId, canListDm);
			const prefix = `guild_${guildId}_channel_`;
			return {
				targetType: 'guild',
				targetId: guildId,
				scopeId: guildId,
				accept: (event) => event.room.startsWith(prefix),
			};
		}
		const channelId = query.channel_id!;
		const channel = await this.deps.channels.guildOfChannel(channelId.toString());
		if (!channel.exists) throw new UnknownChannelError();
		if (channel.guildId === null) return this.dmEventsTarget(channelId, canListDm);
		const room = voiceQosRoomName(channel.guildId, channelId.toString());
		return {
			targetType: 'channel',
			targetId: channelId,
			scopeId: BigInt(channel.guildId),
			accept: (event) => event.room === room,
		};
	}

	private dmEventsTarget(channelId: bigint, canListDm: boolean): VoiceQosEventsTarget {
		if (!canListDm) throw new MissingACLError(AdminACLs.VOICE_QOS_DM_LIST);
		const room = voiceQosRoomName(null, channelId.toString());
		return {targetType: 'channel', targetId: channelId, scopeId: channelId, accept: (event) => event.room === room};
	}

	async listEvents(query: ListVoiceQosEventsQuery, target: VoiceQosEventsTarget): Promise<ListVoiceQosEventsResponse> {
		const until = this.now();
		const accept = target.accept;
		const window: VoiceQosAdminEventQuery = {
			since: query.since === undefined ? until - DAY_MS : Date.parse(query.since),
			until,
			limit: query.limit,
			...(accept !== undefined && {accept}),
		};
		const events =
			target.userId !== undefined
				? await this.deps.events.listByUser(target.userId, window)
				: await this.deps.events.listByScope(target.scopeId!, window);
		return {events: events.sort((left, right) => left.at - right.at || left.seq - right.seq)};
	}

	async listNodes(): Promise<ListVoiceQosNodesResponse> {
		const [nodes, drift] = await Promise.all([this.deps.nodes.list(), this.deps.nodes.drift()]);
		return {nodes: await Promise.all(nodes.map((node) => this.describeNode(node, drift)))};
	}

	async getSummary(): Promise<VoiceQosSummaryResponse> {
		const [{nodes}, rules, outbox] = await Promise.all([
			this.listNodes(),
			this.deps.rules.listAll(),
			this.deps.nodes.outboxDepth(),
		]);
		const now = this.now();
		const add = (into: Record<string, number>, from: Readonly<Record<string, number>>) => {
			for (const [key, value] of Object.entries(from)) into[key] = (into[key] ?? 0) + value;
		};
		const byMode: Record<string, number> = {};
		const byTier: Record<string, number> = {};
		const byClass: Record<string, number> = {};
		const byLevel: Record<string, number> = {};
		for (const node of nodes) {
			if (node.mode !== null) byMode[node.mode] = (byMode[node.mode] ?? 0) + 1;
			add(byTier, node.sessions_by_tier);
			add(byClass, node.sessions_by_class);
			add(byLevel, node.sources_by_level);
		}
		return {
			nodes_total: nodes.length,
			nodes_reachable: nodes.filter((node) => node.status === 'ok').length,
			nodes_by_mode: byMode,
			frozen_nodes: nodes.filter((node) => node.frozen_by !== null).length,
			local_freezes: nodes.filter((node) => node.frozen_by === 'local').length,
			nodes_out_of_step: nodes.filter((node) => node.policy_in_step === false).length,
			sessions_by_tier: byTier,
			sessions_by_class: byClass,
			sources_by_level: byLevel,
			drift_sessions: nodes.reduce((sum, node) => sum + (node.drift_sessions ?? 0), 0),
			outbox_depth: outbox,
			active_rules: rules.filter((rule) => isVoiceQosRuleActive(rule, now)).length,
		};
	}

	async updateNode(
		serverId: string,
		body: UpdateVoiceQosNodeRequest,
		actor: VoiceQosAdminActor,
	): Promise<UpdateVoiceQosNodeResponse> {
		const node = await this.findNode(serverId);
		const current = await this.deps.nodePolicies.get(node);
		const {before, after} = await this.deps.nodePolicies.set(node, voiceQosNodePolicyPatch(current, body));
		const {version: _beforeVersion, ...beforeResponse} = voiceQosNodePolicyResponse(before);
		const {version: _afterVersion, ...afterResponse} = voiceQosNodePolicyResponse(after);
		await this.audit(actor, 'voice_qos_node', 0n, 'update_voice_qos_node', {
			server_id: serverId,
			region_id: node.regionId,
			changed: changedKeys(beforeResponse, afterResponse).join(','),
			before: JSON.stringify(beforeResponse),
			after: JSON.stringify(afterResponse),
		});
		return {node: await this.describeNode(node, await this.deps.nodes.drift())};
	}

	async reconcile(body: ReconcileVoiceQosRequest, actor: VoiceQosAdminActor): Promise<ReconcileVoiceQosResponse> {
		const separator = body.scope.indexOf(':');
		const kind = separator === -1 ? body.scope : body.scope.slice(0, separator);
		const id = separator === -1 ? '' : body.scope.slice(separator + 1);
		let scope: VoiceQosAdminReconcileScope;
		switch (kind) {
			case 'node':
				scope = {kind: 'node', node: await this.findNode(id)};
				break;
			case 'user':
				scope = {kind: 'user', userId: id};
				break;
			case 'guild':
				scope = {kind: 'guild', guildId: id};
				break;
			case 'channel': {
				const channel = await this.deps.channels.guildOfChannel(id);
				if (!channel.exists) throw new UnknownChannelError();
				if (channel.guildId === null && !canListDm(actor.acls)) {
					throw new MissingACLError(AdminACLs.VOICE_QOS_DM_LIST);
				}
				scope = {kind: 'channel', channelId: id, guildId: channel.guildId, channelEdit: false};
				break;
			}
			default:
				scope = {kind: 'everyone', direction: 'unknown'};
		}
		const queued = await this.deps.publisher.reconcile(scope);
		await this.audit(actor, 'voice_qos_node', 0n, 'reconcile_voice_qos', {scope: body.scope, queued});
		return {scope: body.scope, queued};
	}

	private async findNode(serverId: string): Promise<VoiceQosNodeRef> {
		const node = (await this.deps.nodes.list()).find((candidate) => candidate.serverId === serverId);
		if (node === undefined) throw new UnknownVoiceServerError();
		return node;
	}

	private async nodeSummary(
		node: VoiceQosNodeRef,
	): Promise<{status: VoiceQosNodeStatusResponse; summary: VoiceQosSummary | null}> {
		const capability = await this.deps.nodes.capability(node);
		if (capability !== 'supported') return {status: capabilityStatus(node, capability), summary: null};
		const call = await this.deps.nodes.summary(node);
		return {status: nodeStatus(node, call), summary: call.status === 'ok' ? call.value : null};
	}

	private async describeNode(
		node: VoiceQosNodeRef,
		drift: ReadonlyMap<string, VoiceQosNodeDrift>,
	): Promise<VoiceQosNodeResponse> {
		const [{status, summary}, stored] = await Promise.all([this.nodeSummary(node), this.deps.nodePolicies.get(node)]);
		const applied = summary?.node_policy ?? null;
		const nodeDrift = drift.get(node.serverId) ?? null;
		return {
			server_id: node.serverId,
			region_id: node.regionId,
			status: status.status,
			error: status.error,
			capabilities: [...(summary?.capabilities ?? [])],
			mode: summary?.mode ?? null,
			env_mode: summary?.env_mode ?? null,
			frozen_by: summary?.frozen_by ?? null,
			node_digest: summary?.node_digest ?? null,
			applied_policy: applied,
			policy_in_step:
				applied === null || stored === null
					? null
					: compareVoiceQosVersion(voiceQosVersionOf(applied.version), stored.nv) === 0,
			bounds: summary?.bounds ?? null,
			rooms: summary?.rooms ?? null,
			sessions_by_tier: {...(summary?.sessions_by_tier ?? {})},
			sessions_by_class: {...(summary?.sessions_by_class ?? {})},
			sources_by_level: {...(summary?.sources_by_level ?? {})},
			last_event_seq: summary?.last_event_seq ?? null,
			drift_sessions: nodeDrift?.sessions ?? null,
			drift_checked_at: nodeDrift === null ? null : new Date(nodeDrift.at).toISOString(),
			policy: voiceQosNodePolicyResponse(stored),
		};
	}

	private async collectSessions(
		nodes: ReadonlyArray<VoiceQosNodeRef>,
		query: VoiceQosSessionsQuery,
	): Promise<{sessions: Array<VoiceQosLiveSession>; statuses: Array<VoiceQosNodeStatusResponse>}> {
		const perNode = await Promise.all(
			nodes.map(async (node) => {
				const capability = await this.deps.nodes.capability(node);
				if (capability !== 'supported') {
					return {sessions: [] as Array<VoiceQosLiveSession>, status: capabilityStatus(node, capability)};
				}
				const sessions: Array<VoiceQosLiveSession> = [];
				let cursor: string | undefined;
				let last: FluxerVoiceControlResult<unknown> = {status: 'ok', value: null};
				for (let page = 0; page < NODE_SESSION_PAGES_MAX; page++) {
					const call = await this.deps.nodes.sessions(node, {...query, ...(cursor !== undefined && {cursor})});
					last = call;
					if (call.status !== 'ok') break;
					sessions.push(...call.value.sessions.map((session) => locate(node, session)));
					if (call.value.next_cursor === undefined) break;
					cursor = call.value.next_cursor;
				}
				return {sessions, status: nodeStatus(node, last)};
			}),
		);
		return {
			sessions: withoutSatelliteCopies(perNode.flatMap((entry) => entry.sessions)),
			statuses: perNode.map((entry) => entry.status),
		};
	}

	private async topologies(
		rooms: ReadonlyArray<string>,
		withOwners: boolean,
	): Promise<Map<string, VoiceQosAdminRoomTopology | null>> {
		const reader = this.deps.topology;
		const unique = [...new Set(rooms)];
		const read = await Promise.all(
			unique.map(async (room) => (reader === undefined ? null : reader.read(room, withOwners))),
		);
		return new Map(unique.map((room, index) => [room, read[index] ?? null]));
	}

	private async refuseDmScopes(rules: ReadonlyArray<Pick<VoiceQosNormalizedRule, 'scope'>>): Promise<void> {
		const dmChannels = await this.dmChannelsOf(rules);
		if (rules.some((rule) => isDmScoped(rule, dmChannels))) throw new MissingACLError(AdminACLs.VOICE_QOS_DM_LIST);
	}

	private async dmChannelsOf(rules: ReadonlyArray<Pick<VoiceQosNormalizedRule, 'scope'>>): Promise<Set<string>> {
		const channelIds = [
			...new Set(
				rules.flatMap((rule) => (rule.scope.kind === 'channel' && rule.scope.id !== null ? [rule.scope.id] : [])),
			),
		];
		const lookups = await mapBounded(channelIds, CHANNEL_LOOKUP_CONCURRENCY, (channelId) =>
			this.deps.channels.guildOfChannel(channelId),
		);
		return new Set(
			channelIds.filter((_channelId, index) => lookups[index]?.exists === true && lookups[index]?.guildId === null),
		);
	}

	private async sessionsMatching(
		rules: ReadonlyArray<Pick<VoiceQosNormalizedRule, 'subject' | 'scope'>>,
		includeDm: boolean,
	): Promise<{sessions: Array<VoiceQosLiveSession>; nodes: Array<VoiceQosNodeStatusResponse>}> {
		const all = await this.deps.nodes.list();
		const sessions = new Map<string, VoiceQosLiveSession>();
		const statuses = new Map<string, VoiceQosNodeStatusResponse>();
		for (const rule of rules) {
			const query: VoiceQosSessionsQuery = {include_dm: includeDm};
			if (rule.subject.kind === 'user' && rule.subject.id !== null) query.user_id = rule.subject.id;
			if (rule.scope.kind === 'guild' && rule.scope.id !== null) query.guild_prefix = rule.scope.id;
			let nodes: ReadonlyArray<VoiceQosNodeRef> = all;
			if (rule.scope.kind === 'channel' && rule.scope.id !== null) {
				const channel = await this.deps.channels.guildOfChannel(rule.scope.id);
				if (channel.guildId === null && !includeDm) continue;
				query.room = voiceQosRoomName(channel.guildId, rule.scope.id);
				const owner = await this.deps.nodes.roomNode(query.room);
				if (owner !== null) nodes = all.filter((node) => node.serverId === owner.serverId);
			}
			const page = await this.collectSessions(nodes, query);
			for (const status of page.statuses) statuses.set(status.server_id, status);
			for (const session of page.sessions) {
				if (session.dm && !includeDm) continue;
				if (query.guild_prefix !== undefined && session.guild_id !== query.guild_prefix) continue;
				if (query.room !== undefined && session.room !== query.room) continue;
				if (query.user_id !== undefined && session.user_id !== query.user_id) continue;
				sessions.set(`${session.server_id}\u0000${session.connection_id}`, session);
			}
		}
		return {sessions: [...sessions.values()], nodes: [...statuses.values()]};
	}

	private async modeReportFor(
		rule: Pick<VoiceQosNormalizedRule, 'subject' | 'scope' | 'mode'>,
		includeDm: boolean,
		hosting?: ReadonlySet<string>,
	): Promise<VoiceQosModeReport> {
		const nodes = await this.deps.nodes.list();
		const summaries = await Promise.all(
			nodes.map(async (node) => ({node, summary: (await this.nodeSummary(node)).summary})),
		);
		const hosts =
			hosting ??
			(rule.subject.kind === 'everyone' && rule.scope.kind === 'global'
				? new Set(
						summaries.filter(({summary}) => summary !== null && hostsSessions(summary)).map(({node}) => node.serverId),
					)
				: new Set((await this.sessionsMatching([rule], includeDm)).sessions.map((session) => session.server_id)));
		const entries: Array<VoiceQosModeEntry> = [];
		for (const {node, summary} of summaries) {
			if (summary === null) continue;
			entries.push({
				server_id: node.serverId,
				mode: summary.mode,
				frozen_by: summary.frozen_by,
				hosts_targets: hosts.has(node.serverId),
			});
		}
		return voiceQosModeReport(rule.mode, entries);
	}

	private async publishBoth(before: VoiceQosStoredRule, after: VoiceQosStoredRule): Promise<void> {
		const first = voiceQosRuleScope(before);
		const second = voiceQosRuleScope(after);
		await this.deps.publisher.ruleWritten(first);
		if (!sameScope(first, second)) await this.deps.publisher.ruleWritten(second);
	}

	private async audit(
		actor: VoiceQosAdminActor,
		targetType: string,
		targetId: bigint,
		action: string,
		metadata: Record<string, string | number | boolean | undefined>,
	): Promise<void> {
		const entries = new Map<string, string>();
		for (const [key, value] of Object.entries(metadata)) {
			if (value !== undefined) entries.set(key, String(value));
		}
		await this.deps.auditService.createAuditLog({
			adminUserId: actor.adminUserId,
			targetType,
			targetId,
			action,
			auditLogReason: actor.auditLogReason,
			metadata: entries,
		});
	}
}

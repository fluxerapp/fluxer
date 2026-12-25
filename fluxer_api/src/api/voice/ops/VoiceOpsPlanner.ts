// SPDX-License-Identifier: AGPL-3.0-or-later

import {compareText} from '@app/api/utils/StringComparison';
import {
	rankVoiceNodes,
	type VoiceOpsNodeScore,
	type VoiceOpsNodeView,
	type VoiceOpsPinTarget,
	type VoiceOpsReservation,
	type VoiceOpsRoomLoad,
	type VoiceOpsScoreContext,
	voiceOpsUtilisationAfter,
} from '@app/api/voice/ops/VoiceOpsScoring';
import type {
	VoiceOpsFleetParticipant,
	VoiceOpsFleetRoom,
	VoiceOpsResolution,
} from '@app/api/voice/ops/VoiceOpsSelector';
import {
	VOICE_OPS_BAND_DEFAULT,
	VOICE_OPS_MAX_MOVES_DEFAULT,
	VOICE_OPS_PACE_MAXIMA,
	type VoiceOpsGranularity,
	type VoiceOpsJobKind,
	type VoiceOpsLegacyMode,
	type VoiceOpsPace,
	type VoiceOpsWeights,
} from '@fluxer/constants/src/VoiceOpsConstants';
import type {VoiceOpsScope, VoiceOpsTarget} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';

const VOICE_OPS_ROOM_MIN_AGE_MS = 2 * 60 * 1000;
const VOICE_OPS_ROOM_MOVE_COOLDOWN_MS = 15 * 60 * 1000;
const VOICE_OPS_GUILD_MOVE_COOLDOWN_MS = 2 * 60 * 1000;
const VOICE_OPS_MOVE_BACK_COOLDOWN_MS = 60 * 60 * 1000;
const VOICE_OPS_TARGETS_PER_ROOM = 3;
const VOICE_OPS_LINK_BUDGET_BPS = 800_000_000;
const VOICE_OPS_LINK_SHARE_PERCENT = 25;
const ROOM_SETUP_SECONDS = 3;
const CRITICAL_CLASS = 4;
const PRIORITY_CLASS = 3;
const FIBRE_KM_PER_MS = 200;

export interface VoiceOpsBandSpec {
	high: number;
	low: number;
	spread: number;
}

export interface VoiceOpsPlanSpec {
	kind: VoiceOpsJobKind;
	jobId: string;
	granularity: VoiceOpsGranularity;
	target: VoiceOpsTarget | null;
	scope: VoiceOpsScope | null;
	band: VoiceOpsBandSpec;
	maxMoves: number;
	legacy: VoiceOpsLegacyMode;
	deadlineMs: number | null;
	drainSource: string | null;
	allowLowerBounds: boolean;
	allowModeChange: boolean;
	canaryJob: boolean;
	weights: VoiceOpsWeights;
	pace: VoiceOpsPace;
	pinsFor: (room: VoiceOpsFleetRoom) => {require: Array<VoiceOpsPinTarget>; prefer: Array<VoiceOpsPinTarget>};
	stageRooms: ReadonlySet<string>;
}

export interface VoiceOpsPlanFleet {
	nodes: ReadonlyArray<VoiceOpsNodeView>;
	rooms: ReadonlyArray<VoiceOpsFleetRoom>;
	guildMovedAtMs: ReadonlyMap<string, number>;
	fleetBuild: string | null;
	nowMs: number;
}

type VoiceOpsPlannedKind = 'move' | 'span' | 'collapse';

export interface VoiceOpsPlannedTarget {
	serverId: string;
	regionId: string;
	score: number;
}

export interface VoiceOpsPlannedRoom {
	room: string;
	guildId: string | null;
	dm: boolean;
	source: string;
	sourceRegion: string;
	kind: VoiceOpsPlannedKind;
	targets: Array<VoiceOpsPlannedTarget>;
	participants: Array<string> | null;
	handHome: boolean;
	seamless: number;
	legacy: number;
	egressBps: number;
	ingressBps: number;
	crossRegion: boolean;
	addedDelayMs: number;
}

export type VoiceOpsPlanWarning =
	| {code: 'legacy_participants'; room: string; count: number; media_stops: boolean}
	| {code: 'observe_target'; room: string; target: string}
	| {code: 'persistent_span'; room: string}
	| {code: 'dm_calls'; count: number}
	| {code: 'dm_calls_left_out'; count: number}
	| {code: 'cross_region'; room: string; from: string; to: string; added_ms: number}
	| {code: 'link_capacity'; room: string; ingress_bps: number}
	| {code: 'deadline_risk'; expected_s: number; deadline_s: number};

type VoiceOpsSkipReason =
	| 'locked'
	| 'too_new'
	| 'recently_moved'
	| 'guild_cooldown'
	| 'critical'
	| 'no_target'
	| 'link_capacity'
	| 'legacy_skip'
	| 'stage_room'
	| 'split_room';

export interface VoiceOpsPlan {
	rooms: Array<VoiceOpsPlannedRoom>;
	skipped: Array<{room: string; reason: VoiceOpsSkipReason}>;
	warnings: Array<VoiceOpsPlanWarning>;
	perTarget: Record<string, {rooms: number; sessions: number}>;
	clients: {seamless: number; legacy: number};
	classMix: Record<string, number>;
	linkBps: number;
	expectedSeconds: number;
	pace: VoiceOpsPace;
}

export function voiceOpsBand(band: Partial<VoiceOpsBandSpec> | undefined): VoiceOpsBandSpec {
	return {
		high: band?.high ?? VOICE_OPS_BAND_DEFAULT.high,
		low: band?.low ?? VOICE_OPS_BAND_DEFAULT.low,
		spread: band?.spread ?? VOICE_OPS_BAND_DEFAULT.spread,
	};
}

export function voiceOpsMaxMoves(maxMoves: number | undefined): number {
	return maxMoves ?? VOICE_OPS_MAX_MOVES_DEFAULT;
}

function targetSet(
	target: VoiceOpsTarget | null,
	nodes: ReadonlyArray<VoiceOpsNodeView>,
	scope: VoiceOpsScope | null,
): {servers: Set<string> | null; allowCrossRegion: boolean} {
	const inScope = (node: VoiceOpsNodeView) =>
		(scope?.regions === undefined || scope.regions.includes(node.regionId)) &&
		(scope?.pools === undefined || scope.pools.some((pool) => node.labels.includes(pool)));
	if (target === null || 'auto' in target) {
		const scoped = scope === null ? null : new Set(nodes.filter(inScope).map((node) => node.serverId));
		return {
			servers: scoped,
			allowCrossRegion: target !== null && 'auto' in target ? target.allow_cross_region === true : false,
		};
	}
	if ('nodes' in target) return {servers: new Set(target.nodes), allowCrossRegion: true};
	if ('pool' in target) {
		return {
			servers: new Set(nodes.filter((node) => node.labels.includes(target.pool)).map((node) => node.serverId)),
			allowCrossRegion: true,
		};
	}
	return {
		servers: new Set(nodes.filter((node) => node.regionId === target.region).map((node) => node.serverId)),
		allowCrossRegion: true,
	};
}

function roomLoad(
	room: VoiceOpsFleetRoom,
	participants: ReadonlyArray<VoiceOpsFleetParticipant> | null,
	source: VoiceOpsNodeView | undefined,
	fleetBuild: string | null,
): VoiceOpsRoomLoad {
	const share = participants === null || room.sessions === 0 ? 1 : participants.length / room.sessions;
	return {
		room: room.room,
		guildId: room.guildId,
		sessions: participants?.length ?? room.sessions,
		egressBps: Math.ceil(room.egressBps * share),
		ingressBps: Math.ceil(room.ingressBps * share),
		maxClass: participants === null ? room.maxClass : Math.max(0, ...participants.map((p) => p.class)),
		qosActive: room.qosActive,
		sourceServerId: source?.serverId ?? room.home,
		sourceRegionId: source?.regionId ?? room.homeRegion,
		sourceBuild: source?.build ?? fleetBuild,
		sourceQos: source?.qos ?? null,
		latitude: source?.latitude ?? null,
		longitude: source?.longitude ?? null,
	};
}

function addReservation(map: Map<string, VoiceOpsReservation>, serverId: string, load: VoiceOpsRoomLoad, sign: 1 | -1) {
	const current = map.get(serverId) ?? {sessions: 0, egressBps: 0, ingressBps: 0};
	map.set(serverId, {
		sessions: current.sessions + sign * load.sessions,
		egressBps: current.egressBps + sign * load.egressBps,
		ingressBps: current.ingressBps + sign * load.ingressBps,
	});
}

function percentLoad(node: VoiceOpsNodeView, reservation: VoiceOpsReservation | undefined): number {
	const utilisation = voiceOpsUtilisationAfter(node, null, reservation);
	return utilisation === null ? 0 : utilisation * 100;
}

function roomCost(room: VoiceOpsFleetRoom): number {
	return room.sessions + 4 * room.legacy + 8 * room.screens;
}

export function orderVoiceOpsParticipants(
	participants: ReadonlyArray<VoiceOpsFleetParticipant>,
	crossRegion: boolean,
): Array<VoiceOpsFleetParticipant> {
	const rank = (participant: VoiceOpsFleetParticipant) => {
		if (participant.legacy === true) return 3;
		if (participant.screen) return 2;
		if (participant.camera) return 1;
		return 0;
	};
	return [...participants].sort((left, right) => {
		if (crossRegion && rank(left) !== 3 && rank(right) !== 3 && left.talkBps !== right.talkBps) {
			return right.talkBps - left.talkBps;
		}
		return rank(left) - rank(right) || compareText(left.conn, right.conn);
	});
}

function evacuationOrder(left: VoiceOpsFleetRoom, right: VoiceOpsFleetRoom): number {
	const leftPriority = left.maxClass >= PRIORITY_CLASS ? 0 : 1;
	const rightPriority = right.maxClass >= PRIORITY_CLASS ? 0 : 1;
	return leftPriority - rightPriority || right.egressBps - left.egressBps || compareText(left.room, right.room);
}

function distanceKm(a: VoiceOpsNodeView | undefined, b: VoiceOpsNodeView | undefined): number {
	if (a?.latitude == null || a.longitude == null || b?.latitude == null || b.longitude == null) return 0;
	const rad = Math.PI / 180;
	const dLat = (b.latitude - a.latitude) * rad;
	const dLon = (b.longitude - a.longitude) * rad;
	const h = Math.sin(dLat / 2) ** 2 + Math.cos(a.latitude * rad) * Math.cos(b.latitude * rad) * Math.sin(dLon / 2) ** 2;
	return 2 * 6371 * Math.asin(Math.min(1, Math.sqrt(h)));
}

interface Planning {
	spec: VoiceOpsPlanSpec;
	fleet: VoiceOpsPlanFleet;
	nodes: Map<string, VoiceOpsNodeView>;
	reservations: Map<string, VoiceOpsReservation>;
	guildRooms: Map<string, Map<string, number>>;
	plan: VoiceOpsPlan;
}

function guildRoomIndex(rooms: ReadonlyArray<VoiceOpsFleetRoom>): Map<string, Map<string, number>> {
	const index = new Map<string, Map<string, number>>();
	for (const room of rooms) {
		if (room.guildId === null) continue;
		const perNode = index.get(room.guildId) ?? new Map<string, number>();
		for (const serverId of room.nodes) perNode.set(serverId, (perNode.get(serverId) ?? 0) + 1);
		index.set(room.guildId, perNode);
	}
	return index;
}

function scoreContext(
	planning: Planning,
	room: VoiceOpsFleetRoom,
	servers: Set<string> | null,
	allowCrossRegion: boolean,
	purpose: VoiceOpsScoreContext['purpose'],
	regionId: string | null,
): Omit<VoiceOpsScoreContext, 'bandFloor'> {
	const {spec} = planning;
	const pins = spec.pinsFor(room);
	const perNode = room.guildId === null ? undefined : planning.guildRooms.get(room.guildId);
	return {
		purpose,
		regionId,
		allowCrossRegion,
		seamless: true,
		allowLegacyOnlyTargets: spec.legacy === 'rejoin',
		requirePins: pins.require,
		preferPins: pins.prefer,
		avoidNodes: null,
		jobTargets: servers,
		canaryJob: spec.canaryJob,
		allowLowerBounds: spec.allowLowerBounds,
		allowModeChange: spec.allowModeChange,
		weights: spec.weights,
		reservations: planning.reservations,
		guildRoomsOn: (serverId) => perNode?.get(serverId) ?? 0,
		fleetBuild: planning.fleet.fleetBuild,
		selectionKey: room.room,
	};
}

function eligibleTargets(scores: ReadonlyArray<VoiceOpsNodeScore>): Array<VoiceOpsPlannedTarget> {
	return scores
		.filter((score) => score.eligible)
		.slice(0, VOICE_OPS_TARGETS_PER_ROOM)
		.map((score) => ({serverId: score.serverId, regionId: score.regionId, score: score.score}));
}

function linkTooBig(load: VoiceOpsRoomLoad): boolean {
	return load.ingressBps * 100 > VOICE_OPS_LINK_BUDGET_BPS * VOICE_OPS_LINK_SHARE_PERCENT;
}

function assign(
	planning: Planning,
	room: VoiceOpsFleetRoom,
	participants: ReadonlyArray<VoiceOpsFleetParticipant> | null,
	source: string,
	targets: Array<VoiceOpsPlannedTarget>,
	kind: VoiceOpsPlannedKind,
): void {
	const {plan, nodes, fleet} = planning;
	const sourceNode = nodes.get(source);
	const load = roomLoad(room, participants, sourceNode, fleet.fleetBuild);
	const best = targets[0]!;
	addReservation(planning.reservations, best.serverId, load, 1);
	addReservation(planning.reservations, source, load, -1);
	const crossRegion = best.regionId !== (sourceNode?.regionId ?? room.homeRegion);
	const addedDelayMs = crossRegion ? Math.round(distanceKm(sourceNode, nodes.get(best.serverId)) / FIBRE_KM_PER_MS) : 0;
	const moving = participants ?? room.participants;
	const legacy = participants === null ? room.legacy : participants.filter((p) => p.legacy === true).length;
	const seamless = (participants?.length ?? room.sessions) - legacy;
	const handHome =
		kind === 'move' ? true : kind === 'span' && best.serverId !== room.home && moving.length * 2 > room.sessions;
	plan.rooms.push({
		room: room.room,
		guildId: room.guildId,
		dm: room.dm,
		source,
		sourceRegion: sourceNode?.regionId ?? room.homeRegion,
		kind,
		targets,
		participants: participants === null ? null : participants.map((participant) => participant.conn),
		handHome,
		seamless,
		legacy,
		egressBps: load.egressBps,
		ingressBps: load.ingressBps,
		crossRegion,
		addedDelayMs,
	});
	if (room.guildId !== null) {
		const perNode = planning.guildRooms.get(room.guildId) ?? new Map<string, number>();
		perNode.set(best.serverId, (perNode.get(best.serverId) ?? 0) + 1);
		planning.guildRooms.set(room.guildId, perNode);
	}
	const per = plan.perTarget[best.serverId] ?? {rooms: 0, sessions: 0};
	plan.perTarget[best.serverId] = {rooms: per.rooms + 1, sessions: per.sessions + load.sessions};
	plan.clients.seamless += seamless;
	plan.clients.legacy += legacy;
	plan.classMix[String(load.maxClass)] = (plan.classMix[String(load.maxClass)] ?? 0) + 1;
	plan.linkBps += load.ingressBps;
	if (legacy > 0) {
		plan.warnings.push({
			code: 'legacy_participants',
			room: room.room,
			count: legacy,
			media_stops: planning.spec.legacy === 'rejoin',
		});
	}
	if (kind === 'span') plan.warnings.push({code: 'persistent_span', room: room.room});
	if (crossRegion) {
		plan.warnings.push({
			code: 'cross_region',
			room: room.room,
			from: sourceNode?.regionId ?? room.homeRegion,
			to: best.regionId,
			added_ms: addedDelayMs,
		});
	}
	const targetNode = nodes.get(best.serverId);
	if (targetNode?.qos?.mode === 'observe' && sourceNode?.qos?.mode === 'enforce') {
		plan.warnings.push({code: 'observe_target', room: room.room, target: best.serverId});
	}
}

function placeRoom(
	planning: Planning,
	room: VoiceOpsFleetRoom,
	participants: ReadonlyArray<VoiceOpsFleetParticipant> | null,
	source: string,
	servers: Set<string> | null,
	allowCrossRegion: boolean,
	purpose: VoiceOpsScoreContext['purpose'],
	kind: VoiceOpsPlannedKind,
): VoiceOpsSkipReason | null {
	const sourceNode = planning.nodes.get(source);
	const load = roomLoad(room, participants, sourceNode, planning.fleet.fleetBuild);
	if (linkTooBig(load)) {
		planning.plan.warnings.push({code: 'link_capacity', room: room.room, ingress_bps: load.ingressBps});
		return 'link_capacity';
	}
	const candidates = [...planning.nodes.values()].filter(
		(node) => node.serverId !== source && (participants !== null || !room.nodes.includes(node.serverId)),
	);
	const context = scoreContext(
		planning,
		room,
		servers,
		allowCrossRegion,
		purpose,
		sourceNode?.regionId ?? room.homeRegion,
	);
	const targets = eligibleTargets(rankVoiceNodes(load, candidates, context));
	if (targets.length === 0) return 'no_target';
	assign(planning, room, participants, source, targets, kind);
	return null;
}

function evacuate(planning: Planning, resolution: VoiceOpsResolution): void {
	const {spec} = planning;
	const source = spec.drainSource!;
	const {servers, allowCrossRegion} = targetSet(
		spec.target ?? {auto: true, allow_cross_region: true},
		[...planning.nodes.values()],
		spec.scope,
	);
	const ordered = resolution.rooms.map((entry) => entry.room).sort(evacuationOrder);
	const unplaced: Array<VoiceOpsFleetRoom> = [];
	for (const room of ordered) {
		if (room.home !== source && room.nodes.includes(source)) {
			const home = planning.nodes.get(room.home);
			planning.plan.rooms.push({
				room: room.room,
				guildId: room.guildId,
				dm: room.dm,
				source,
				sourceRegion: planning.nodes.get(source)?.regionId ?? room.homeRegion,
				kind: 'collapse',
				targets: [{serverId: room.home, regionId: home?.regionId ?? room.homeRegion, score: 0}],
				participants: room.participants.filter((p) => p.owner === source).map((p) => p.conn),
				handHome: false,
				seamless: room.seamless,
				legacy: room.legacy,
				egressBps: room.egressBps,
				ingressBps: room.ingressBps,
				crossRegion: false,
				addedDelayMs: 0,
			});
			continue;
		}
		const skipped = placeRoom(planning, room, null, source, servers, false, 'move', 'move');
		if (skipped === 'no_target' && allowCrossRegion) unplaced.push(room);
		else if (skipped !== null) skipEvacuation(planning, room, source, skipped);
	}
	const tiers = otherRegionTiers(planning, source, servers);
	for (const room of unplaced) {
		let skipped: VoiceOpsSkipReason | null = 'no_target';
		for (const tier of tiers) {
			skipped = placeRoom(planning, room, null, source, tier, true, 'move', 'move');
			if (skipped !== 'no_target') break;
		}
		if (skipped !== null) skipEvacuation(planning, room, source, skipped);
	}
}

function skipEvacuation(planning: Planning, room: VoiceOpsFleetRoom, source: string, reason: VoiceOpsSkipReason): void {
	if (reason !== 'no_target' || !planning.spec.stageRooms.has(room.room)) {
		planning.plan.skipped.push({room: room.room, reason});
		return;
	}
	planning.plan.rooms.push({
		room: room.room,
		guildId: room.guildId,
		dm: room.dm,
		source,
		sourceRegion: planning.nodes.get(source)?.regionId ?? room.homeRegion,
		kind: 'move',
		targets: [],
		participants: room.participants.filter((p) => p.owner === source).map((p) => p.conn),
		handHome: false,
		seamless: room.seamless,
		legacy: room.legacy,
		egressBps: room.egressBps,
		ingressBps: room.ingressBps,
		crossRegion: false,
		addedDelayMs: 0,
	});
}

function otherRegionTiers(planning: Planning, source: string, servers: Set<string> | null): Array<Set<string>> {
	const sourceNode = planning.nodes.get(source);
	const sourceRegion = sourceNode?.regionId ?? null;
	const byRegion = new Map<string, {servers: Set<string>; km: number | null}>();
	for (const node of planning.nodes.values()) {
		if (node.regionId === sourceRegion || (servers !== null && !servers.has(node.serverId))) continue;
		const km = locatedKm(sourceNode, node);
		const entry = byRegion.get(node.regionId) ?? {servers: new Set<string>(), km: null};
		entry.servers.add(node.serverId);
		if (km !== null) entry.km = entry.km === null ? km : Math.min(entry.km, km);
		byRegion.set(node.regionId, entry);
	}
	const located = [...byRegion.entries()]
		.filter(([, entry]) => entry.km !== null)
		.sort(([leftRegion, left], [rightRegion, right]) => left.km! - right.km! || compareText(leftRegion, rightRegion))
		.map(([, entry]) => entry.servers);
	const unlocated = [...byRegion.values()].filter((entry) => entry.km === null).flatMap((entry) => [...entry.servers]);
	return unlocated.length === 0 ? located : [...located, new Set(unlocated)];
}

function locatedKm(a: VoiceOpsNodeView | undefined, b: VoiceOpsNodeView): number | null {
	if (a?.latitude == null || a.longitude == null || b.latitude == null || b.longitude == null) return null;
	return distanceKm(a, b);
}

function moveRooms(planning: Planning, resolution: VoiceOpsResolution): void {
	const {spec} = planning;
	const {servers, allowCrossRegion} = targetSet(spec.target, [...planning.nodes.values()], spec.scope);
	const ordered = [...resolution.rooms].sort((left, right) => evacuationOrder(left.room, right.room));
	for (const {room, participants} of ordered) {
		if (room.locked) {
			planning.plan.skipped.push({room: room.room, reason: 'locked'});
			continue;
		}
		if (spec.legacy === 'skip_room' && room.legacy > 0) {
			planning.plan.skipped.push({room: room.room, reason: 'legacy_skip'});
			continue;
		}
		if (participants !== null && spec.stageRooms.has(room.room)) {
			planning.plan.skipped.push({room: room.room, reason: 'stage_room'});
			continue;
		}
		if (participants === null && room.split) {
			planning.plan.skipped.push({room: room.room, reason: 'split_room'});
			continue;
		}
		if (spec.kind === 'collapse' || (participants === null && targetsSpanMember(spec, room))) {
			collapse(planning, room);
			continue;
		}
		const kind: VoiceOpsPlannedKind = spec.granularity === 'participants' ? 'span' : 'move';
		const source = participants === null ? room.home : (participants[0]?.owner ?? room.home);
		const skipped = placeRoom(planning, room, participants, source, servers, allowCrossRegion, 'move', kind);
		if (skipped !== null) planning.plan.skipped.push({room: room.room, reason: skipped});
	}
}

function targetsSpanMember(spec: VoiceOpsPlanSpec, room: VoiceOpsFleetRoom): boolean {
	return (
		room.nodes.length > 1 &&
		spec.target !== null &&
		'nodes' in spec.target &&
		spec.target.nodes[0] !== undefined &&
		room.nodes.includes(spec.target.nodes[0])
	);
}

function gatherNode(planning: Planning, room: VoiceOpsFleetRoom): string | null {
	const owned = new Map<string, number>();
	for (const participant of room.participants) {
		owned.set(participant.owner, (owned.get(participant.owner) ?? 0) + 1);
	}
	let best: string | null = null;
	for (const serverId of [room.home, ...[...room.nodes].sort(compareText)]) {
		if (planning.nodes.get(serverId)?.up !== true) continue;
		if (best === null || (owned.get(serverId) ?? 0) > (owned.get(best) ?? 0)) best = serverId;
	}
	return best;
}

function collapse(planning: Planning, room: VoiceOpsFleetRoom): void {
	const onto =
		planning.spec.target !== null && 'nodes' in planning.spec.target
			? planning.spec.target.nodes[0]!
			: gatherNode(planning, room);
	const node = onto === null ? undefined : planning.nodes.get(onto);
	if (onto === null || node?.up !== true) {
		planning.plan.skipped.push({room: room.room, reason: 'no_target'});
		return;
	}
	const others = room.participants.filter((participant) => participant.owner !== onto);
	planning.plan.rooms.push({
		room: room.room,
		guildId: room.guildId,
		dm: room.dm,
		source: room.home,
		sourceRegion: room.homeRegion,
		kind: 'collapse',
		targets: [{serverId: onto, regionId: node?.regionId ?? room.homeRegion, score: 0}],
		participants: null,
		handHome: onto !== room.home,
		seamless: others.filter((participant) => participant.legacy !== true).length,
		legacy: others.filter((participant) => participant.legacy === true).length,
		egressBps: room.egressBps,
		ingressBps: room.ingressBps,
		crossRegion: node !== undefined && node.regionId !== room.homeRegion,
		addedDelayMs: 0,
	});
}

function rebalance(planning: Planning, resolution: VoiceOpsResolution | null): void {
	const {spec, fleet} = planning;
	const {servers, allowCrossRegion} = targetSet(spec.target, [...planning.nodes.values()], spec.scope);
	const scoped = [...planning.nodes.values()].filter(
		(node) =>
			spec.scope === null ||
			((spec.scope.regions === undefined || spec.scope.regions.includes(node.regionId)) &&
				(spec.scope.pools === undefined || spec.scope.pools.some((pool) => node.labels.includes(pool)))),
	);
	if (scoped.length === 0) return;
	const loadOf = (node: VoiceOpsNodeView) => percentLoad(node, planning.reservations.get(node.serverId));
	const mean = () => scoped.reduce((sum, node) => sum + loadOf(node), 0) / scoped.length;
	const over = (node: VoiceOpsNodeView) => loadOf(node) > spec.band.high || loadOf(node) > mean() + spec.band.spread;
	const under = (node: VoiceOpsNodeView) => loadOf(node) < spec.band.low || loadOf(node) < mean() - spec.band.spread;
	const pool =
		resolution === null
			? fleet.rooms.map((room) => ({room, participants: null}))
			: resolution.rooms.map((entry) => ({room: entry.room, participants: entry.participants}));
	const candidates = pool.filter(({room, participants}) => {
		const source = planning.nodes.get(room.home);
		if (source === undefined || (resolution === null && !over(source))) return false;
		if (source.recentMovesIn > 0) return false;
		if (room.locked) return reject(planning, room, 'locked');
		if (participants !== null && spec.stageRooms.has(room.room)) return reject(planning, room, 'stage_room');
		if (participants === null && room.split) return reject(planning, room, 'split_room');
		if (room.ageMs < VOICE_OPS_ROOM_MIN_AGE_MS) return reject(planning, room, 'too_new');
		if (room.movedAtMs !== null && fleet.nowMs - room.movedAtMs < VOICE_OPS_ROOM_MOVE_COOLDOWN_MS) {
			return reject(planning, room, 'recently_moved');
		}
		const guildMovedAt = room.guildId === null ? undefined : fleet.guildMovedAtMs.get(room.guildId);
		if (guildMovedAt !== undefined && fleet.nowMs - guildMovedAt < VOICE_OPS_GUILD_MOVE_COOLDOWN_MS) {
			return reject(planning, room, 'guild_cooldown');
		}
		if (room.maxClass >= CRITICAL_CLASS) return reject(planning, room, 'critical');
		return true;
	});
	const benefit = (room: VoiceOpsFleetRoom) => {
		const source = planning.nodes.get(room.home)!;
		const relief = voiceOpsUtilisationAfter(source, null, {
			sessions: -room.sessions,
			egressBps: -room.egressBps,
			ingressBps: -room.ingressBps,
		});
		return loadOf(source) - (relief === null ? loadOf(source) : relief * 100);
	};
	candidates.sort((left, right) => {
		const leftSeamless = left.room.legacy === 0 ? 0 : 1;
		const rightSeamless = right.room.legacy === 0 ? 0 : 1;
		const ratio =
			benefit(right.room) / Math.max(1, roomCost(right.room)) - benefit(left.room) / Math.max(1, roomCost(left.room));
		return leftSeamless - rightSeamless || ratio || (left.room.room < right.room.room ? -1 : 1);
	});
	let moves = 0;
	for (const {room, participants} of candidates) {
		if (moves >= spec.maxMoves) break;
		const source = planning.nodes.get(room.home)!;
		if (resolution === null && !over(source)) continue;
		if (resolution === null && !scoped.some(over)) break;
		const receivers = scoped.filter(
			(node) =>
				node.serverId !== source.serverId &&
				!room.nodes.includes(node.serverId) &&
				(servers === null || servers.has(node.serverId)) &&
				(resolution !== null || under(node)),
		);
		const allowed = new Set(
			receivers
				.filter(
					(node) =>
						!(
							room.movedFrom === node.serverId &&
							room.movedAtMs !== null &&
							fleet.nowMs - room.movedAtMs < VOICE_OPS_MOVE_BACK_COOLDOWN_MS
						),
				)
				.map((node) => node.serverId),
		);
		const load = roomLoad(room, participants, source, fleet.fleetBuild);
		const context = scoreContext(planning, room, allowed, allowCrossRegion, 'rebalance', source.regionId);
		const ranked = rankVoiceNodes(load, receivers, context).filter((score) => {
			if (!score.eligible) return false;
			const node = planning.nodes.get(score.serverId)!;
			const after = voiceOpsUtilisationAfter(node, load, planning.reservations.get(score.serverId));
			return after === null || after * 100 <= spec.band.high;
		});
		const targets = eligibleTargets(ranked);
		if (targets.length === 0) continue;
		assign(
			planning,
			room,
			participants,
			source.serverId,
			targets,
			spec.granularity === 'participants' ? 'span' : 'move',
		);
		moves += 1;
	}
}

function reject(planning: Planning, room: VoiceOpsFleetRoom, reason: VoiceOpsSkipReason): false {
	planning.plan.skipped.push({room: room.room, reason});
	return false;
}

function fitPace(planning: Planning): void {
	const {plan, spec} = planning;
	const bySource = new Map<string, number>();
	for (const room of plan.rooms) {
		const arrivals = (room.seamless || 0) / Math.max(1, plan.pace.target_arrivals_per_second);
		const legacy = room.legacy / Math.max(1, plan.pace.legacy_closes_per_second);
		bySource.set(room.source, (bySource.get(room.source) ?? 0) + ROOM_SETUP_SECONDS + arrivals + legacy);
	}
	const estimate = () =>
		Math.ceil(
			Math.max(
				0,
				...[...bySource.values()].map((seconds) => seconds / Math.max(1, plan.pace.source_room_moves)),
				plan.rooms.length === 0
					? 0
					: (plan.rooms.length * ROOM_SETUP_SECONDS) / Math.max(1, plan.pace.fleet_room_moves),
			),
		);
	plan.expectedSeconds = estimate();
	if (spec.deadlineMs === null) return;
	const deadlineSeconds = Math.floor(spec.deadlineMs / 1000);
	while (plan.expectedSeconds > deadlineSeconds) {
		const raised = {...plan.pace};
		let changed = false;
		for (const key of [
			'source_room_moves',
			'fleet_room_moves',
			'legacy_closes_per_second',
			'target_arrivals_per_second',
		] as const) {
			const next = Math.min(VOICE_OPS_PACE_MAXIMA[key], raised[key] * 2);
			if (next !== raised[key]) changed = true;
			raised[key] = next;
		}
		if (!changed) break;
		plan.pace = raised;
		bySource.clear();
		for (const room of plan.rooms) {
			const arrivals = room.seamless / Math.max(1, plan.pace.target_arrivals_per_second);
			const legacy = room.legacy / Math.max(1, plan.pace.legacy_closes_per_second);
			bySource.set(room.source, (bySource.get(room.source) ?? 0) + ROOM_SETUP_SECONDS + arrivals + legacy);
		}
		plan.expectedSeconds = estimate();
	}
	if (plan.expectedSeconds > deadlineSeconds) {
		plan.warnings.push({code: 'deadline_risk', expected_s: plan.expectedSeconds, deadline_s: deadlineSeconds});
	}
}

export function planVoiceOps(
	spec: VoiceOpsPlanSpec,
	fleet: VoiceOpsPlanFleet,
	resolution: VoiceOpsResolution | null,
): VoiceOpsPlan {
	const planning: Planning = {
		spec,
		fleet,
		nodes: new Map(fleet.nodes.map((node) => [node.serverId, node])),
		reservations: new Map(),
		guildRooms: guildRoomIndex(fleet.rooms),
		plan: {
			rooms: [],
			skipped: [],
			warnings: [],
			perTarget: {},
			clients: {seamless: 0, legacy: 0},
			classMix: {},
			linkBps: 0,
			expectedSeconds: 0,
			pace: {...spec.pace},
		},
	};
	if (spec.kind === 'drain') evacuate(planning, resolution ?? {rooms: [], leftOutDmRooms: 0});
	else if (spec.kind === 'rebalance') rebalance(planning, resolution);
	else moveRooms(planning, resolution ?? {rooms: [], leftOutDmRooms: 0});
	const dmPlanned = planning.plan.rooms.filter((room) => room.dm).length;
	if (dmPlanned > 0) planning.plan.warnings.push({code: 'dm_calls', count: dmPlanned});
	if (resolution !== null && resolution.leftOutDmRooms > 0) {
		planning.plan.warnings.push({code: 'dm_calls_left_out', count: resolution.leftOutDmRooms});
	}
	fitPace(planning);
	return planning.plan;
}

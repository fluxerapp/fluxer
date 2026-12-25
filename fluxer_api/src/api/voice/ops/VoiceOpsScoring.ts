// SPDX-License-Identifier: AGPL-3.0-or-later

import {compareText} from '@app/api/utils/StringComparison';
import {hashSelectionKey} from '@app/api/voice/VoiceRegionSelection';
import {
	VOICE_OPS_EGRESS_CEILING_PERCENT,
	VOICE_OPS_PRIORITY_EGRESS_PERCENT,
	VOICE_OPS_SESSIONS_CEILING_PERCENT,
	VOICE_OPS_WEIGHTS_DEFAULT,
	type VoiceOpsAdminState,
	type VoiceOpsWeights,
} from '@fluxer/constants/src/VoiceOpsConstants';
import {VOICE_QOS_PRIORITY_CLASS_MIN, type VoiceQosMode} from '@fluxer/constants/src/VoiceQosConstants';

const VOICE_OPS_LOAD_TIE_BAND = 0.05;
const PERMILLE = 1000;
const UNKNOWN_UTILISATION_PERCENT = 100;
const RTT_KM_PER_MS = 100;
const PENDING_SATURATED_SCORE = 90;

const MODE_RANK: Record<VoiceQosMode, number> = {off: 0, observe: 1, hint: 2, enforce: 3};

interface VoiceOpsQosBounds {
	[field: string]: number | string;
}

export interface VoiceOpsNodeQos {
	mode: VoiceQosMode;
	bounds: VoiceOpsQosBounds | null;
	busyPermille: number;
}

export interface VoiceOpsNodeView {
	regionId: string;
	serverId: string;
	latitude: number | null;
	longitude: number | null;
	up: boolean;
	selfDraining: boolean;
	adminState: VoiceOpsAdminState;
	migrateCapable: boolean;
	linkMajor: number | null;
	linkReady: boolean;
	importingForDrain: boolean;
	softLimited: boolean;
	pendingSaturated: boolean | null;
	build: string | null;
	canary: boolean;
	labels: ReadonlyArray<string>;
	sessions: number | null;
	sessionsMax: number | null;
	egressBps: number | null;
	egressBudgetBps: number | null;
	ingressBps: number | null;
	ingressBudgetBps: number | null;
	sessionReservePercent: number;
	ingressReservePercent: number;
	qos: VoiceOpsNodeQos | null;
	recentMovesIn: number;
}

export interface VoiceOpsRoomLoad {
	room: string;
	guildId: string | null;
	sessions: number;
	egressBps: number;
	ingressBps: number;
	maxClass: number;
	qosActive: boolean;
	sourceServerId: string | null;
	sourceRegionId: string | null;
	sourceBuild: string | null;
	sourceQos: VoiceOpsNodeQos | null;
	latitude: number | null;
	longitude: number | null;
}

type VoiceOpsScorePurpose = 'new_room' | 'move' | 'rebalance';

export interface VoiceOpsPinTarget {
	nodes?: ReadonlyArray<string>;
	pool?: string;
	region?: string;
}

export interface VoiceOpsReservation {
	sessions: number;
	egressBps: number;
	ingressBps: number;
}

export interface VoiceOpsScoreContext {
	purpose: VoiceOpsScorePurpose;
	regionId: string | null;
	allowCrossRegion: boolean;
	seamless: boolean;
	allowLegacyOnlyTargets: boolean;
	requirePins: ReadonlyArray<VoiceOpsPinTarget>;
	preferPins: ReadonlyArray<VoiceOpsPinTarget>;
	avoidNodes: ReadonlySet<string> | null;
	jobTargets: ReadonlySet<string> | null;
	canaryJob: boolean;
	allowLowerBounds: boolean;
	allowModeChange: boolean;
	weights: VoiceOpsWeights;
	reservations: ReadonlyMap<string, VoiceOpsReservation>;
	guildRoomsOn: (serverId: string) => number;
	fleetBuild: string | null;
	bandFloor: number | null;
	selectionKey: string;
}

const VOICE_OPS_FILTERS = [
	'up',
	'active',
	'not_draining',
	'not_source',
	'not_importing',
	'migrate_capable',
	'require_pin',
	'follow_avoid',
	'soft_limit',
	'job_target',
	'capacity',
	'qos_bounds',
	'qos_mode',
	'priority_headroom',
	'canary',
] as const;
type VoiceOpsFilter = (typeof VOICE_OPS_FILTERS)[number];

interface VoiceOpsScoreTerms {
	region: number;
	utilisation: number;
	class_headroom: number;
	pin_prefer: number;
	build_mismatch: number;
	guild_spread: number;
	recent_moves: number;
	rtt: number;
}

export interface VoiceOpsNodeScore {
	serverId: string;
	regionId: string;
	eligible: boolean;
	failed: Array<VoiceOpsFilter>;
	utilisationPermille: number | null;
	terms: VoiceOpsScoreTerms;
	score: number;
	tieBreak: number;
}

export function defaultVoiceOpsWeights(): VoiceOpsWeights {
	return {...VOICE_OPS_WEIGHTS_DEFAULT};
}

function ratio(value: number | null, budget: number | null): number | null {
	if (value === null || budget === null || budget <= 0) return null;
	return value / budget;
}

export function voiceOpsUtilisationAfter(
	node: VoiceOpsNodeView,
	room: Pick<VoiceOpsRoomLoad, 'sessions' | 'egressBps' | 'ingressBps'> | null,
	reservation: VoiceOpsReservation | undefined,
): number | null {
	const addSessions = (room?.sessions ?? 0) + (reservation?.sessions ?? 0);
	const addEgress = (room?.egressBps ?? 0) + (reservation?.egressBps ?? 0);
	const addIngress = (room?.ingressBps ?? 0) + (reservation?.ingressBps ?? 0);
	const ratios = [
		node.sessions === null || node.sessionsMax === null
			? null
			: (node.sessions + addSessions) / Math.max(1, node.sessionsMax),
		node.egressBps === null ? null : ratio(node.egressBps + addEgress, node.egressBudgetBps),
		node.ingressBps === null ? null : ratio(node.ingressBps + addIngress, node.ingressBudgetBps),
	].filter((value): value is number => value !== null);
	return ratios.length === 0 ? null : Math.max(...ratios);
}

export function voiceOpsPermille(utilisation: number | null): number | null {
	return utilisation === null ? null : Math.ceil(utilisation * PERMILLE);
}

export function voiceOpsMatchesPin(
	node: Pick<VoiceOpsNodeView, 'serverId' | 'regionId' | 'labels'>,
	pin: VoiceOpsPinTarget,
): boolean {
	if (pin.nodes !== undefined) return pin.nodes.includes(node.serverId);
	if (pin.pool !== undefined) return node.labels.includes(pin.pool);
	if (pin.region !== undefined) return node.regionId === pin.region;
	return false;
}

function boundsLower(candidate: VoiceOpsQosBounds | null, source: VoiceOpsQosBounds | null): boolean {
	if (candidate === null || source === null) return false;
	return Object.entries(source).some(([field, value]) => {
		const other = candidate[field];
		return typeof value === 'number' && typeof other === 'number' && other < value;
	});
}

function capacityFits(node: VoiceOpsNodeView, room: VoiceOpsRoomLoad, reservation: VoiceOpsReservation | undefined) {
	const sessions = (node.sessions ?? 0) + room.sessions + (reservation?.sessions ?? 0);
	const sessionCeiling = Math.min(VOICE_OPS_SESSIONS_CEILING_PERCENT, 100 - node.sessionReservePercent);
	if (node.sessionsMax !== null && sessions * 100 > node.sessionsMax * sessionCeiling) return false;
	if (node.egressBudgetBps !== null && node.egressBudgetBps > 0) {
		const egress = (node.egressBps ?? 0) + room.egressBps + (reservation?.egressBps ?? 0);
		if (egress * 100 > node.egressBudgetBps * VOICE_OPS_EGRESS_CEILING_PERCENT) return false;
	}
	if (node.ingressBudgetBps !== null && node.ingressBudgetBps > 0) {
		const ingress = (node.ingressBps ?? 0) + room.ingressBps + (reservation?.ingressBps ?? 0);
		if (ingress * 100 > node.ingressBudgetBps * (100 - node.ingressReservePercent)) return false;
	}
	return true;
}

function egressHeadroom(node: VoiceOpsNodeView, room: VoiceOpsRoomLoad, reservation: VoiceOpsReservation | undefined) {
	if (node.egressBps === null || node.egressBudgetBps === null || node.egressBudgetBps <= 0) return false;
	const egress = node.egressBps + room.egressBps + (reservation?.egressBps ?? 0);
	return egress * 100 < node.egressBudgetBps * VOICE_OPS_PRIORITY_EGRESS_PERCENT;
}

function distanceKm(
	a: {latitude: number | null; longitude: number | null},
	b: {latitude: number | null; longitude: number | null},
): number | null {
	if (a.latitude === null || a.longitude === null || b.latitude === null || b.longitude === null) return null;
	const rad = Math.PI / 180;
	const dLat = (b.latitude - a.latitude) * rad;
	const dLon = (b.longitude - a.longitude) * rad;
	const h = Math.sin(dLat / 2) ** 2 + Math.cos(a.latitude * rad) * Math.cos(b.latitude * rad) * Math.sin(dLon / 2) ** 2;
	return 2 * 6371 * Math.asin(Math.min(1, Math.sqrt(h)));
}

export function voiceOpsRendezvousWeight(input: string): number {
	let hash = hashSelectionKey(input);
	hash ^= hash >>> 16;
	hash = Math.imul(hash, 0x85ebca6b);
	hash ^= hash >>> 13;
	hash = Math.imul(hash, 0xc2b2ae35);
	hash ^= hash >>> 16;
	return hash >>> 0;
}

function failedFilters(
	room: VoiceOpsRoomLoad,
	node: VoiceOpsNodeView,
	context: VoiceOpsScoreContext,
	reservation: VoiceOpsReservation | undefined,
): Array<VoiceOpsFilter> {
	const failed: Array<VoiceOpsFilter> = [];
	const placingNew = context.purpose === 'new_room';
	if (!node.up) failed.push('up');
	if (node.adminState !== 'active') failed.push('active');
	if (node.selfDraining) failed.push('not_draining');
	if (room.sourceServerId === node.serverId) failed.push('not_source');
	if (!placingNew && node.importingForDrain) failed.push('not_importing');
	if (!placingNew && context.seamless && (!node.migrateCapable || !node.linkReady)) {
		if (!context.allowLegacyOnlyTargets) failed.push('migrate_capable');
	}
	if (context.requirePins.length > 0 && !context.requirePins.every((pin) => voiceOpsMatchesPin(node, pin))) {
		failed.push('require_pin');
	}
	if (context.avoidNodes?.has(node.serverId) === true) failed.push('follow_avoid');
	if (placingNew && node.softLimited) failed.push('soft_limit');
	if (context.jobTargets !== null && !context.jobTargets.has(node.serverId)) failed.push('job_target');
	if (!placingNew && !capacityFits(node, room, reservation)) failed.push('capacity');
	if (
		!placingNew &&
		!context.allowLowerBounds &&
		boundsLower(node.qos?.bounds ?? null, room.sourceQos?.bounds ?? null)
	) {
		failed.push('qos_bounds');
	}
	if (
		!placingNew &&
		!context.allowModeChange &&
		room.qosActive &&
		room.sourceQos !== null &&
		MODE_RANK[node.qos?.mode ?? 'off'] < MODE_RANK[room.sourceQos.mode]
	) {
		failed.push('qos_mode');
	}
	if (!placingNew && room.maxClass >= VOICE_QOS_PRIORITY_CLASS_MIN && !egressHeadroom(node, room, reservation)) {
		failed.push('priority_headroom');
	}
	if (node.canary && !context.canaryJob && !placingNew) failed.push('canary');
	return failed;
}

function utilisationTerm(weight: number, utilisation: number | null, floor: number | null): number {
	if (floor === null) return 0;
	if (utilisation !== null && utilisation <= floor + VOICE_OPS_LOAD_TIE_BAND) return 0;
	const percent = utilisation === null ? UNKNOWN_UTILISATION_PERCENT : Math.min(10_000, Math.floor(utilisation * 100));
	return Math.max(1, Math.floor((weight * percent * percent) / 100));
}

function scoreVoiceNode(
	room: VoiceOpsRoomLoad,
	node: VoiceOpsNodeView,
	context: VoiceOpsScoreContext,
): VoiceOpsNodeScore {
	const reservation = context.reservations.get(node.serverId);
	const failed = failedFilters(room, node, context, reservation);
	const crossRegion = context.regionId !== null && node.regionId !== context.regionId;
	if (crossRegion && !context.allowCrossRegion) failed.push('job_target');
	const utilisation = voiceOpsUtilisationAfter(
		node,
		context.purpose === 'new_room' ? null : room,
		context.purpose === 'new_room' ? undefined : reservation,
	);
	const priority = room.maxClass >= VOICE_QOS_PRIORITY_CLASS_MIN;
	const distance = crossRegion ? distanceKm(room, node) : null;
	const terms: VoiceOpsScoreTerms = {
		region: crossRegion ? 1 : 0,
		utilisation: utilisationTerm(context.weights.utilisation, utilisation, context.bandFloor),
		class_headroom: priority && !egressHeadroom(node, room, reservation) ? 1 : 0,
		pin_prefer:
			context.preferPins.length > 0 && !context.preferPins.some((pin) => voiceOpsMatchesPin(node, pin)) ? 1 : 0,
		build_mismatch:
			(room.sourceBuild ?? context.fleetBuild) !== null && node.build !== (room.sourceBuild ?? context.fleetBuild)
				? 1
				: 0,
		guild_spread: room.guildId === null ? 0 : context.guildRoomsOn(node.serverId),
		recent_moves: node.recentMovesIn,
		rtt: distance === null ? 0 : Math.round(distance / RTT_KM_PER_MS),
	};
	const weights = context.weights;
	const score =
		(context.purpose === 'new_room' && node.pendingSaturated === true ? PENDING_SATURATED_SCORE : 0) +
		weights.region * terms.region +
		terms.utilisation +
		weights.class_headroom * terms.class_headroom +
		weights.pin_prefer * terms.pin_prefer +
		weights.build_mismatch * terms.build_mismatch +
		weights.guild_spread * terms.guild_spread +
		Math.floor((weights.recent_moves * terms.recent_moves) / 4) +
		weights.rtt * terms.rtt;
	return {
		serverId: node.serverId,
		regionId: node.regionId,
		eligible: failed.length === 0,
		failed,
		utilisationPermille: voiceOpsPermille(utilisation),
		terms,
		score,
		tieBreak: voiceOpsRendezvousWeight(`${context.selectionKey}\u0000${node.regionId}\u0000${node.serverId}`),
	};
}

function compareScores(left: VoiceOpsNodeScore, right: VoiceOpsNodeScore): number {
	if (left.eligible !== right.eligible) return left.eligible ? -1 : 1;
	if (left.score !== right.score) return left.score - right.score;
	if (left.tieBreak !== right.tieBreak) return right.tieBreak - left.tieBreak;
	return compareText(left.regionId, right.regionId) || compareText(left.serverId, right.serverId);
}

export function voiceOpsMajorityBuild(builds: ReadonlyArray<string | null>): string | null {
	const counts = new Map<string, number>();
	for (const build of builds) if (build !== null) counts.set(build, (counts.get(build) ?? 0) + 1);
	let best: string | null = null;
	let bestCount = 0;
	for (const [build, count] of [...counts].sort(([left], [right]) => (left < right ? -1 : 1))) {
		if (count > bestCount) {
			best = build;
			bestCount = count;
		}
	}
	return best;
}

function voiceOpsBandFloor(
	room: VoiceOpsRoomLoad,
	nodes: ReadonlyArray<VoiceOpsNodeView>,
	context: Omit<VoiceOpsScoreContext, 'bandFloor'>,
): number | null {
	let floor: number | null = null;
	for (const node of nodes) {
		const placingNew = context.purpose === 'new_room';
		const utilisation = voiceOpsUtilisationAfter(
			node,
			placingNew ? null : room,
			placingNew ? undefined : context.reservations.get(node.serverId),
		);
		if (utilisation !== null) floor = floor === null ? utilisation : Math.min(floor, utilisation);
	}
	return floor;
}

export function rankVoiceNodes(
	room: VoiceOpsRoomLoad,
	nodes: ReadonlyArray<VoiceOpsNodeView>,
	context: Omit<VoiceOpsScoreContext, 'bandFloor'>,
): Array<VoiceOpsNodeScore> {
	const firstPass = nodes.map((node) => scoreVoiceNode(room, node, {...context, bandFloor: null}));
	const eligible = nodes.filter((_node, index) => firstPass[index]!.eligible);
	const preferred =
		context.purpose === 'new_room' && room.maxClass >= VOICE_QOS_PRIORITY_CLASS_MIN
			? eligible.filter((node) => egressHeadroom(node, room, undefined))
			: [];
	const banded = preferred.length > 0 ? preferred : eligible;
	const bandFloor = voiceOpsBandFloor(room, banded, context);
	const scored = nodes.map((node) => scoreVoiceNode(room, node, {...context, bandFloor}));
	if (preferred.length > 0) {
		const roomy = new Set(preferred.map((node) => node.serverId));
		for (const entry of scored) {
			if (entry.eligible && !roomy.has(entry.serverId)) {
				entry.eligible = false;
				entry.failed.push('priority_headroom');
			}
		}
	}
	return scored.sort(compareScores);
}

export interface VoiceOpsNewRoomInputs {
	room: string;
	guildId: string | null;
	maxClass: number;
	regionId: string | null;
	allowCrossRegion: boolean;
	requirePins: ReadonlyArray<VoiceOpsPinTarget>;
	preferPins: ReadonlyArray<VoiceOpsPinTarget>;
	avoidNodes: ReadonlyArray<string>;
	weights: VoiceOpsWeights;
	selectionKey: string;
}

function voiceOpsNewRoomLoad(inputs: Pick<VoiceOpsNewRoomInputs, 'room' | 'guildId' | 'maxClass'>): VoiceOpsRoomLoad {
	return {
		room: inputs.room,
		guildId: inputs.guildId,
		sessions: 0,
		egressBps: 0,
		ingressBps: 0,
		maxClass: inputs.maxClass,
		qosActive: false,
		sourceServerId: null,
		sourceRegionId: null,
		sourceBuild: null,
		sourceQos: null,
		latitude: null,
		longitude: null,
	};
}

function voiceOpsNewRoomContext(
	inputs: VoiceOpsNewRoomInputs,
	avoid: boolean,
): Omit<VoiceOpsScoreContext, 'bandFloor'> {
	return {
		purpose: 'new_room',
		regionId: inputs.regionId,
		allowCrossRegion: inputs.allowCrossRegion,
		seamless: false,
		allowLegacyOnlyTargets: true,
		requirePins: inputs.requirePins,
		preferPins: inputs.preferPins,
		avoidNodes: avoid && inputs.avoidNodes.length > 0 ? new Set(inputs.avoidNodes) : null,
		jobTargets: null,
		canaryJob: false,
		allowLowerBounds: false,
		allowModeChange: false,
		weights: inputs.weights,
		reservations: new Map(),
		guildRoomsOn: () => 0,
		fleetBuild: null,
		selectionKey: inputs.selectionKey,
	};
}

function withReportedPools(nodes: ReadonlyArray<VoiceOpsNodeView>): Array<VoiceOpsNodeView> {
	const fleetBuild = voiceOpsMajorityBuild(nodes.map((node) => node.build));
	return nodes.map((node) =>
		node.pendingSaturated !== null
			? node
			: {...node, pendingSaturated: fleetBuild !== null && node.build !== fleetBuild},
	);
}

export function rankVoiceNodesForNewRoom(
	candidates: ReadonlyArray<VoiceOpsNodeView>,
	inputs: VoiceOpsNewRoomInputs,
): Array<VoiceOpsNodeScore> {
	const nodes = withReportedPools(candidates);
	const room = voiceOpsNewRoomLoad(inputs);
	const ranked = rankVoiceNodes(room, nodes, voiceOpsNewRoomContext(inputs, true));
	if (inputs.avoidNodes.length === 0 || ranked.some((entry) => entry.eligible)) return ranked;
	return rankVoiceNodes(room, nodes, voiceOpsNewRoomContext(inputs, false));
}

export function rankVoiceNodesForNewRoomSteered(
	nodes: ReadonlyArray<VoiceOpsNodeView>,
	inputs: VoiceOpsNewRoomInputs,
	steer: (candidates: ReadonlyArray<VoiceOpsNodeScore>) => Array<VoiceOpsNodeScore>,
): Array<VoiceOpsNodeScore> {
	const ranked = rankVoiceNodesForNewRoom(nodes, inputs);
	const regional = ranked.filter(
		(entry) => entry.eligible && (inputs.regionId === null || entry.regionId === inputs.regionId),
	);
	const kept = new Set(steer(regional).map((entry) => entry.serverId));
	const away = new Set(regional.filter((entry) => !kept.has(entry.serverId)).map((entry) => entry.serverId));
	if (away.size === 0) return ranked;
	const steered = rankVoiceNodesForNewRoom(
		nodes.filter((node) => !away.has(node.serverId)),
		inputs,
	);
	const passedOver = ranked
		.filter((entry) => away.has(entry.serverId))
		.map((entry): VoiceOpsNodeScore => ({...entry, eligible: false, failed: [...entry.failed, 'canary']}));
	return [...steered, ...passedOver].sort(compareScores);
}

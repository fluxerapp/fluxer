// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomBytes, randomUUID} from 'node:crypto';
import type {FluxerVoiceAffinityTarget} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import {Logger} from '@app/api/Logger';
import {calculateDistance} from '@app/api/utils/GeoUtils';
import {compareText} from '@app/api/utils/StringComparison';
import {DeferredCounter, DeferredHistogram, DeferredLabeledGauge} from '@app/api/voice/DeferredMetrics';
import {NODE_LOAD_MAX_AGE_MS} from '@app/api/voice/FluxerVoiceNodeLoad';
import {
	type FluxerVoiceStageNodeClient,
	VOICE_STAGE_CHILDREN_MAX,
	type VoiceStageNodeRole,
	type VoiceStageStatus,
} from '@app/api/voice/FluxerVoiceStageNodeClient';
import {
	type FluxerVoiceStageTreeStore,
	type StoredVoiceStageTree,
	serializeVoiceStageTree,
	VOICE_STAGE_ARRIVALS_MAX,
	VOICE_STAGE_RATE_SAMPLES_MAX,
	type VoiceStageArrival,
	type VoiceStageDrain,
	type VoiceStageDrainStep,
	type VoiceStageListenerRate,
	type VoiceStageLoad,
	type VoiceStageRateSample,
	type VoiceStageReparent,
	type VoiceStageTree,
	VoiceStageTreeConflict,
	type VoiceStageTreeNode,
	voiceStageTreeChildren,
	voiceStageTreeSubtree,
	withVoiceStageTreeDepths,
} from '@app/api/voice/FluxerVoiceStageTreeStore';
import type {VoiceOpsNodeInfo} from '@app/api/voice/ops/VoiceOpsDirectory';
import {VOICE_OPS_LINK_GENERATION_KEY} from '@app/api/voice/ops/VoiceOpsExecutor';
import type {VoiceOpsLinkGrant, VoiceOpsNodeRef} from '@app/api/voice/ops/VoiceOpsNodeClient';
import type {VoiceOpsPacer} from '@app/api/voice/ops/VoiceOpsPacer';
import {
	nextVoiceOpsStageStep,
	VOICE_OPS_STAGE_ATTACH_CONFIRM_MS,
	VOICE_OPS_STAGE_STEP_MS,
	type VoiceOpsStageDrainKind,
	type VoiceOpsStageEvent,
	type VoiceOpsStageStep,
	voiceOpsStageFirstStep,
} from '@app/api/voice/ops/VoiceOpsRoomSteps';
import {rankVoiceNodesForNewRoom, type VoiceOpsNodeView} from '@app/api/voice/ops/VoiceOpsScoring';
import type {VoiceRoomMoveLock, VoiceRoomMoveLockHolder} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {VoiceRegionAvailability, VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {findClosestPseudoRegionServers, selectVoiceRegionId} from '@app/api/voice/VoiceRegionSelection';
import {
	VOICE_OPS_EGRESS_CEILING_PERCENT,
	VOICE_OPS_SESSIONS_CEILING_PERCENT,
	type VoiceOpsPace,
	type VoiceOpsWeights,
} from '@fluxer/constants/src/VoiceOpsConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const VOICE_STAGE_EGRESS_BUDGET_DEFAULT_BPS = 800_000_000;
const VOICE_STAGE_STREAM_BPS_FLOOR = 128_000;
const VOICE_STAGE_AUDIO_OVERHEAD_BPS = 20_000;
const VOICE_STAGE_CROSSTALK_SPEAKERS = 2;
const VOICE_STAGE_LINK_TTL_S = 86_400;
const VOICE_STAGE_IDLE_LEAF_MS = 60_000;
const VOICE_STAGE_MAINTAIN_MS = 2_000;
const VOICE_STAGE_DEAD_MS = 6_000;
const VOICE_STAGE_DRAIN_STALE_MS = 60_000;
const VOICE_STAGE_PENDING_GRACE_MS = 5_000;
const VOICE_STAGE_LOAD_LAG_MS = 3_000;
const VOICE_STAGE_LISTENER_RATE_HOLD_MS = 60_000;
const VOICE_STAGE_ARRIVAL_KEEP_MS = NODE_LOAD_MAX_AGE_MS + VOICE_STAGE_LOAD_LAG_MS;
const VOICE_STAGE_RATE_KEEP_MS = VOICE_STAGE_ARRIVAL_KEEP_MS + VOICE_STAGE_MAINTAIN_MS;
const VOICE_STAGE_RATE_WINDOW_MS = VOICE_STAGE_LOAD_LAG_MS + VOICE_STAGE_MAINTAIN_MS;
const VOICE_STAGE_CAS_ATTEMPTS = 5;
const VOICE_STAGE_PLAN_ROUNDS = 4;
const VOICE_STAGE_LOCK_WAIT_MS = 3_000;
const VOICE_STAGE_LOCK_RETRY_MS = 25;

const TREE_NODES = 'fluxer_api_voice_stage_tree_nodes';
const TREE_DEPTH = 'fluxer_api_voice_stage_tree_depth';
const LISTENERS_PER_NODE = 'fluxer_api_voice_stage_listeners_per_node';
const REPARENTS = 'fluxer_api_voice_stage_reparents_total';
const REROOTS = 'fluxer_api_voice_stage_reroots_total';
const PLACEMENTS = 'fluxer_api_voice_stage_placements_total';
const RELEASES = 'fluxer_api_voice_stage_releases_total';

const voiceStageTreeNodes = new DeferredLabeledGauge(TREE_NODES, 'Stage tree nodes by role, over every stage room');
const voiceStageTreeDepth = new DeferredHistogram(
	TREE_DEPTH,
	'Depth of the deepest node of a stage tree, sampled once per maintenance pass',
	[0, 1, 2, 3, 4, 5, 6, 8],
);
const voiceStageListenersPerNode = new DeferredHistogram(
	LISTENERS_PER_NODE,
	'Listeners on one stage tree node, sampled once per maintenance pass',
	[0, 16, 64, 256, 512, 1024, 2048, 4096, 8192],
);
const voiceStageReparentsTotal = new DeferredCounter(REPARENTS, 'Stage tree nodes moved under a new parent, by cause');
const voiceStageRerootsTotal = new DeferredCounter(REROOTS, 'Stage trees given a new root, by cause');
const voiceStagePlacementsTotal = new DeferredCounter(
	PLACEMENTS,
	'Stage listeners placed by the stage tree placer, by outcome',
);
const voiceStageReleasesTotal = new DeferredCounter(
	RELEASES,
	'Stage tree nodes detached with their subtree when a drain ran out of time, by drain kind',
);

export interface VoiceStageFleetNode {
	server: VoiceServerRecord;
	view: VoiceOpsNodeView;
	info: VoiceOpsNodeInfo | null;
	stage: boolean;
	loadAt: number | null;
}

export interface VoiceStageFleet {
	nodes: Array<VoiceStageFleetNode>;
	regions: Array<VoiceRegionAvailability>;
}

export interface VoiceStageListenerRequest {
	key: string;
	regionPreference: string | null;
	latitude?: string;
	longitude?: string;
}

export type VoiceStageListenerPlacement =
	| {key: string; status: 'placed'; server: VoiceServerRecord; regionId: string}
	| {key: string; status: 'engine_unavailable'};

export interface VoiceStageListenerMover {
	reissue(input: {room: string; from: VoiceOpsNodeRef; limit: number}): Promise<number>;
}

export type VoiceStageSpeakerMove = (
	from: VoiceOpsNodeRef,
	to: VoiceOpsNodeRef,
	treeEpoch: number,
) => Promise<'moved' | 'running'>;

export interface VoiceStageEvacuation {
	pace: VoiceOpsPace;
	deadlineAt: number | null;
	moveSpeakers: VoiceStageSpeakerMove;
}

export type VoiceStageEvacuationResult = 'running' | 'done' | 'failed' | 'no_capacity';

export interface VoiceOpsStageSteps {
	holds(room: string, serverId: string): Promise<boolean>;
	evacuate(room: string, serverId: string, context: VoiceStageEvacuation): Promise<VoiceStageEvacuationResult>;
	canEvacuate(room: string, serverId: string): Promise<boolean>;
	maintain(): Promise<void>;
}

export interface FluxerVoiceStageTreeDeps {
	kvClient: Pick<IKVProvider, 'incr'>;
	store: Pick<
		FluxerVoiceStageTreeStore,
		'read' | 'commit' | 'refresh' | 'remove' | 'rooms' | 'forget' | 'affinityServer'
	>;
	locks: Pick<VoiceRoomMoveLock, 'acquire' | 'release'>;
	nodes: Pick<FluxerVoiceStageNodeClient, 'attach' | 'detach' | 'status'>;
	pacer: Pick<VoiceOpsPacer, 'takeStageListeners'>;
	fleet: () => Promise<VoiceStageFleet>;
	linkShare: () => Promise<number>;
	weights: () => VoiceOpsWeights;
	listeners: VoiceStageListenerMover | null;
	now: () => number;
	sleep: (ms: number) => Promise<void>;
}

interface Capacity {
	serverId: string;
	regionId: string;
	fleet: VoiceStageFleetNode;
	sessionsFree: number;
	egressFree: number;
	linkBudget: number;
	children: number;
	added: number;
}

interface Attach {
	child: string;
	parent: string;
}

interface PlanResult {
	record: VoiceStageTree;
	attaches: Array<Attach>;
	placements: Array<VoiceStageListenerPlacement>;
}

interface PlanInput {
	room: string;
	record: VoiceStageTree;
	requests: ReadonlyArray<VoiceStageListenerRequest>;
	fleet: VoiceStageFleet;
	linkShare: number;
	weights: VoiceOpsWeights;
	now: number;
	excluded: ReadonlySet<string>;
	attachAllowed: boolean;
}

type LinkMemo = Set<string>;

interface Mutation<T> {
	next: VoiceStageTree | null;
	value: T;
	after?: () => Promise<void>;
	rollback?: () => Promise<void>;
}

interface DrainTick {
	room: string;
	serverId: string;
	stored: StoredVoiceStageTree;
	record: VoiceStageTree;
	drain: VoiceStageDrain;
	fleet: VoiceStageFleet;
	linkShare: number;
	memo: LinkMemo;
	pastDeadline: boolean;
	advance: (event: VoiceOpsStageEvent, update?: Partial<VoiceStageDrain>, base?: VoiceStageTree) => VoiceStageTree;
	wait: (update?: Partial<VoiceStageDrain>, base?: VoiceStageTree) => VoiceStageTree;
	statusOf: (id: string) => Promise<VoiceStageStatus | null>;
}

function freshDrain(
	kind: VoiceOpsStageDrainKind,
	now: number,
	priorState: VoiceStageDrain['prior_state'],
): VoiceStageDrain {
	return {
		kind,
		step: voiceOpsStageFirstStep(kind),
		since: now,
		touched_at: now,
		new_root: null,
		new_root_at: null,
		reparents: [],
		prior_state: priorState,
	};
}

function drainPriorState(node: VoiceStageTreeNode): VoiceStageDrain['prior_state'] {
	return node.state === 'attaching' ? 'attaching' : 'active';
}

function undrainedState(drain: VoiceStageDrain | undefined): VoiceStageTreeNode['state'] {
	return drain?.prior_state ?? 'active';
}

function withoutDrain(record: VoiceStageTree, serverId: string): VoiceStageTree {
	const drains = {...record.drains};
	delete drains[serverId];
	const node = record.nodes[serverId];
	const nodes =
		node === undefined
			? record.nodes
			: {...record.nodes, [serverId]: {...node, state: undrainedState(record.drains[serverId])}};
	return {...record, nodes, drains};
}

function drainStep(step: VoiceOpsStageStep | null): VoiceStageDrainStep | null {
	return step === null || step === 'done' || step === 'failed' ? null : step;
}

function drainEnd(drain: VoiceStageDrain, event: VoiceOpsStageEvent): VoiceStageEvacuationResult {
	const end = nextVoiceOpsStageStep(drain.kind, drain.step, event);
	return end === 'done' ? 'done' : 'failed';
}

class StageTreeLockBusy extends Error {
	constructor(room: string) {
		super(`stage tree lock of ${room} is busy`);
		this.name = 'StageTreeLockBusy';
	}
}

function budgetEgress(view: VoiceOpsNodeView): number {
	return view.egressBudgetBps !== null && view.egressBudgetBps > 0
		? view.egressBudgetBps
		: VOICE_STAGE_EGRESS_BUDGET_DEFAULT_BPS;
}

function sessionsCeiling(view: VoiceOpsNodeView): number {
	if (view.sessionsMax === null) return 0;
	return Math.floor((view.sessionsMax * VOICE_OPS_SESSIONS_CEILING_PERCENT) / 100);
}

function egressCeiling(view: VoiceOpsNodeView): number {
	return Math.floor((budgetEgress(view) * VOICE_OPS_EGRESS_CEILING_PERCENT) / 100);
}

function eligibleForNewWork(fleet: VoiceStageFleetNode): boolean {
	const {view, info} = fleet;
	return (
		fleet.stage &&
		view.up &&
		view.adminState === 'active' &&
		!view.selfDraining &&
		!view.softLimited &&
		info !== null &&
		info.linkAddress !== null &&
		info.linkHashes.length > 0
	);
}

function servesTree(fleet: VoiceStageFleetNode | undefined): boolean {
	if (fleet === undefined) return false;
	const {view} = fleet;
	return (
		fleet.stage && view.up && !view.selfDraining && (view.adminState === 'active' || view.adminState === 'cordoned')
	);
}

function holdsTree(fleet: VoiceStageFleetNode | undefined): boolean {
	if (fleet === undefined) return false;
	return (
		servesTree(fleet) ||
		(fleet.stage && fleet.view.up && !fleet.view.selfDraining && fleet.view.adminState === 'draining')
	);
}

function livePending(node: VoiceStageTreeNode, now: number): number {
	return now - node.pending_at <= VOICE_STAGE_PENDING_GRACE_MS ? node.pending : 0;
}

function unsampled(node: VoiceStageTreeNode, loadAt: number | null): number {
	return node.arrivals
		.filter((arrival) => loadAt === null || arrival.at + VOICE_STAGE_LOAD_LAG_MS > loadAt)
		.reduce((sum, arrival) => sum + arrival.count, 0);
}

function heldListenerBps(record: VoiceStageTree): number {
	return Math.max(record.listener_rate.bps, record.listener_rate.prior_bps);
}

function speechBps(load: VoiceStageLoad): number {
	const speakers = Math.min(Math.max(load.speakers, 1), VOICE_STAGE_CROSSTALK_SPEAKERS);
	return (load.audio_bps + VOICE_STAGE_AUDIO_OVERHEAD_BPS) * speakers;
}

function listenerBps(record: VoiceStageTree, stream: number): number {
	const held = heldListenerBps(record);
	return Math.max(held === 0 ? stream : held, speechBps(record.load));
}

function viewedStreamBps(load: VoiceStageLoad, loadAt: number | null): number {
	if (loadAt === null) return 0;
	const seen = load.samples.filter((sample) => sample.at <= loadAt && loadAt - sample.at < VOICE_STAGE_RATE_WINDOW_MS);
	return seen.length === 0 ? 0 : Math.min(...seen.map((sample) => sample.bps));
}

function keptSamples(
	samples: Array<VoiceStageRateSample>,
	sample: VoiceStageRateSample | null,
	now: number,
): Array<VoiceStageRateSample> {
	const kept = samples.filter((entry) => now - entry.at <= VOICE_STAGE_RATE_KEEP_MS);
	if (sample !== null) kept.push(sample);
	return kept.slice(-VOICE_STAGE_RATE_SAMPLES_MAX);
}

function nextListenerRate(rate: VoiceStageListenerRate, measured: number, now: number): VoiceStageListenerRate {
	if (now - rate.since >= VOICE_STAGE_LISTENER_RATE_HOLD_MS) return {bps: measured, prior_bps: rate.bps, since: now};
	return {...rate, bps: Math.max(rate.bps, measured)};
}

function readStreamBps(
	node: VoiceStageTreeNode,
	view: VoiceOpsNodeView,
	heard: number,
	relayed: number,
	stream: number,
): number {
	if (heard === 0 || view.sessions === null || view.egressBps === null) return 0;
	if (view.sessions < heard || view.sessions > heard + node.local_speakers) return 0;
	return Math.max(0, Math.floor((view.egressBps - relayed * stream) / view.sessions));
}

function relaying(fleetOf: (id: string) => VoiceStageFleetNode | undefined, id: string): boolean {
	return fleetOf(id)?.view.up !== false;
}

interface Held {
	sessions: number;
	egressBps: number;
}

function heldBy(
	record: VoiceStageTree,
	serverId: string,
	fleetOf: (id: string) => VoiceStageFleetNode | undefined,
	now: number,
	streams: {stream: number; listener: number},
): Held {
	const node = record.nodes[serverId]!;
	const {loadAt, view} = fleetOf(serverId)!;
	const pending = livePending(node, now);
	const arrived = unsampled(node, loadAt);
	const relays = voiceStageTreeChildren(record, serverId).filter((id) => relaying(fleetOf, id));
	const links = relays.filter(
		(id) => loadAt === null || record.nodes[id]!.linked_at + VOICE_STAGE_LOAD_LAG_MS > loadAt,
	).length;
	const viewed = viewedStreamBps(record.load, loadAt);
	const heard = Math.max(0, node.listeners - arrived);
	const relayed = relays.length - links;
	const read = loadAt === null ? viewed : Math.max(viewed, readStreamBps(node, view, heard, relayed, streams.stream));
	return {
		sessions: pending + arrived,
		egressBps:
			links * streams.stream +
			(pending + arrived) * streams.listener +
			heard * Math.max(0, streams.listener - read) +
			relayed * Math.max(0, streams.stream - viewed),
	};
}

function stampLinks(
	stored: VoiceStageTree | null,
	nodes: Record<string, VoiceStageTreeNode>,
	now: number,
): Record<string, VoiceStageTreeNode> {
	return Object.fromEntries(
		Object.entries(nodes).map(([id, node]) => {
			const before = stored?.nodes[id];
			const relinked = node.parent !== null && (before === undefined || before.parent !== node.parent);
			return [id, relinked ? {...node, linked_at: now} : node];
		}),
	);
}

function keptArrivals(arrivals: Array<VoiceStageArrival>, arrived: number, now: number): Array<VoiceStageArrival> {
	const kept = arrivals.filter((arrival) => now - arrival.at <= VOICE_STAGE_ARRIVAL_KEEP_MS);
	if (arrived > 0) kept.push({at: now, count: arrived});
	const overflow = kept.length - VOICE_STAGE_ARRIVALS_MAX;
	if (overflow <= 0) return kept;
	const merged = kept.slice(0, overflow + 1);
	return [
		{at: merged[merged.length - 1]!.at, count: merged.reduce((sum, arrival) => sum + arrival.count, 0)},
		...kept.slice(overflow + 1),
	];
}

function linkedChildren(
	record: VoiceStageTree,
	serverId: string,
	fleetOf: (id: string) => VoiceStageFleetNode | undefined,
): number {
	return voiceStageTreeChildren(record, serverId).filter((id) => relaying(fleetOf, id)).length;
}

function regionDistance(left: VoiceRegionAvailability, right: VoiceRegionAvailability): number {
	return calculateDistance(left.latitude, left.longitude, right.latitude, right.longitude);
}

function emptyNode(fleet: VoiceStageFleetNode, parent: string | null, depth: number, now: number): VoiceStageTreeNode {
	return {
		parent,
		region: fleet.server.regionId,
		depth,
		listeners: 0,
		local_speakers: 0,
		pending: 0,
		pending_at: now,
		arrivals: [],
		linked_at: now,
		budget: {sessions: sessionsCeiling(fleet.view), egress_bps: budgetEgress(fleet.view)},
		state: 'active',
		idle_since: null,
		since: now,
	};
}

function nodeRef(fleet: VoiceStageFleetNode | undefined, serverId: string, region: string): VoiceOpsNodeRef {
	return {regionId: fleet?.server.regionId ?? region, serverId};
}

function rootTarget(fleet: VoiceStageFleet, record: VoiceStageTree): FluxerVoiceAffinityTarget {
	const root = fleet.nodes.find((node) => node.server.serverId === record.root);
	return {
		regionId: root?.server.regionId ?? record.nodes[record.root]!.region,
		serverId: record.root,
		endpoint: root?.server.endpoint ?? '',
	};
}

function roleOf(record: VoiceStageTree, serverId: string): VoiceStageNodeRole {
	if (record.root === serverId) return 'root';
	return voiceStageTreeChildren(record, serverId).length > 0 ? 'relay' : 'leaf';
}

class StagePlacementPlan {
	private readonly byServer = new Map<string, VoiceStageFleetNode>();
	private readonly caps = new Map<string, Capacity>();
	private readonly nodes: Record<string, VoiceStageTreeNode>;
	private readonly attaches: Array<Attach> = [];
	private readonly regionChains = new Map<string, Array<string>>();
	private readonly listenerRegions = new Map<string, string | null>();
	private readonly regionNodes = new Map<string, Array<string>>();
	private readonly regionsById = new Map<string, VoiceRegionAvailability>();
	private readonly candidateRegions: Array<VoiceRegionAvailability>;
	private readonly streamBps: number;
	private readonly listenerBps: number;

	constructor(private readonly input: PlanInput) {
		for (const node of input.fleet.nodes) this.byServer.set(node.server.serverId, node);
		for (const region of input.fleet.regions) this.regionsById.set(region.id, region);
		this.nodes = Object.fromEntries(Object.entries(input.record.nodes).map(([id, node]) => [id, {...node}]));
		this.streamBps = Math.max(VOICE_STAGE_STREAM_BPS_FLOOR, input.record.stream_bps);
		this.listenerBps = listenerBps(input.record, this.streamBps);
		const fleetOf = (id: string) => this.byServer.get(id);
		const streams = {stream: this.streamBps, listener: this.listenerBps};
		for (const [id, node] of Object.entries(this.nodes)) {
			this.regionNodes.set(node.region, [...(this.regionNodes.get(node.region) ?? []), id]);
			const fleet = this.byServer.get(id);
			if (fleet === undefined) continue;
			const children = linkedChildren(input.record, id, fleetOf);
			this.caps.set(id, this.capacity(fleet, heldBy(input.record, id, fleetOf, input.now, streams), children));
		}
		const hosting = new Set<string>();
		for (const node of input.fleet.nodes) {
			if (eligibleForNewWork(node) && !input.excluded.has(node.server.serverId)) hosting.add(node.server.regionId);
		}
		for (const [id, node] of Object.entries(this.nodes)) {
			if (this.takesListeners(id)) hosting.add(node.region);
		}
		this.candidateRegions = input.fleet.regions.filter((region) => hosting.has(region.id));
	}

	run(): PlanResult {
		const placements: Array<VoiceStageListenerPlacement> = [];
		for (const request of this.input.requests) {
			const regionKey = `${request.regionPreference ?? ''}\u0000${request.latitude ?? ''}\u0000${request.longitude ?? ''}`;
			let regionId = this.listenerRegions.get(regionKey);
			if (regionId === undefined) {
				regionId = this.listenerRegion(request);
				this.listenerRegions.set(regionKey, regionId);
			}
			const serverId = regionId === null ? null : this.placeOne(regionId);
			if (serverId === null) {
				placements.push({key: request.key, status: 'engine_unavailable'});
				continue;
			}
			const fleet = this.byServer.get(serverId)!;
			placements.push({key: request.key, status: 'placed', server: fleet.server, regionId: fleet.server.regionId});
		}
		const nodes = {...this.nodes};
		for (const [id, cap] of this.caps) {
			const node = nodes[id];
			if (node === undefined || cap.added === 0) continue;
			nodes[id] = {
				...node,
				pending: livePending(node, this.input.now) + cap.added,
				pending_at: this.input.now,
				idle_since: null,
			};
		}
		return {
			record: {...this.input.record, nodes},
			attaches: this.attaches,
			placements,
		};
	}

	private capacity(fleet: VoiceStageFleetNode, held: Held, children: number): Capacity {
		const {view} = fleet;
		return {
			serverId: fleet.server.serverId,
			regionId: fleet.server.regionId,
			fleet,
			sessionsFree: sessionsCeiling(view) - (view.sessions ?? 0) - held.sessions,
			egressFree: egressCeiling(view) - (view.egressBps ?? 0) - held.egressBps,
			linkBudget: Math.floor(budgetEgress(view) * this.input.linkShare) - children * this.streamBps,
			children,
			added: 0,
		};
	}

	private inTree(serverId: string): boolean {
		const node = this.nodes[serverId];
		if (node === undefined || node.state === 'draining') return false;
		return this.input.record.drains[serverId] === undefined;
	}

	private takesListeners(serverId: string): boolean {
		return this.inTree(serverId) && servesTree(this.byServer.get(serverId));
	}

	private canParent(serverId: string): boolean {
		const cap = this.caps.get(serverId);
		if (cap === undefined || !this.inTree(serverId) || !holdsTree(this.byServer.get(serverId))) return false;
		return cap.children < VOICE_STAGE_CHILDREN_MAX && cap.linkBudget >= this.streamBps;
	}

	private takesChildren(serverId: string): boolean {
		return this.canParent(serverId) && this.caps.get(serverId)!.egressFree >= this.streamBps;
	}

	private fits(cap: Capacity): boolean {
		return cap.sessionsFree >= 1 && cap.egressFree >= this.listenerBps;
	}

	private parentsAboveCeiling(serverId: string): boolean {
		if (!this.canParent(serverId)) return false;
		const cap = this.caps.get(serverId)!;
		const headroom = budgetEgress(cap.fleet.view) - egressCeiling(cap.fleet.view);
		return cap.egressFree >= 0 && cap.egressFree + headroom >= this.streamBps;
	}

	private growsPastCeiling(serverId: string): boolean {
		return this.canParent(serverId) && this.caps.get(serverId)!.children === 0;
	}

	private keepsLinkReserve(serverId: string, cap: Capacity): boolean {
		if (!this.input.attachAllowed || !this.takesChildren(serverId) || !this.canGrow()) return true;
		return cap.egressFree >= this.streamBps + this.listenerBps;
	}

	private canGrow(): boolean {
		return this.input.fleet.nodes.some(
			(node) =>
				this.nodes[node.server.serverId] === undefined &&
				!this.input.excluded.has(node.server.serverId) &&
				eligibleForNewWork(node),
		);
	}

	private listenerRegion(request: VoiceStageListenerRequest): string | null {
		const candidates = this.candidateRegions;
		if (candidates.length === 0) return null;
		const preferred = request.regionPreference === null ? undefined : this.regionsById.get(request.regionPreference);
		if (preferred !== undefined) {
			if (candidates.some((region) => region.id === preferred.id)) return preferred.id;
			return this.nearest(preferred, candidates)[0]?.id ?? null;
		}
		const servers = this.input.fleet.nodes
			.filter((node) => candidates.some((region) => region.id === node.server.regionId))
			.map((node) => node.server);
		const closest = findClosestPseudoRegionServers({
			accessibleServers: servers,
			latitude: request.latitude,
			longitude: request.longitude,
		});
		if (closest.length > 0) return closest[0]!.regionId;
		return selectVoiceRegionId({
			preferredRegionId: candidates.find((region) => region.isDefault)?.id ?? null,
			mode: 'automatic',
			accessibleRegions: candidates,
			latitude: request.latitude,
			longitude: request.longitude,
			selectionKey: this.input.room,
		});
	}

	private nearest(origin: VoiceRegionAvailability, regions: Array<VoiceRegionAvailability>) {
		return regions
			.map((region) => ({region, distance: regionDistance(origin, region)}))
			.sort((left, right) => left.distance - right.distance || compareText(left.region.id, right.region.id))
			.map(({region}) => region);
	}

	private chain(regionId: string): Array<string> {
		const cached = this.regionChains.get(regionId);
		if (cached !== undefined) return cached;
		const origin = this.regionsById.get(regionId);
		const others = this.candidateRegions.filter((region) => region.id !== regionId);
		const chain = [regionId, ...(origin === undefined ? others : this.nearest(origin, others)).map((r) => r.id)];
		this.regionChains.set(regionId, chain);
		return chain;
	}

	private placeOne(regionId: string): string | null {
		const chain = this.chain(regionId);
		for (const region of chain) {
			const existing = this.bestTreeNode(region);
			if (existing !== null) return this.take(existing);
			const attached = this.attachIn(region, this.parentFor(region));
			if (attached !== null) return this.take(attached);
		}
		for (const region of chain) {
			const attached = this.attachIn(region, this.growthParentFor(region));
			if (attached !== null) return this.take(attached);
		}
		return null;
	}

	private take(cap: Capacity): string {
		cap.sessionsFree -= 1;
		cap.egressFree -= this.listenerBps;
		cap.added += 1;
		return cap.serverId;
	}

	private bestTreeNode(regionId: string): Capacity | null {
		let best: Capacity | null = null;
		for (const id of this.regionNodes.get(regionId) ?? []) {
			if (!this.takesListeners(id)) continue;
			const cap = this.caps.get(id);
			if (cap === undefined || !this.fits(cap) || !this.keepsLinkReserve(id, cap)) continue;
			if (
				best === null ||
				cap.sessionsFree > best.sessionsFree ||
				(cap.sessionsFree === best.sessionsFree && compareText(cap.serverId, best.serverId) < 0)
			) {
				best = cap;
			}
		}
		return best;
	}

	private attachIn(regionId: string, parent: Capacity | null): Capacity | null {
		if (!this.input.attachAllowed || parent === null) return null;
		const candidates = this.input.fleet.nodes.filter(
			(node) =>
				node.server.regionId === regionId &&
				this.nodes[node.server.serverId] === undefined &&
				!this.input.excluded.has(node.server.serverId) &&
				eligibleForNewWork(node),
		);
		if (candidates.length === 0) return null;
		const ranked = rankVoiceNodesForNewRoom(
			candidates.map((node) => node.view),
			{
				room: this.input.room,
				guildId: null,
				maxClass: 0,
				regionId,
				allowCrossRegion: false,
				requirePins: [],
				preferPins: [],
				avoidNodes: [],
				weights: this.input.weights,
				selectionKey: this.input.room,
			},
		);
		for (const entry of ranked) {
			if (!entry.eligible) continue;
			const fleet = this.byServer.get(entry.serverId)!;
			const cap = this.capacity(fleet, {sessions: 0, egressBps: 0}, 0);
			if (!this.fits(cap)) continue;
			const parentNode = this.nodes[parent.serverId]!;
			this.nodes[entry.serverId] = emptyNode(fleet, parent.serverId, parentNode.depth + 1, this.input.now);
			this.regionNodes.set(regionId, [...(this.regionNodes.get(regionId) ?? []), entry.serverId]);
			this.caps.set(entry.serverId, cap);
			parent.children += 1;
			parent.linkBudget -= this.streamBps;
			parent.egressFree -= this.streamBps;
			this.attaches.push({child: entry.serverId, parent: parent.serverId});
			return cap;
		}
		return null;
	}

	private parentWhere(regionId: string, fits: (id: string) => boolean): Capacity | null {
		return chooseStageParent(this.input.record.root, this.nodes, regionId, new Set(), (id) =>
			fits(id) ? this.caps.get(id)! : null,
		);
	}

	private parentFor(regionId: string): Capacity | null {
		return (
			this.parentWhere(regionId, (id) => this.takesChildren(id)) ??
			this.parentWhere(regionId, (id) => this.parentsAboveCeiling(id))
		);
	}

	private growthParentFor(regionId: string): Capacity | null {
		return this.parentWhere(regionId, (id) => this.growsPastCeiling(id));
	}
}

function linkedTo(status: VoiceStageStatus | undefined, parent: string | null): boolean {
	return parent !== null && status?.parent === parent && status.parent_fault === undefined;
}

function chooseStageParent(
	root: string,
	nodes: Record<string, VoiceStageTreeNode>,
	regionId: string,
	avoid: ReadonlySet<string>,
	headroom: (serverId: string) => Capacity | null,
): Capacity | null {
	const rootRegion = nodes[root]?.region ?? null;
	const ranked = Object.entries(nodes)
		.filter(([id]) => !avoid.has(id))
		.map(([id, node]) => ({id, node, cap: headroom(id)}))
		.filter((entry): entry is {id: string; node: VoiceStageTreeNode; cap: Capacity} => entry.cap !== null);
	const order = (
		left: {id: string; node: VoiceStageTreeNode; cap: Capacity},
		right: {id: string; node: VoiceStageTreeNode; cap: Capacity},
	) =>
		left.node.depth - right.node.depth ||
		Number(right.node.region === rootRegion) - Number(left.node.region === rootRegion) ||
		Math.min(right.cap.linkBudget, right.cap.egressFree) - Math.min(left.cap.linkBudget, left.cap.egressFree) ||
		compareText(left.id, right.id);
	const local = ranked.filter((entry) => entry.node.region === regionId).sort(order);
	if (local.length > 0) return local[0]!.cap;
	return ranked.sort(order)[0]?.cap ?? null;
}

export class FluxerVoiceStageTree implements VoiceOpsStageSteps {
	private lastMaintainAt: number | null = null;
	private readonly firstFailure = new Map<string, number>();

	constructor(private readonly deps: FluxerVoiceStageTreeDeps) {}

	async placeListeners(
		room: string,
		requests: ReadonlyArray<VoiceStageListenerRequest>,
		audioBps: number,
	): Promise<Array<VoiceStageListenerPlacement>> {
		if (requests.length === 0) return [];
		const unavailable = () =>
			requests.map((request): VoiceStageListenerPlacement => ({key: request.key, status: 'engine_unavailable'}));
		const fleet = await this.deps.fleet();
		const linkShare = await this.deps.linkShare();
		await this.rerootIfDead(room, fleet, linkShare);
		let placements: Array<VoiceStageListenerPlacement>;
		try {
			placements = await this.mutate(room, (stored) =>
				this.placeRound(room, stored, requests, audioBps, fleet, linkShare),
			);
		} catch (error) {
			if (!(error instanceof StageTreeLockBusy) && !(error instanceof VoiceStageTreeConflict)) throw error;
			Logger.warn({room, error}, 'stage tree placement gave up');
			placements = unavailable();
		}
		for (const placement of placements) {
			voiceStagePlacementsTotal.inc(`outcome="${placement.status}"`);
		}
		return placements;
	}

	async releasePlaces(room: string, places: ReadonlyMap<string, number>): Promise<void> {
		if (places.size === 0) return;
		try {
			await this.mutate(room, async (stored) => {
				if (stored === null) return {next: null, value: undefined};
				const now = this.deps.now();
				const nodes = {...stored.record.nodes};
				let changed = false;
				for (const [serverId, count] of places) {
					const node = nodes[serverId];
					const pending = node === undefined ? 0 : livePending(node, now);
					if (node === undefined || pending === 0) continue;
					nodes[serverId] = {...node, pending: Math.max(0, pending - count)};
					changed = true;
				}
				return {next: changed ? {...stored.record, nodes} : null, value: undefined};
			});
		} catch (error) {
			if (!(error instanceof StageTreeLockBusy) && !(error instanceof VoiceStageTreeConflict)) throw error;
			Logger.warn({room, error}, 'stage tree places were left to lapse');
		}
	}

	async holds(room: string, serverId: string): Promise<boolean> {
		const stored = await this.deps.store.read(room);
		return stored !== null && stored.record.nodes[serverId] !== undefined;
	}

	async close(room: string): Promise<void> {
		const fleet = await this.deps.fleet();
		await this.mutate(room, async (stored) => {
			if (stored === null) return {next: null, value: undefined};
			await this.detachAll(room, stored.record, fleet, stored.record.tree_epoch + 1);
			return {next: null, value: undefined, after: async () => this.dropRecord(room, stored)};
		});
	}

	async evacuate(room: string, serverId: string, context: VoiceStageEvacuation): Promise<VoiceStageEvacuationResult> {
		const fleet = await this.deps.fleet();
		const linkShare = await this.deps.linkShare();
		try {
			return await this.mutate(room, (stored, memo) =>
				this.evacuateStep(room, serverId, context, stored, fleet, linkShare, memo),
			);
		} catch (error) {
			if (error instanceof StageTreeLockBusy || error instanceof VoiceStageTreeConflict) return 'running';
			throw error;
		}
	}

	async canEvacuate(room: string, serverId: string): Promise<boolean> {
		const stored = await this.deps.store.read(room);
		if (stored === null || stored.record.nodes[serverId] === undefined) return true;
		const record = stored.record;
		if (record.drains[serverId] !== undefined) return true;
		const fleet = await this.deps.fleet();
		const linkShare = await this.deps.linkShare();
		if (record.root === serverId) return this.rootCandidates(room, record, fleet, linkShare, serverId).length > 0;
		const children = voiceStageTreeChildren(record, serverId);
		return (
			children.length === 0 ||
			children.some((child) => this.reparentTarget(record, fleet, linkShare, serverId, child) !== null)
		);
	}

	async replaceDeadRoot(room: string): Promise<void> {
		const fleet = await this.deps.fleet();
		await this.rerootIfDead(room, fleet, await this.deps.linkShare());
	}

	private async rerootIfDead(room: string, fleet: VoiceStageFleet, linkShare: number): Promise<void> {
		const peek = await this.deps.store.read(room);
		if (peek === null || !this.dead(room, fleet, peek.record.root)) return;
		try {
			await this.mutate(room, async (stored, memo) =>
				stored === null || !this.dead(room, fleet, stored.record.root)
					? {next: null, value: null}
					: this.repair(room, stored, fleet, linkShare, new Map(), memo),
			);
		} catch (error) {
			if (!(error instanceof StageTreeLockBusy) && !(error instanceof VoiceStageTreeConflict)) throw error;
			Logger.warn({room, error}, 'stage root replacement left to maintenance');
		}
	}

	async maintain(): Promise<void> {
		const now = this.deps.now();
		if (this.lastMaintainAt !== null && now - this.lastMaintainAt < VOICE_STAGE_MAINTAIN_MS) return;
		this.lastMaintainAt = now;
		const rooms = await this.deps.store.rooms();
		if (rooms.length === 0) return;
		const fleet = await this.deps.fleet();
		const linkShare = await this.deps.linkShare();
		const roles = new Map<VoiceStageNodeRole, number>([
			['root', 0],
			['relay', 0],
			['leaf', 0],
		]);
		for (const room of rooms) {
			try {
				const record = await this.maintainRoom(room, fleet, linkShare);
				if (record === null) continue;
				let deepest = 0;
				for (const [id, node] of Object.entries(record.nodes)) {
					const role = roleOf(record, id);
					roles.set(role, roles.get(role)! + 1);
					deepest = Math.max(deepest, node.depth);
					voiceStageListenersPerNode.observe(node.listeners);
				}
				voiceStageTreeDepth.observe(deepest);
			} catch (error) {
				if (error instanceof StageTreeLockBusy || error instanceof VoiceStageTreeConflict) continue;
				Logger.error({room, error}, 'stage tree maintenance failed');
			}
		}
		for (const [role, count] of roles) voiceStageTreeNodes.set(`role="${role}"`, count);
	}

	private async mutate<T>(
		room: string,
		step: (stored: StoredVoiceStageTree | null, memo: LinkMemo) => Promise<Mutation<T>>,
	): Promise<T> {
		const holder: VoiceRoomMoveLockHolder = {job_id: `stage_tree:${randomUUID()}`, origin: 'stage_tree', drain: false};
		const memo: LinkMemo = new Set();
		await this.lock(room, holder);
		try {
			for (let attempt = 0; attempt < VOICE_STAGE_CAS_ATTEMPTS; attempt += 1) {
				const stored = await this.deps.store.read(room);
				const result = await step(stored, memo);
				if (result.next === null) {
					await result.after?.();
					return result.value;
				}
				const fleet = await this.deps.fleet();
				try {
					await this.deps.store.commit(
						room,
						stored,
						{
							...result.next,
							nodes: stampLinks(stored?.record ?? null, result.next.nodes, this.deps.now()),
							tree_epoch: (stored?.record.tree_epoch ?? 0) + 1,
						},
						rootTarget(fleet, result.next),
					);
				} catch (error) {
					if (!(error instanceof VoiceStageTreeConflict)) throw error;
					await result.rollback?.();
					continue;
				}
				await result.after?.();
				return result.value;
			}
			throw new VoiceStageTreeConflict(room);
		} finally {
			await this.deps.locks.release(room, holder);
		}
	}

	private async lock(room: string, holder: VoiceRoomMoveLockHolder): Promise<void> {
		const started = this.deps.now();
		for (;;) {
			const result = await this.deps.locks.acquire(room, holder);
			if (result.acquired) return;
			if (this.deps.now() - started >= VOICE_STAGE_LOCK_WAIT_MS) throw new StageTreeLockBusy(room);
			await this.deps.sleep(VOICE_STAGE_LOCK_RETRY_MS);
		}
	}

	private async grantPair(
		child: VoiceStageFleetNode,
		parent: VoiceStageFleetNode,
	): Promise<{toChild: VoiceOpsLinkGrant; toParent: VoiceOpsLinkGrant; wipe: () => void} | null> {
		if (child.info?.linkAddress == null || parent.info?.linkAddress == null) return null;
		if (child.info.linkHashes.length === 0 || parent.info.linkHashes.length === 0) return null;
		const generation = await this.deps.kvClient.incr(VOICE_OPS_LINK_GENERATION_KEY);
		const secretBytes = randomBytes(32);
		const secret = secretBytes.toString('base64url');
		return {
			toChild: {
				secret,
				generation,
				peer: {
					server_id: parent.server.serverId,
					address: parent.info.linkAddress,
					certificate_hashes: parent.info.linkHashes,
				},
				ttl_s: VOICE_STAGE_LINK_TTL_S,
			},
			toParent: {
				secret,
				generation,
				peer: {
					server_id: child.server.serverId,
					address: child.info.linkAddress,
					certificate_hashes: child.info.linkHashes,
				},
				ttl_s: VOICE_STAGE_LINK_TTL_S,
			},
			wipe: () => secretBytes.fill(0),
		};
	}

	private async attachPair(
		room: string,
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
		pair: {child: string; parent: string},
		epochs: {tree_epoch: number; root_epoch: number},
		roles: {child: VoiceStageNodeRole; parent: VoiceStageNodeRole},
		memo?: LinkMemo,
	): Promise<{child: boolean; parent: boolean}> {
		const key = `link\u0000${pair.child}\u0000${pair.parent}\u0000${roles.child}\u0000${roles.parent}\u0000${epochs.root_epoch}`;
		if (memo?.has(key) === true) return {child: true, parent: true};
		const childFleet = fleet.nodes.find((node) => node.server.serverId === pair.child);
		const parentFleet = fleet.nodes.find((node) => node.server.serverId === pair.parent);
		if (childFleet === undefined || parentFleet === undefined) return {child: false, parent: false};
		const grants = await this.grantPair(childFleet, parentFleet);
		if (grants === null) return {child: false, parent: false};
		try {
			const [childResult, parentResult] = await Promise.all([
				this.deps.nodes.attach(nodeRef(childFleet, pair.child, ''), {
					room,
					...epochs,
					role: roles.child,
					parent: grants.toChild,
				}),
				this.deps.nodes.attach(nodeRef(parentFleet, pair.parent, record.nodes[pair.parent]?.region ?? ''), {
					room,
					...epochs,
					role: roles.parent,
					child: grants.toParent,
				}),
			]);
			const linked = {child: childResult.status === 'ok', parent: parentResult.status === 'ok'};
			if (linked.child && linked.parent) memo?.add(key);
			return linked;
		} finally {
			grants.wipe();
		}
	}

	private async sendRoot(
		room: string,
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
		epochs: {tree_epoch: number; root_epoch: number},
		memo: LinkMemo,
	): Promise<boolean> {
		const root = record.root;
		const key = `root\u0000${root}\u0000${epochs.root_epoch}`;
		if (memo.has(key)) return true;
		const rootFleet = fleet.nodes.find((node) => node.server.serverId === root);
		const result = await this.deps.nodes.attach(nodeRef(rootFleet, root, record.nodes[root]?.region ?? ''), {
			room,
			...epochs,
			role: 'root',
		});
		if (result.status !== 'ok') return false;
		memo.add(key);
		return true;
	}

	private async detachNode(
		room: string,
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
		serverId: string,
		treeEpoch: number,
	): Promise<boolean> {
		const fleetNode = fleet.nodes.find((node) => node.server.serverId === serverId);
		const result = await this.deps.nodes.detach(nodeRef(fleetNode, serverId, record.nodes[serverId]?.region ?? ''), {
			room,
			tree_epoch: treeEpoch,
		});
		return result.status === 'ok';
	}

	private async detachAll(room: string, record: VoiceStageTree, fleet: VoiceStageFleet, treeEpoch: number) {
		const order = Object.entries(record.nodes)
			.sort(([leftId, left], [rightId, right]) => right.depth - left.depth || compareText(leftId, rightId))
			.map(([id]) => id);
		for (const id of order) await this.detachNode(room, record, fleet, id, treeEpoch);
	}

	private async dropRecord(room: string, stored: StoredVoiceStageTree): Promise<void> {
		if (!(await this.deps.store.remove(room, stored))) await this.deps.store.forget(room);
	}

	private async newRoot(
		room: string,
		requests: ReadonlyArray<VoiceStageListenerRequest>,
		audioBps: number,
		fleet: VoiceStageFleet,
	): Promise<VoiceStageTree | null> {
		const now = this.deps.now();
		const affinity = await this.deps.store.affinityServer(room);
		const pinned = affinity === null ? undefined : fleet.nodes.find((node) => node.server.serverId === affinity);
		let root: VoiceStageFleetNode | undefined;
		if (pinned?.view.up) {
			if (!servesTree(pinned)) return null;
			root = pinned;
		} else {
			const regionId = requests[0] === undefined ? null : this.firstRegion(room, requests[0], fleet);
			root = this.rankFresh(room, fleet, regionId, new Set(), false)[0];
			if (root === undefined) return null;
		}
		const record: VoiceStageTree = {
			root: root.server.serverId,
			root_epoch: 1,
			tree_epoch: 1,
			stream_bps: VOICE_STAGE_STREAM_BPS_FLOOR,
			measured_bps: 0,
			listener_rate: {bps: 0, prior_bps: 0, since: 0},
			nodes: {[root.server.serverId]: emptyNode(root, null, 0, now)},
			drains: {},
			repairs: [],
			load: {audio_bps: audioBps, speakers: 0, samples: []},
		};
		const attached = await this.deps.nodes.attach(nodeRef(root, root.server.serverId, ''), {
			room,
			tree_epoch: 1,
			root_epoch: 1,
			role: 'root',
		});
		return attached.status === 'ok' ? record : null;
	}

	private firstRegion(room: string, request: VoiceStageListenerRequest, fleet: VoiceStageFleet): string | null {
		const hosting = new Set(fleet.nodes.filter(eligibleForNewWork).map((node) => node.server.regionId));
		const regions = fleet.regions.filter((region) => hosting.has(region.id));
		const preferred = regions.find((region) => region.id === request.regionPreference);
		if (preferred !== undefined) return preferred.id;
		const closest = findClosestPseudoRegionServers({
			accessibleServers: fleet.nodes.filter(eligibleForNewWork).map((node) => node.server),
			latitude: request.latitude,
			longitude: request.longitude,
		});
		if (closest.length > 0) return closest[0]!.regionId;
		return selectVoiceRegionId({
			preferredRegionId: regions.find((region) => region.isDefault)?.id ?? null,
			mode: 'automatic',
			accessibleRegions: regions,
			latitude: request.latitude,
			longitude: request.longitude,
			selectionKey: room,
		});
	}

	private rankFresh(
		room: string,
		fleet: VoiceStageFleet,
		regionId: string | null,
		taken: ReadonlySet<string>,
		strict: boolean,
	): Array<VoiceStageFleetNode> {
		const pool = fleet.nodes.filter((node) => eligibleForNewWork(node) && !taken.has(node.server.serverId));
		const regional = regionId === null ? [] : pool.filter((node) => node.server.regionId === regionId);
		const candidates = regional.length > 0 || strict ? regional : pool;
		const ranked = rankVoiceNodesForNewRoom(
			candidates.map((node) => node.view),
			{
				room,
				guildId: null,
				maxClass: 0,
				regionId,
				allowCrossRegion: true,
				requirePins: [],
				preferPins: [],
				avoidNodes: [],
				weights: this.deps.weights(),
				selectionKey: room,
			},
		);
		return ranked
			.filter((entry) => entry.eligible)
			.map((entry) => candidates.find((node) => node.server.serverId === entry.serverId)!);
	}

	private async placeRound(
		room: string,
		stored: StoredVoiceStageTree | null,
		requests: ReadonlyArray<VoiceStageListenerRequest>,
		audioBps: number,
		fleet: VoiceStageFleet,
		linkShare: number,
	): Promise<Mutation<Array<VoiceStageListenerPlacement>>> {
		const found = stored?.record ?? (await this.newRoot(room, requests, audioBps, fleet));
		if (found === null) {
			return {
				next: null,
				value: requests.map((request) => ({key: request.key, status: 'engine_unavailable' as const})),
			};
		}
		const base = found.load.audio_bps === audioBps ? found : {...found, load: {...found.load, audio_bps: audioBps}};
		const treeEpoch = (stored?.record.tree_epoch ?? 0) + 1;
		const excluded = new Set<string>();
		for (let round = 0; round < VOICE_STAGE_PLAN_ROUNDS + 1; round += 1) {
			const plan = new StagePlacementPlan({
				room,
				record: base,
				requests,
				fleet,
				linkShare,
				weights: this.deps.weights(),
				now: this.deps.now(),
				excluded,
				attachAllowed: round < VOICE_STAGE_PLAN_ROUNDS,
			}).run();
			const done: Array<string> = [];
			let failed = false;
			for (const attach of plan.attaches) {
				const roles = {
					child: 'leaf' as const,
					parent: attach.parent === plan.record.root ? ('root' as const) : ('relay' as const),
				};
				const result = await this.attachPair(
					room,
					plan.record,
					fleet,
					attach,
					{tree_epoch: treeEpoch, root_epoch: base.root_epoch},
					roles,
				);
				if (result.child) done.push(attach.child);
				if (!result.child || !result.parent) {
					excluded.add(attach.child);
					failed = true;
					break;
				}
			}
			if (failed) {
				for (const child of done) await this.detachNode(room, plan.record, fleet, child, treeEpoch);
				continue;
			}
			return {
				next: plan.record,
				value: plan.placements,
				rollback: async () => {
					for (const child of done) await this.detachNode(room, plan.record, fleet, child, treeEpoch);
				},
			};
		}
		return {
			next: null,
			value: requests.map((request) => ({key: request.key, status: 'engine_unavailable' as const})),
		};
	}

	private capacityOf(
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
		linkShare: number,
		serverId: string,
		extraChildren: number,
	): Capacity | null {
		const node = record.nodes[serverId];
		const fleetOf = (id: string) => fleet.nodes.find((entry) => entry.server.serverId === id);
		const fleetNode = fleetOf(serverId);
		if (node === undefined || fleetNode === undefined || !servesTree(fleetNode)) return null;
		if (node.state === 'draining' || record.drains[serverId] !== undefined) return null;
		const stream = Math.max(VOICE_STAGE_STREAM_BPS_FLOOR, record.stream_bps);
		const children = linkedChildren(record, serverId, fleetOf) + extraChildren;
		const {view} = fleetNode;
		const held = heldBy(record, serverId, fleetOf, this.deps.now(), {
			stream,
			listener: listenerBps(record, stream),
		});
		const cap: Capacity = {
			serverId,
			regionId: node.region,
			fleet: fleetNode,
			sessionsFree: sessionsCeiling(view) - (view.sessions ?? 0) - held.sessions,
			egressFree: egressCeiling(view) - (view.egressBps ?? 0) - held.egressBps,
			linkBudget: Math.floor(budgetEgress(view) * linkShare) - children * stream,
			children,
			added: 0,
		};
		if (cap.children >= VOICE_STAGE_CHILDREN_MAX || cap.linkBudget < stream || cap.egressFree < stream) return null;
		return cap;
	}

	private parentFor(
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
		linkShare: number,
		child: string,
		avoid: ReadonlySet<string>,
		alive: (serverId: string) => boolean,
	): string | null {
		const subtree = voiceStageTreeSubtree(record, child);
		const blocked = new Set([...avoid, ...subtree]);
		const region = record.nodes[child]?.region ?? '';
		return (
			chooseStageParent(record.root, record.nodes, region, blocked, (id) =>
				alive(id) ? this.capacityOf(record, fleet, linkShare, id, 0) : null,
			)?.serverId ?? null
		);
	}

	private repairParent(
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
		linkShare: number,
		child: string,
		current: string,
		status: VoiceStageStatus,
		alive: (serverId: string) => boolean,
	): string | null {
		const fault = status.parent_fault;
		const avoid = new Set(fault?.kind === 'unreachable' ? [fault.peer] : []);
		if (alive(current) && !avoid.has(current)) return current;
		const other = this.parentFor(record, fleet, linkShare, child, avoid, alive);
		if (other !== null) return other;
		return alive(current) ? current : null;
	}

	private async evacuateStep(
		room: string,
		serverId: string,
		context: VoiceStageEvacuation,
		stored: StoredVoiceStageTree | null,
		fleet: VoiceStageFleet,
		linkShare: number,
		memo: LinkMemo,
	): Promise<Mutation<VoiceStageEvacuationResult>> {
		const now = this.deps.now();
		if (stored === null || stored.record.nodes[serverId] === undefined) return {next: null, value: 'done'};
		const record = stored.record;
		const current = record.drains[serverId];
		if (current === undefined) {
			const kind: VoiceOpsStageDrainKind = record.root === serverId ? 'root' : 'node';
			const node = record.nodes[serverId]!;
			return {
				next: {
					...record,
					nodes: {...record.nodes, [serverId]: {...node, state: 'draining'}},
					drains: {...record.drains, [serverId]: freshDrain(kind, now, drainPriorState(node))},
				},
				value: 'running',
			};
		}
		if (current.kind === 'node' && record.root === serverId) {
			return {
				next: {...record, drains: {...record.drains, [serverId]: freshDrain('root', now, current.prior_state)}},
				value: 'running',
			};
		}
		const drain = {...current, touched_at: now};
		const tick: DrainTick = {
			room,
			serverId,
			stored,
			record,
			drain,
			fleet,
			linkShare,
			memo,
			pastDeadline:
				(context.deadlineAt !== null && now >= context.deadlineAt) || now - drain.since >= VOICE_OPS_STAGE_STEP_MS,
			advance: (event, update = {}, base = record) => {
				const step = drainStep(nextVoiceOpsStageStep(drain.kind, drain.step, event));
				const moved = step !== null && step !== drain.step;
				return {
					...base,
					drains: {
						...base.drains,
						[serverId]: {...drain, ...update, step: step ?? drain.step, since: moved ? now : drain.since},
					},
				};
			},
			wait: (update = {}, base = record) => ({...base, drains: {...base.drains, [serverId]: {...drain, ...update}}}),
			statusOf: this.statusReader(room, record, fleet),
		};
		const fleetOf = (id: string) => fleet.nodes.find((node) => node.server.serverId === id);
		switch (drain.step) {
			case 'attaching_root':
				return this.attachNewRoot(tick);
			case 'rerooting':
				return this.reroot(tick);
			case 'speakers': {
				const root = record.root;
				const moved = await context.moveSpeakers(
					nodeRef(fleetOf(serverId), serverId, record.nodes[serverId]!.region),
					nodeRef(fleetOf(root), root, record.nodes[root]!.region),
					record.tree_epoch,
				);
				if (moved === 'moved') return {next: tick.advance('speakers_moved'), value: 'running'};
				if (tick.pastDeadline) return {next: tick.advance('deadline'), value: 'running'};
				return {next: tick.wait(), value: 'running'};
			}
			case 'reparenting':
				return this.reparentChildren(tick);
			case 'listeners': {
				const status = await tick.statusOf(serverId);
				const listeners = status?.listeners ?? record.nodes[serverId]!.listeners;
				if (listeners === 0 || this.deps.listeners === null)
					return {next: tick.advance('listeners_moved'), value: 'running'};
				if (tick.pastDeadline) return {next: tick.advance('deadline'), value: 'running'};
				const allowed = await this.deps.pacer.takeStageListeners(serverId, context.pace, listeners);
				if (allowed > 0) {
					await this.deps.listeners.reissue({
						room,
						from: nodeRef(fleetOf(serverId), serverId, record.nodes[serverId]!.region),
						limit: allowed,
					});
				}
				return {
					next: tick.wait(
						{},
						{...record, nodes: {...record.nodes, [serverId]: {...record.nodes[serverId]!, listeners}}},
					),
					value: 'running',
				};
			}
			case 'detaching': {
				if (voiceStageTreeChildren(record, serverId).length > 0) {
					return {next: tick.advance(tick.pastDeadline ? 'deadline' : 'children_left'), value: 'running'};
				}
				await this.detachNode(room, record, fleet, serverId, record.tree_epoch + 1);
				const nodes = {...record.nodes};
				delete nodes[serverId];
				const drains = {...record.drains};
				delete drains[serverId];
				return {
					next: withVoiceStageTreeDepths({...record, nodes, drains}),
					value: drainEnd(drain, 'detached'),
				};
			}
			case 'releasing':
				return this.release(tick);
		}
	}

	private statusReader(
		room: string,
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
	): (id: string) => Promise<VoiceStageStatus | null> {
		const statuses = new Map<string, VoiceStageStatus>();
		return async (id) => {
			if (statuses.has(id)) return statuses.get(id)!;
			const fleetNode = fleet.nodes.find((node) => node.server.serverId === id);
			const result = await this.deps.nodes.status(nodeRef(fleetNode, id, record.nodes[id]?.region ?? ''), {room});
			if (result.status !== 'ok') return null;
			statuses.set(id, result.value);
			return result.value;
		};
	}

	private async attachNewRoot(tick: DrainTick): Promise<Mutation<VoiceStageEvacuationResult>> {
		const {room, record, fleet, linkShare, serverId, drain} = tick;
		const now = this.deps.now();
		const rootRegion = record.nodes[serverId]!.region;
		if (drain.new_root !== null && record.nodes[drain.new_root] !== undefined) {
			const status = await tick.statusOf(drain.new_root);
			if (status !== null && status.parent === serverId) {
				return {next: tick.advance('root_attached'), value: 'running'};
			}
			if (now - (drain.new_root_at ?? drain.since) < VOICE_OPS_STAGE_ATTACH_CONFIRM_MS) {
				return {next: tick.pastDeadline ? tick.advance('deadline') : tick.wait(), value: 'running'};
			}
			const fresh = record.nodes[drain.new_root]!;
			const cleared = {new_root: null, new_root_at: null};
			if (fresh.listeners === 0 && voiceStageTreeChildren(record, drain.new_root).length === 0) {
				await this.detachNode(room, record, fleet, drain.new_root, record.tree_epoch + 1);
				const nodes = {...record.nodes};
				delete nodes[drain.new_root];
				return {next: tick.wait(cleared, {...record, nodes}), value: 'running'};
			}
			return {next: tick.wait(cleared), value: 'running'};
		}
		const relays = voiceStageTreeChildren(record, serverId)
			.map((id) => ({id, cap: this.capacityOf(record, fleet, linkShare, id, 1)}))
			.filter((entry): entry is {id: string; cap: Capacity} => entry.cap !== null)
			.sort(
				(left, right) =>
					Number(record.nodes[right.id]!.region === rootRegion) -
						Number(record.nodes[left.id]!.region === rootRegion) ||
					voiceStageTreeChildren(record, right.id).length - voiceStageTreeChildren(record, left.id).length ||
					right.cap.egressFree - left.cap.egressFree ||
					compareText(left.id, right.id),
			);
		const best = relays.find((entry) => record.nodes[entry.id]!.region === rootRegion) ?? null;
		if (best !== null) {
			return {next: tick.advance('root_attached', {new_root: best.id, new_root_at: now}), value: 'running'};
		}
		const inTree = new Set(Object.keys(record.nodes));
		const regionalFresh = this.rankFresh(room, fleet, rootRegion, inTree, true)[0];
		const fallback = regionalFresh === undefined ? (relays[0] ?? null) : null;
		if (fallback !== null) {
			return {next: tick.advance('root_attached', {new_root: fallback.id, new_root_at: now}), value: 'running'};
		}
		if (tick.pastDeadline) return {next: tick.advance('deadline'), value: 'running'};
		const fresh = regionalFresh ?? this.rankFresh(room, fleet, rootRegion, inTree, false)[0];
		if (fresh === undefined) return {next: withoutDrain(record, serverId), value: 'no_capacity'};
		const treeEpoch = record.tree_epoch + 1;
		const freshId = fresh.server.serverId;
		const result = await this.attachPair(
			room,
			record,
			fleet,
			{child: freshId, parent: serverId},
			{tree_epoch: treeEpoch, root_epoch: record.root_epoch},
			{child: 'leaf', parent: 'root'},
		);
		if (!result.child || !result.parent) {
			if (result.child) await this.detachNode(room, record, fleet, freshId, treeEpoch);
			return {next: tick.wait(), value: 'running'};
		}
		const node = {...emptyNode(fresh, serverId, 1, now), state: 'attaching' as const};
		return {
			next: tick.wait({new_root: freshId, new_root_at: now}, {...record, nodes: {...record.nodes, [freshId]: node}}),
			value: 'running',
			rollback: async () => {
				await this.detachNode(room, record, fleet, freshId, treeEpoch);
			},
		};
	}

	private async reroot(tick: DrainTick): Promise<Mutation<VoiceStageEvacuationResult>> {
		const {room, record, fleet, serverId, drain} = tick;
		const newRoot = drain.new_root;
		if (newRoot === null || record.nodes[newRoot] === undefined) {
			return {next: tick.advance('root_lost', {new_root: null, new_root_at: null}), value: 'running'};
		}
		if (record.root === newRoot) return {next: tick.advance('rerooted'), value: 'running'};
		const rootEpoch = record.root_epoch + 1;
		const treeEpoch = record.tree_epoch + 1;
		const othersUnderOld = voiceStageTreeChildren(record, serverId).filter((id) => id !== newRoot);
		const result = await this.attachPair(
			room,
			record,
			fleet,
			{child: serverId, parent: newRoot},
			{tree_epoch: treeEpoch, root_epoch: rootEpoch},
			{child: othersUnderOld.length > 0 ? 'relay' : 'leaf', parent: 'root'},
			tick.memo,
		);
		if (!result.child || !result.parent) {
			return {next: tick.pastDeadline ? tick.advance('deadline') : tick.wait(), value: 'running'};
		}
		const nodes = {
			...record.nodes,
			[newRoot]: {...record.nodes[newRoot]!, parent: null, state: 'active' as const},
			[serverId]: {...record.nodes[serverId]!, parent: newRoot},
		};
		const rerooted = withVoiceStageTreeDepths({...record, root: newRoot, root_epoch: rootEpoch, nodes});
		return {
			next: tick.advance('rerooted', {}, rerooted),
			value: 'running',
			after: async () => {
				voiceStageRerootsTotal.inc('cause="drain"');
			},
		};
	}

	private async reparentChildren(tick: DrainTick): Promise<Mutation<VoiceStageEvacuationResult>> {
		const {room, record, fleet, linkShare, serverId, drain} = tick;
		const now = this.deps.now();
		if (voiceStageTreeChildren(record, serverId).length === 0) {
			return {next: tick.advance('children_moved', {reparents: []}), value: 'running'};
		}
		let working = record;
		const reparents: Array<VoiceStageReparent> = [];
		let moved = 0;
		for (const entry of drain.reparents) {
			if (working.nodes[entry.child]?.parent !== serverId || working.nodes[entry.parent] === undefined) continue;
			const [childStatus, parentStatus] = await Promise.all([tick.statusOf(entry.child), tick.statusOf(entry.parent)]);
			if (linkedTo(childStatus ?? undefined, entry.parent) && parentStatus?.children.includes(entry.child) === true) {
				working = withVoiceStageTreeDepths({
					...working,
					nodes: {...working.nodes, [entry.child]: {...working.nodes[entry.child]!, parent: entry.parent}},
				});
				moved += 1;
				continue;
			}
			if (now - entry.since < VOICE_OPS_STAGE_ATTACH_CONFIRM_MS) reparents.push(entry);
		}
		const after = async () => {
			if (moved > 0) voiceStageReparentsTotal.inc('cause="drain"', moved);
		};
		if (voiceStageTreeChildren(working, serverId).length === 0) {
			return {next: tick.advance('children_moved', {reparents: []}, working), value: 'running', after};
		}
		if (tick.pastDeadline && moved === 0) {
			return {next: tick.advance('deadline', {reparents: []}, working), value: 'running', after};
		}
		const pending = new Set(reparents.map((entry) => entry.child));
		let found = false;
		for (const child of voiceStageTreeChildren(working, serverId)) {
			if (pending.has(child)) continue;
			const parent = this.reparentTarget(working, fleet, linkShare, serverId, child);
			if (parent === null) continue;
			found = true;
			const treeEpoch = working.tree_epoch + 1;
			const result = await this.attachPair(
				room,
				working,
				fleet,
				{child, parent},
				{tree_epoch: treeEpoch, root_epoch: working.root_epoch},
				{child: roleOf(working, child), parent: parent === working.root ? 'root' : 'relay'},
				tick.memo,
			);
			if (result.child && result.parent) reparents.push({child, parent, tree_epoch: treeEpoch, since: now});
		}
		if (!found && reparents.length === 0) return {next: withoutDrain(working, serverId), value: 'no_capacity', after};
		return {next: tick.wait({reparents}, working), value: 'running', after};
	}

	private reparentTarget(
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
		linkShare: number,
		serverId: string,
		child: string,
	): string | null {
		const alive = (id: string) =>
			id !== serverId && servesTree(fleet.nodes.find((node) => node.server.serverId === id));
		return this.parentFor(record, fleet, linkShare, child, new Set([serverId, ...Object.keys(record.drains)]), alive);
	}

	private rootCandidates(
		room: string,
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
		linkShare: number,
		serverId: string,
	): Array<string> {
		const relays = voiceStageTreeChildren(record, serverId).filter(
			(id) => this.capacityOf(record, fleet, linkShare, id, 1) !== null,
		);
		const fresh = this.rankFresh(
			room,
			fleet,
			record.nodes[serverId]!.region,
			new Set(Object.keys(record.nodes)),
			false,
		);
		return [...relays, ...fresh.map((node) => node.server.serverId)];
	}

	private async release(tick: DrainTick): Promise<Mutation<VoiceStageEvacuationResult>> {
		const {room, record, fleet, serverId, drain, stored} = tick;
		const epoch = record.tree_epoch + 1;
		const value = drainEnd(drain, 'released');
		const counted = async () => {
			voiceStageReleasesTotal.inc(`kind="${drain.kind}"`);
		};
		if (record.root === serverId) {
			await this.detachAll(room, record, fleet, epoch);
			return {
				next: null,
				value,
				after: async () => {
					await counted();
					await this.dropRecord(room, stored);
				},
			};
		}
		const subtree = voiceStageTreeSubtree(record, serverId);
		const order = [...subtree].sort(
			(left, right) => record.nodes[right]!.depth - record.nodes[left]!.depth || compareText(left, right),
		);
		for (const id of order) await this.detachNode(room, record, fleet, id, epoch);
		const nodes = Object.fromEntries(Object.entries(record.nodes).filter(([id]) => !subtree.has(id)));
		return {next: withVoiceStageTreeDepths({...record, nodes}), value, after: counted};
	}

	private async maintainRoom(room: string, fleet: VoiceStageFleet, linkShare: number): Promise<VoiceStageTree | null> {
		const peek = await this.deps.store.read(room);
		if (peek === null) {
			await this.deps.store.forget(room);
			return null;
		}
		const statuses = new Map<string, VoiceStageStatus>();
		await Promise.all(
			Object.entries(peek.record.nodes).map(async ([id, node]) => {
				const fleetNode = fleet.nodes.find((entry) => entry.server.serverId === id);
				const result = await this.deps.nodes.status(nodeRef(fleetNode, id, node.region), {room});
				const failureKey = `${room}\u0000${id}`;
				if (result.status === 'ok') {
					statuses.set(id, result.value);
					this.firstFailure.delete(failureKey);
				} else if (!this.firstFailure.has(failureKey)) {
					this.firstFailure.set(failureKey, this.deps.now());
				}
			}),
		);
		const affinity = await this.deps.store.affinityServer(room);
		const rootDead = this.dead(room, fleet, peek.record.root);
		if (affinity === null || (peek.record.nodes[affinity] === undefined && !rootDead)) {
			await this.close(room);
			return null;
		}
		return this.mutate(room, (stored, memo) => this.repair(room, stored, fleet, linkShare, statuses, memo));
	}

	private dead(room: string, fleet: VoiceStageFleet, serverId: string): boolean {
		const fleetNode = fleet.nodes.find((node) => node.server.serverId === serverId);
		if (fleetNode === undefined || !fleetNode.view.up) return true;
		const failedAt = this.firstFailure.get(`${room}\u0000${serverId}`);
		return failedAt !== undefined && this.deps.now() - failedAt >= VOICE_STAGE_DEAD_MS;
	}

	private async repair(
		room: string,
		stored: StoredVoiceStageTree | null,
		fleet: VoiceStageFleet,
		linkShare: number,
		statuses: ReadonlyMap<string, VoiceStageStatus>,
		memo: LinkMemo,
	): Promise<Mutation<VoiceStageTree | null>> {
		if (stored === null) return {next: null, value: null};
		const now = this.deps.now();
		let record = stored.record;
		const counters = {lapse: 0, dead: 0, root: 0};
		const alive = (id: string) => !this.dead(room, fleet, id);
		const repairs = new Map<string, VoiceStageReparent>();
		for (const entry of record.repairs) {
			if (linkedTo(statuses.get(entry.child), entry.parent)) continue;
			if (now - entry.since < VOICE_OPS_STAGE_ATTACH_CONFIRM_MS) repairs.set(entry.child, entry);
		}
		const linked = (child: string, parent: string, treeEpoch: number) => {
			repairs.set(child, {child, parent, tree_epoch: treeEpoch, since: now});
		};
		const withRepairs = (base: VoiceStageTree): VoiceStageTree =>
			withVoiceStageTreeDepths({...base, repairs: [...repairs.values()]});

		if (!alive(record.root)) {
			const promoted = this.promoteRoot(record, fleet, linkShare, alive);
			if (promoted === null) {
				await this.detachAll(room, record, fleet, record.tree_epoch + 1);
				return {next: null, value: null, after: async () => this.dropRecord(room, stored)};
			}
			record = promoted.record;
			const newRoot = record.root;
			const epochs = {tree_epoch: record.tree_epoch + 1, root_epoch: record.root_epoch};
			await this.sendRoot(room, record, fleet, epochs, memo);
			for (const child of promoted.reattach) {
				repairs.delete(child);
				const result = await this.attachPair(
					room,
					record,
					fleet,
					{child, parent: newRoot},
					epochs,
					{child: roleOf(record, child), parent: 'root'},
					memo,
				);
				if (result.child && result.parent) linked(child, newRoot, epochs.tree_epoch);
			}
			const next = withRepairs(record);
			return {
				next,
				value: next,
				after: async () => {
					voiceStageRerootsTotal.inc('cause="dead"');
					if (promoted.reattach.length > 0) voiceStageReparentsTotal.inc('cause="dead"', promoted.reattach.length);
				},
			};
		}

		const rootStatus = statuses.get(record.root);
		if (
			rootStatus !== undefined &&
			(rootStatus.role !== 'root' || rootStatus.root_epoch < record.root_epoch) &&
			(await this.sendRoot(
				room,
				record,
				fleet,
				{tree_epoch: record.tree_epoch + 1, root_epoch: record.root_epoch},
				memo,
			))
		) {
			counters.root += 1;
		}

		for (const id of Object.keys(record.nodes)) {
			if (id === record.root || alive(id) || record.nodes[id] === undefined) continue;
			const orphans = voiceStageTreeChildren(record, id);
			for (const child of orphans) {
				const parent = this.parentFor(record, fleet, linkShare, child, new Set([id]), alive);
				if (parent === null) continue;
				const treeEpoch = record.tree_epoch + 1;
				const result = await this.attachPair(
					room,
					record,
					fleet,
					{child, parent},
					{tree_epoch: treeEpoch, root_epoch: record.root_epoch},
					{child: roleOf(record, child), parent: parent === record.root ? 'root' : 'relay'},
					memo,
				);
				if (!result.child || !result.parent) continue;
				record = withVoiceStageTreeDepths({
					...record,
					nodes: {...record.nodes, [child]: {...record.nodes[child]!, parent}},
				});
				linked(child, parent, treeEpoch);
				counters.dead += 1;
			}
			if (voiceStageTreeChildren(record, id).length === 0) {
				const nodes = {...record.nodes};
				delete nodes[id];
				const drains = {...record.drains};
				delete drains[id];
				record = withVoiceStageTreeDepths({...record, nodes, drains});
			}
		}

		const reparenting = new Set(Object.values(record.drains).flatMap((drain) => drain.reparents.map((r) => r.child)));
		const newRoots = new Set(Object.values(record.drains).map((drain) => drain.new_root));
		for (const [id, node] of Object.entries(record.nodes)) {
			if (id === record.root || node.parent === null || node.state === 'attaching') continue;
			if (reparenting.has(id) || newRoots.has(id) || repairs.has(id)) continue;
			const status = statuses.get(id);
			if (status === undefined || (linkedTo(status, node.parent) && status.role !== 'root')) continue;
			if (!statuses.has(node.parent)) continue;
			const parent = this.repairParent(record, fleet, linkShare, id, node.parent, status, alive);
			if (parent === null) continue;
			const treeEpoch = record.tree_epoch + 1;
			const result = await this.attachPair(
				room,
				record,
				fleet,
				{child: id, parent},
				{tree_epoch: treeEpoch, root_epoch: record.root_epoch},
				{child: roleOf(record, id), parent: parent === record.root ? 'root' : 'relay'},
				memo,
			);
			if (!result.child || !result.parent) continue;
			record = withVoiceStageTreeDepths({...record, nodes: {...record.nodes, [id]: {...node, parent}}});
			linked(id, parent, treeEpoch);
			counters.lapse += 1;
		}
		record = withRepairs(record);

		let measuredBps = 0;
		let linkSampled = false;
		let speakers = 0;
		const nodes: Record<string, VoiceStageTreeNode> = {};
		for (const [id, node] of Object.entries(record.nodes)) {
			const status = statuses.get(id);
			const children = voiceStageTreeChildren(record, id).length;
			const fleetNode = fleet.nodes.find((entry) => entry.server.serverId === id);
			let next: VoiceStageTreeNode = {...node, arrivals: keptArrivals(node.arrivals, 0, now)};
			if (status !== undefined) {
				speakers = Math.max(speakers, status.speakers);
				if (status.children.length > 0) {
					linkSampled = true;
					measuredBps = Math.max(measuredBps, Math.ceil(status.egress_bps / status.children.length));
				}
				const arrived = Math.max(0, status.listeners - node.listeners);
				next = {
					...next,
					listeners: status.listeners,
					local_speakers: status.local_speakers ?? 0,
					pending: Math.max(0, node.pending - arrived),
					arrivals: keptArrivals(node.arrivals, arrived, now),
				};
				if (node.state === 'attaching' && linkedTo(status, node.parent)) next = {...next, state: 'active'};
			}
			if (now - node.pending_at > VOICE_STAGE_PENDING_GRACE_MS) next = {...next, pending: 0};
			if (fleetNode !== undefined) {
				next = {
					...next,
					budget: {sessions: sessionsCeiling(fleetNode.view), egress_bps: budgetEgress(fleetNode.view)},
				};
			}
			const idle =
				id !== record.root &&
				children === 0 &&
				status !== undefined &&
				status.listeners === 0 &&
				next.pending === 0 &&
				record.drains[id] === undefined &&
				!Object.values(record.drains).some((drain) => drain.new_root === id);
			next = {...next, idle_since: idle ? (node.idle_since ?? now) : null};
			nodes[id] = next;
		}
		const drains = Object.fromEntries(
			Object.entries(record.drains).filter(([, drain]) => now - drain.touched_at < VOICE_STAGE_DRAIN_STALE_MS),
		);
		for (const id of Object.keys(record.drains)) {
			if (drains[id] === undefined && nodes[id] !== undefined)
				nodes[id] = {...nodes[id]!, state: undrainedState(record.drains[id])};
		}
		record = {
			...record,
			nodes,
			drains,
			stream_bps: Math.max(VOICE_STAGE_STREAM_BPS_FLOOR, measuredBps),
			measured_bps: measuredBps,
			listener_rate: nextListenerRate(record.listener_rate, measuredBps, now),
			load: {
				audio_bps: record.load.audio_bps,
				speakers: statuses.size > 0 ? speakers : record.load.speakers,
				samples: keptSamples(record.load.samples, linkSampled ? {at: now, bps: measuredBps} : null, now),
			},
		};

		const shrink = Object.entries(record.nodes)
			.filter(([, node]) => node.idle_since !== null && now - node.idle_since >= VOICE_STAGE_IDLE_LEAF_MS)
			.map(([id]) => id);
		for (const id of shrink) {
			await this.detachNode(room, record, fleet, id, record.tree_epoch + 1);
			const remaining = {...record.nodes};
			delete remaining[id];
			record = withVoiceStageTreeDepths({...record, nodes: remaining});
		}

		const target = rootTarget(fleet, record);
		const unchanged =
			counters.root === 0 && serializeVoiceStageTree({...record, tree_epoch: stored.record.tree_epoch}) === stored.raw;
		if (unchanged) {
			await this.deps.store.refresh(room, target, record.load);
			return {next: null, value: record};
		}
		return {
			next: record,
			value: record,
			after: async () => {
				if (counters.lapse > 0) voiceStageReparentsTotal.inc('cause="lapse"', counters.lapse);
				if (counters.dead > 0) voiceStageReparentsTotal.inc('cause="dead"', counters.dead);
			},
		};
	}

	private promoteRoot(
		record: VoiceStageTree,
		fleet: VoiceStageFleet,
		linkShare: number,
		alive: (serverId: string) => boolean,
	): {record: VoiceStageTree; reattach: Array<string>} | null {
		const oldRoot = record.root;
		const rootRegion = record.nodes[oldRoot]!.region;
		const candidates = voiceStageTreeChildren(record, oldRoot)
			.filter(alive)
			.map((id) => ({id, cap: this.capacityOf(record, fleet, linkShare, id, 0)}))
			.sort(
				(left, right) =>
					Number(record.nodes[right.id]!.region === rootRegion) -
						Number(record.nodes[left.id]!.region === rootRegion) ||
					Number(right.cap !== null) - Number(left.cap !== null) ||
					voiceStageTreeChildren(record, right.id).length - voiceStageTreeChildren(record, left.id).length ||
					(right.cap?.egressFree ?? 0) - (left.cap?.egressFree ?? 0) ||
					compareText(left.id, right.id),
			);
		const best = candidates[0];
		if (best === undefined) return null;
		const siblings = voiceStageTreeChildren(record, oldRoot).filter((id) => id !== best.id && alive(id));
		const nodes: Record<string, VoiceStageTreeNode> = {};
		for (const [id, node] of Object.entries(record.nodes)) {
			if (id === oldRoot) continue;
			if (id === best.id) nodes[id] = {...node, parent: null, state: 'active'};
			else if (siblings.includes(id)) nodes[id] = {...node, parent: best.id};
			else nodes[id] = node;
		}
		const drains = {...record.drains};
		delete drains[oldRoot];
		const promoted = withVoiceStageTreeDepths({
			...record,
			root: best.id,
			root_epoch: record.root_epoch + 1,
			nodes,
			drains,
		});
		return {record: promoted, reattach: siblings.filter((id) => promoted.nodes[id] !== undefined)};
	}
}

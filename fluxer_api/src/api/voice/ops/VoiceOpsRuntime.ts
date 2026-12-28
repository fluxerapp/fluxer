// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {hostname} from 'node:os';
import {createUserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import type {RoomListing} from '@app/api/infrastructure/ILiveKitService';
import {
	isDMRoom,
	parseRoomName,
	voiceParticipantIdentity,
	voiceRoomName,
} from '@app/api/infrastructure/VoiceRoomContext';
import {VoiceRoomStore} from '@app/api/infrastructure/VoiceRoomStore';
import {Logger} from '@app/api/Logger';
import {
	getFluxerVoiceQosResources,
	getGatewayService,
	getKVClient,
	getLiveKitServiceInstance,
	getSnowflakeService,
	getVoiceAvailabilityService,
	getVoiceRoomStoreInstance,
	getVoiceServerHealth,
	getVoiceTopology,
} from '@app/api/middleware/ServiceRegistry';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import {fluxerVoiceActive} from '@app/api/voice/FluxerVoiceActivation';
import type {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import {createFluxerVoiceStageEngine, type FluxerVoiceStageEngine} from '@app/api/voice/FluxerVoiceStageEngine';
import {FluxerVoiceStageNodeClient, VOICE_STAGE_CAPABILITY} from '@app/api/voice/FluxerVoiceStageNodeClient';
import {
	FluxerVoiceStageTree,
	type VoiceStageFleet,
	type VoiceStageListenerMover,
} from '@app/api/voice/FluxerVoiceStageTree';
import {FluxerVoiceStageTreeStore} from '@app/api/voice/FluxerVoiceStageTreeStore';
import type {VoiceOpsAdminBackend} from '@app/api/voice/ops/VoiceOpsAdminBackend';
import {
	VOICE_API_CAPABILITIES,
	VOICE_API_POD_HEARTBEAT_MS,
	VoiceOpsBuildRegistry,
} from '@app/api/voice/ops/VoiceOpsBuildRegistry';
import {VoiceOpsConfig} from '@app/api/voice/ops/VoiceOpsConfig';
import {VoiceOpsConnGrants, VoiceOpsTokenMinter} from '@app/api/voice/ops/VoiceOpsConnGrants';
import {VoiceOpsDirectory} from '@app/api/voice/ops/VoiceOpsDirectory';
import {drainRoomsSettled} from '@app/api/voice/ops/VoiceOpsDrainRooms';
import {VoiceOpsEventGate} from '@app/api/voice/ops/VoiceOpsEventGate';
import {
	VOICE_OPS_ACTIVE_JOBS_KEY,
	VOICE_OPS_ROOM_LOCK_TTL_SECONDS,
	VoiceOpsExecutor,
} from '@app/api/voice/ops/VoiceOpsExecutor';
import {VoiceOpsFleetReader} from '@app/api/voice/ops/VoiceOpsFleetReader';
import {VoiceOpsFollow, voiceOpsCallFollowSubjects} from '@app/api/voice/ops/VoiceOpsFollow';
import {setVoiceOpsRuntime, type VoiceOpsRuntimeHooks} from '@app/api/voice/ops/VoiceOpsHooks';
import type {VoiceOpsJob} from '@app/api/voice/ops/VoiceOpsJobModel';
import {VoiceOpsJobRepository} from '@app/api/voice/ops/VoiceOpsJobRepository';
import {
	VOICE_MIG_DEAD_HOME_POLL_MS,
	VOICE_MIG_LEASE_CALL_TIMEOUT_MS,
	VOICE_MIG_LEASE_RENEW_MS,
	VoiceOpsLeaseRenewer,
} from '@app/api/voice/ops/VoiceOpsLease';
import {VoiceOpsLegacyReplace} from '@app/api/voice/ops/VoiceOpsLegacyReplace';
import {
	voiceOpsBreakerPausedGaugeValues,
	voiceOpsBreakerPausedJobs,
	voiceOpsDrainEtaSeconds,
	voiceOpsDrainGaugeValues,
	voiceOpsDrainRoomsRemaining,
	voiceOpsJobGaugeValues,
	voiceOpsJobs,
	voiceOpsMovesEnabled,
	voiceOpsRoomStepAgeGaugeValues,
	voiceOpsRoomStepAgeSeconds,
	voiceTopologySpanAgeGaugeValues,
	voiceTopologySpanAgeSeconds,
	voiceTopologySpannedGaugeValues,
	voiceTopologySpannedRooms,
	voiceTopologySpanOverdueGaugeValues,
	voiceTopologySpanOverdueSeconds,
} from '@app/api/voice/ops/VoiceOpsMetrics';
import {VoiceOpsNodeClient, type VoiceOpsNodeRef} from '@app/api/voice/ops/VoiceOpsNodeClient';
import {VoiceOpsNodeStates} from '@app/api/voice/ops/VoiceOpsNodeStates';
import {voiceOpsOwnerFor} from '@app/api/voice/ops/VoiceOpsOwnerFor';
import {recordVoiceOpsTokenRpc, VoiceOpsPacer} from '@app/api/voice/ops/VoiceOpsPacer';
import {VoiceOpsPinIndex, VoiceOpsPinRepository, voiceOpsRoomPinSubject} from '@app/api/voice/ops/VoiceOpsPins';
import {
	guardVoiceOpsCanary,
	markVoiceOpsCanaryNodeStopping,
	recordVoiceOpsCanaryNodeRestart,
	recordVoiceOpsCanarySessionEnd,
	runVoiceOpsAutobalance,
	steerVoiceOpsCanary,
} from '@app/api/voice/ops/VoiceOpsPolicies';
import {drainVoiceOpsRegionQueue} from '@app/api/voice/ops/VoiceOpsRegionQueue';
import {VoiceOpsServerMoved} from '@app/api/voice/ops/VoiceOpsServerMoved';
import {VoiceOpsService} from '@app/api/voice/ops/VoiceOpsService';
import {
	type VoiceSpanMemberLoad,
	voiceRoomTopologyLimits,
	voiceSpanLinkMinor,
} from '@app/api/voice/ops/VoiceOpsSpanBudget';
import {voiceOpsLiveSpanSatellites, voiceOpsSpill} from '@app/api/voice/ops/VoiceOpsSpill';
import {VOICE_OPS_STANDBY_TICK_MS, VoiceOpsStandbys} from '@app/api/voice/ops/VoiceOpsStandbys';
import {queueVoiceOpsStaleRoom, VoiceOpsSweep} from '@app/api/voice/ops/VoiceOpsSweep';
import {VoiceOpsTopologyRepair, voiceOpsRepairCounts} from '@app/api/voice/ops/VoiceOpsTopologyRepair';
import {
	isVoiceRoomSpanned,
	VoiceRoomMoveLock,
	type VoiceRoomNode,
	VoiceRoomTopologyStore,
	voiceRoomSurvivors,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import {VoiceQosNodePolicyStore} from '@app/api/voice/qos/VoiceQosNodePolicyStore';
import {getVoiceQosService} from '@app/api/voice/qos/VoiceQosRuntime';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {healthOf} from '@app/api/voice/VoiceServerHealth';
import {API_CODE_VERSION} from '@fluxer/constants/src/AppConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const EXECUTOR_TICK_MS = 1_000;
const SLOW_TICK_MS = 10_000;
const SWEEP_TICK_MS = 60_000;
const STATE_REFRESH_MS = 2_000;
const PINS_REFRESH_MS = 10_000;
const LEASE_TICK_LOCK = 'voice:ops:lease_tick';
const LEASE_TICK_LOCK_TTL_SECONDS = 2;
const SWEEP_LOCK = 'voice:ops:sweep_lock';
const SWEEP_LOCK_TTL_SECONDS = 55;
const RECONCILE_LOCK = 'voice:ops:reconcile_lock';
const RECONCILE_LOCK_TTL_SECONDS = 9;
const RESCUE_TICK_LOCK = 'voice:ops:rescue_tick';
const RESCUE_TICK_LOCK_TTL_SECONDS = 15;
const STANDBY_TICK_LOCK = 'voice:ops:standby_tick';
const STANDBY_TICK_LOCK_TTL_SECONDS = 2;
const SPILL_MARK_PREFIX = 'voice:ops:spill';
const SPILL_RETRY_SECONDS = 30;

function apiBuild(): string {
	return process.env.BUILD_VERSION?.trim() || `api-${API_CODE_VERSION}`;
}

const VOICE_OPS_POD_ID = `${hostname()}:${process.pid}`;

interface VoiceOpsParts {
	kv: IKVProvider;
	fluxerVoice: FluxerVoiceService;
	nodeLoad: FluxerVoiceNodeLoad;
	config: VoiceOpsConfig;
	nodes: VoiceOpsNodeClient;
	states: VoiceOpsNodeStates;
	directory: VoiceOpsDirectory;
	topology: VoiceRoomTopologyStore;
	locks: VoiceRoomMoveLock;
	grants: VoiceOpsConnGrants;
	pins: VoiceOpsPinIndex;
	follow: VoiceOpsFollow;
	fleet: VoiceOpsFleetReader;
	builds: VoiceOpsBuildRegistry;
	store: VoiceOpsJobRepository;
	service: VoiceOpsService;
	gate: VoiceOpsEventGate;
	lease: VoiceOpsLeaseRenewer;
	repair: VoiceOpsTopologyRepair;
	legacyReplace: VoiceOpsLegacyReplace;
	serverMoved: VoiceOpsServerMoved;
	servers: () => Array<VoiceServerRecord>;
	pacer: VoiceOpsPacer;
	stageStore: FluxerVoiceStageTreeStore;
	stageTree: FluxerVoiceStageTree;
	stage: FluxerVoiceStageEngine;
}

interface VoiceOpsRuntimeState {
	resources: object;
	parts: VoiceOpsParts;
	heartbeat: ReturnType<typeof setInterval>;
}

let state: VoiceOpsRuntimeState | null = null;

function regionOf(parts: VoiceOpsParts, serverId: string): {serverId: string; regionId: string} | null {
	const ref = parts.directory.ref(serverId);
	return ref === null ? null : {serverId: ref.serverId, regionId: ref.regionId};
}

async function listRooms(
	fluxerVoice: FluxerVoiceService,
	node: {regionId: string; serverId: string},
): Promise<RoomListing | null> {
	const listed = await fluxerVoice.listRooms(node);
	return listed.status === 'ok' ? {rooms: listed.rooms, unlisted: listed.unlisted} : null;
}

function build(resources: NonNullable<ReturnType<typeof getFluxerVoiceQosResources>>): VoiceOpsParts | null {
	const availability = getVoiceAvailabilityService();
	const roomStore = getVoiceRoomStoreInstance();
	const voiceTopology = getVoiceTopology();
	if (availability === null || voiceTopology === null || !(roomStore instanceof VoiceRoomStore)) return null;
	const fluxerVoice = resources.tokens;
	const nodeLoad = resources.nodeLoad;
	const kv = getKVClient();
	const config = new VoiceOpsConfig(kv);
	const nodes = new VoiceOpsNodeClient(fluxerVoice, nodeLoad);
	const states = new VoiceOpsNodeStates(new VoiceQosNodePolicyStore(kv), kv, nodes, nodeLoad);
	const qosControl = getVoiceQosService()?.control ?? null;
	const directory = new VoiceOpsDirectory(voiceTopology, nodeLoad, availability, states, qosControl, config);
	const topology = new VoiceRoomTopologyStore(kv, roomStore.fluxerVoice, async (members) =>
		voiceRoomTopologyLimits(
			members.map((member) => spanMemberLoad(nodeLoad, member)),
			(await getInstanceConfigRepository().getFluxerVoiceConfig()).stage_link_share,
		),
	);
	const locks = new VoiceRoomMoveLock(kv, VOICE_OPS_ROOM_LOCK_TTL_SECONDS);
	const grants = new VoiceOpsConnGrants(kv);
	const pins = new VoiceOpsPinIndex(new VoiceOpsPinRepository());
	const fleet = new VoiceOpsFleetReader(
		directory,
		nodes,
		(node) => listRooms(fluxerVoice, node),
		qosControl,
		topology,
		kv,
	);
	const builds = new VoiceOpsBuildRegistry(kv);
	const store = new VoiceOpsJobRepository();
	const servers = () => voiceTopology.listFluxerVoiceServers();
	const service = new VoiceOpsService({
		store,
		kvClient: kv,
		config,
		builds,
		fleet,
		pins,
		states,
		locks,
		home: async (room) => {
			const stored = await topology.read(room);
			if (stored !== null) return {serverId: stored.record.home, regionId: stored.record.home_region};
			const target = roomTargetOf(room);
			if (target === null) return null;
			const affinity = await roomStore.fluxerVoice.get(target.guildId, target.channelId);
			return affinity === null ? null : {serverId: affinity.serverId, regionId: affinity.regionId};
		},
		node: (serverId) => directory.ref(serverId),
		stageHolds: (room, serverId) => stageTree.holds(room, serverId),
		newJobId: async () => (await getSnowflakeService().generate()).toString(),
		now: Date.now,
	});
	const gate = new VoiceOpsEventGate(topology, locks, kv, grants, async (room, stored) =>
		voiceOpsRepairCounts(await repair.endEmptySpan(room, stored)),
	);
	const reprobeHome = async (node: VoiceOpsNodeRef) => {
		const server = voiceTopology.getFluxerVoiceServer(node.regionId, node.serverId);
		const health = getVoiceServerHealth();
		if (server === null || health === null) return;
		await health.reprobe(server, VOICE_MIG_LEASE_CALL_TIMEOUT_MS);
	};
	const lease = new VoiceOpsLeaseRenewer(topology, nodes, kv, Date.now, (node) => {
		reprobeHome(node).catch((error: unknown) => {
			Logger.warn(
				{error, serverId: node.serverId},
				'fluxer_voice probe of a home that failed its lease renewal failed',
			);
		});
	});
	const repair = new VoiceOpsTopologyRepair({
		topology,
		locks,
		nodes,
		directory,
		kvClient: kv,
		lease: (room) => lease.lease(room),
		leaseHome: (room, record) => lease.renewHome(room, record),
		deposeHome: (node, room, homeEpoch) => lease.depose(node, room, homeEpoch),
		homeHealth: (node) => healthOf(getVoiceServerHealth(), node),
		reprobeHome,
		migrateMode: async (node) => (await states.read(node)).migrateMode,
		restart: async (serverId) => {
			const node = directory.ref(serverId);
			return node === null ? null : states.restart(node);
		},
		now: Date.now,
	});
	const legacyReplace = new VoiceOpsLegacyReplace(kv, () => getGatewayService(), Date.now);
	const serverMoved = new VoiceOpsServerMoved(() => getGatewayService(), Date.now);
	const pacer = new VoiceOpsPacer(kv, VOICE_OPS_ROOM_LOCK_TTL_SECONDS);
	const stageStore = new FluxerVoiceStageTreeStore(kv, topology);
	const stageTree = new FluxerVoiceStageTree({
		kvClient: kv,
		store: stageStore,
		locks,
		nodes: new FluxerVoiceStageNodeClient(fluxerVoice, nodeLoad),
		pacer,
		fleet: async () => {
			await states.refreshUnknown(servers().map(nodeRef));
			return stageFleet(directory, nodeLoad, availability, servers());
		},
		linkShare: async () => (await getInstanceConfigRepository().getFluxerVoiceConfig()).stage_link_share,
		weights: () => config.cachedSnapshot().weights,
		listeners: stageListenerMover(),
		now: Date.now,
		sleep: (ms) => new Promise((resolve) => setTimeout(resolve, ms)),
	});
	const stage = createFluxerVoiceStageEngine({tree: stageTree, store: stageStore, nodeLoad, grants});
	return {
		kv,
		fluxerVoice,
		nodeLoad,
		config,
		nodes,
		states,
		directory,
		topology,
		locks,
		grants,
		pins,
		follow: new VoiceOpsFollow(kv),
		fleet,
		builds,
		store,
		service,
		gate,
		lease,
		repair,
		legacyReplace,
		serverMoved,
		servers,
		pacer,
		stageStore,
		stageTree,
		stage,
	};
}

function spanMemberLoad(nodeLoad: FluxerVoiceNodeLoad, member: VoiceRoomNode): VoiceSpanMemberLoad {
	return {
		egressBudgetBps: nodeLoad.freshReport(member)?.egressBudgetBps ?? null,
		linkBps: nodeLoad.expectedLinkBps(member),
		roomHardMax: nodeLoad.roomConnectionsHardMax(member),
		linkMinor: voiceSpanLinkMinor(nodeLoad.capabilityList(member)),
	};
}

async function startSpill(
	parts: VoiceOpsParts,
	room: string,
	home: {serverId: string; regionId: string},
	satellite: {serverId: string; regionId: string},
): Promise<boolean> {
	if (!(await parts.kv.setnx(`${SPILL_MARK_PREFIX}:${room}`, satellite.serverId, SPILL_RETRY_SECONDS))) return false;
	return (await parts.service.spill(room, home, satellite, `overflow:${home.serverId}`)) !== null;
}

const STAGE_FLEET_CONTEXT = {requestingUserId: createUserID(0n)};

function nodeRef(server: VoiceServerRecord): {regionId: string; serverId: string} {
	return {regionId: server.regionId, serverId: server.serverId};
}

function stageFleet(
	directory: VoiceOpsDirectory,
	nodeLoad: FluxerVoiceNodeLoad,
	availability: NonNullable<ReturnType<typeof getVoiceAvailabilityService>>,
	servers: Array<VoiceServerRecord>,
): VoiceStageFleet {
	const byServer = new Map(servers.map((server) => [server.serverId, server]));
	const nodes = directory.views().flatMap((view) => {
		const server = byServer.get(view.serverId);
		if (server === undefined || !availability.isServerAccessible(server, STAGE_FLEET_CONTEXT)) return [];
		return [
			{
				server,
				view,
				info: directory.info(view.serverId),
				stage: nodeLoad.capability(server, VOICE_STAGE_CAPABILITY) === 'supported',
				loadAt: nodeLoad.readAt(server),
			},
		];
	});
	return {nodes, regions: availability.getFluxerVoiceRegions(STAGE_FLEET_CONTEXT)};
}

function stageListenerMover(): VoiceStageListenerMover {
	return {
		async reissue({room, from, limit}) {
			const target = roomTargetOf(room);
			if (target === null || target.guildId === undefined) return 0;
			try {
				return await getGatewayService().voiceStageReissueListeners({
					guildId: target.guildId,
					channelId: target.channelId,
					serverId: from.serverId,
					limit,
				});
			} catch (error) {
				Logger.warn({error, room, serverId: from.serverId}, 'stage listener reissue through the gateway failed');
				return 0;
			}
		},
	};
}

function roomTargetOf(room: string) {
	const context = parseRoomName(room);
	if (context === null) return null;
	return {guildId: isDMRoom(context) ? undefined : context.guildId, channelId: context.channelId};
}

function hooksFor(parts: VoiceOpsParts): VoiceOpsRuntimeHooks {
	let refreshedAt = 0;
	let pinsRefreshedAt = 0;
	return {
		placement: {
			async prepare() {
				const now = Date.now();
				if (now - pinsRefreshedAt >= PINS_REFRESH_MS) {
					pinsRefreshedAt = now;
					await parts.pins.refresh();
				}
				if (now - refreshedAt < STATE_REFRESH_MS) {
					await parts.states.refreshUnknown(parts.servers().map(nodeRef));
					return;
				}
				refreshedAt = now;
				await parts.config.read();
				await parts.states.refresh(parts.servers().map(nodeRef));
			},
			eligible: (serverId) => parts.states.cached(serverId).adminState === 'active',
			nodeState: (serverId) => {
				const cached = parts.states.cached(serverId);
				return {
					adminState: cached.adminState,
					labels: cached.labels,
					recentMovesIn: parts.directory.recentMovesInOf(serverId),
				};
			},
			pins: (room) => parts.pins.match(voiceOpsRoomPinSubject(room)),
			follow: (room, userId) => {
				const subject = voiceOpsRoomPinSubject(room);
				return parts.follow.read(voiceOpsCallFollowSubjects({room, ...subject, userId}), subject.guildId === null);
			},
			weights: () => parts.config.cachedSnapshot().weights,
			steer: (candidates, selectionKey) =>
				steerVoiceOpsCanary(candidates, parts.config.cachedSnapshot().canary, selectionKey, (serverId) =>
					parts.directory.buildOf(serverId),
				),
			keepsRooms: (serverId) => parts.states.cached(serverId).adminState !== 'maintenance',
			async home(room) {
				const stored = await parts.topology.read(room);
				return stored === null ? null : {serverId: stored.record.home, regionId: stored.record.home_region};
			},
			ownerFor: (room, userId, connectionId) =>
				voiceOpsOwnerFor(
					{
						legacyReplace: parts.legacyReplace,
						topology: parts.topology,
						restarts: parts.repair,
						locks: parts.locks,
						grants: parts.grants,
						regionOf: (serverId) => regionOf(parts, serverId),
						now: Date.now,
					},
					room,
					userId,
					connectionId,
				),
			staleRoom: (room) => queueVoiceOpsStaleRoom(parts.kv, room),
			async satellites(room) {
				const stored = await parts.topology.read(room);
				return stored === null ? [] : voiceOpsLiveSpanSatellites(stored.record, Date.now());
			},
			async survivors(room) {
				const stored = await parts.topology.read(room);
				if (stored === null) return [];
				const lost = await parts.repair.healRestarts(room, stored);
				return voiceRoomSurvivors(stored.record).filter((survivor) => !lost.has(survivor.serverId));
			},
			spill: (request) =>
				voiceOpsSpill(
					{
						topology: parts.topology,
						restarts: parts.repair,
						endpointOf: (serverId) => parts.directory.info(serverId)?.endpoint ?? '',
						startSpan: (room, home, satellite) => startSpill(parts, room, home, satellite),
						now: Date.now,
					},
					request,
				),
		},
		eventGate: parts.gate,
		recordGrant: (inputs) => parts.grants.record(inputs),
		recordStreamServer: (connectionId, serverId) => parts.grants.noteStreamServer(connectionId, serverId),
		async nativeDesktopOf(connectionId) {
			return (await parts.grants.read(connectionId))?.nativeDesktop ?? null;
		},
		async grantServerOf(connectionId) {
			return (await parts.grants.read(connectionId))?.server ?? null;
		},
		replaceResult: (result) => parts.legacyReplace.result(result),
		legacyReplaceReady: () => parts.legacyReplace.capable(),
		tokenRpc: (durationMs, minted) => recordVoiceOpsTokenRpc(parts.kv, durationMs, minted, Date.now()),
		async sessionEnded(serverId, reason) {
			await recordVoiceOpsCanarySessionEnd(parts.kv, (await parts.config.read()).canary, serverId, reason);
		},
		async nodeStopping(server, stopGraceMs) {
			await markVoiceOpsCanaryNodeStopping(parts.kv, (await parts.config.read()).canary, server.serverId);
			const bootId = parts.nodeLoad.migrate(server)?.boot_id ?? null;
			const result = await parts.service.evacuate(
				{regionId: server.regionId, serverId: server.serverId},
				stopGraceMs,
				bootId,
			);
			return {evacuating: result?.job != null, jobId: result?.job?.jobId ?? null};
		},
		async adminDraining(server, draining, actor, reason) {
			await parts.states.change(
				{regionId: server.regionId, serverId: server.serverId},
				{adminState: draining ? 'cordoned' : 'active', reason, by: actor},
			);
			return true;
		},
		operatorDraining: (server) => parts.states.cached(server.serverId).adminState !== 'active',
		async regionChanged({guildId, channelId, regionId, cause}) {
			const outcome = await parts.service.regionChange({room: voiceRoomName(guildId, channelId), regionId, cause});
			return outcome !== 'fallback';
		},
		stage: parts.stage,
	};
}

function create(resources: NonNullable<ReturnType<typeof getFluxerVoiceQosResources>>): VoiceOpsRuntimeState | null {
	const parts = build(resources);
	if (parts === null) return null;
	const beat = () => {
		void parts.builds
			.heartbeat({pod: VOICE_OPS_POD_ID, role: 'api', build: apiBuild(), capabilities: [...VOICE_API_CAPABILITIES]})
			.catch((error: unknown) => Logger.warn({error}, 'fluxer_voice operations build heartbeat failed'));
	};
	beat();
	const heartbeat = setInterval(beat, VOICE_API_POD_HEARTBEAT_MS);
	heartbeat.unref();
	return {resources, parts, heartbeat};
}

function stop(previous: VoiceOpsRuntimeState): void {
	clearInterval(previous.heartbeat);
	setVoiceOpsRuntime(null);
	void previous.parts.builds.leave(VOICE_OPS_POD_ID).catch(() => {});
}

export function getVoiceOpsService(): VoiceOpsService | null {
	const resources = Config.voice.enabled && fluxerVoiceActive() ? getFluxerVoiceQosResources() : null;
	if (state !== null && state.resources === resources) return state.parts.service;
	if (state !== null) stop(state);
	state = resources === null ? null : create(resources);
	setVoiceOpsRuntime(state === null ? null : hooksFor(state.parts));
	return state?.parts.service ?? null;
}

export function shutdownVoiceOpsService(): void {
	if (state === null) return;
	stop(state);
	state = null;
}

export function getVoiceOpsAdminBackend(): VoiceOpsAdminBackend | null {
	const parts = voiceOpsParts();
	if (parts === null) return null;
	return {
		live: true,
		service: parts.service,
		store: parts.store,
		pins: new VoiceOpsPinRepository(),
		pinIndex: parts.pins,
		config: parts.config,
		kv: parts.kv,
		locks: parts.locks,
		builds: parts.builds,
		async nodes() {
			await parts.config.read();
			await parts.directory.refreshSummaries();
			return Promise.all(
				parts.directory.views().map(async (view) => {
					const ref = {regionId: view.regionId, serverId: view.serverId};
					return {
						view,
						capabilities: parts.nodeLoad.capabilityList(ref),
						ping: parts.nodeLoad.migrate(ref),
						state: await parts.states.read(ref),
						reported: parts.nodeLoad.freshReport(ref) !== null,
					};
				}),
			);
		},
		fleet: () => parts.fleet.read(),
		async status(serverId, body) {
			const ref = parts.directory.ref(serverId);
			if (ref === null) return {status: 'error', errorCode: 'unknown_node', retryable: false};
			return parts.nodes.status(ref, body);
		},
		async evacuate(serverId) {
			const ref = parts.directory.ref(serverId);
			if (ref === null) return {status: 'error', errorCode: 'unknown_node', retryable: false};
			return parts.nodes.evacuate(ref);
		},
	};
}

function voiceOpsParts(): VoiceOpsParts | null {
	getVoiceOpsService();
	return state?.parts ?? null;
}

async function withLock(
	kv: IKVProvider,
	key: string,
	ttlSeconds: number,
	run: (signal: AbortSignal) => Promise<void>,
): Promise<void> {
	const token = `${VOICE_OPS_POD_ID}:${Date.now()}`;
	if (!(await kv.acquireLock(key, token, ttlSeconds))) return;
	const lost = new AbortController();
	const renew = setInterval(
		() => {
			void kv
				.extendLock(key, token, ttlSeconds)
				.then((held) => {
					if (held || lost.signal.aborted) return;
					lost.abort();
					Logger.warn({key}, 'fluxer_voice operations lock lapsed, stopping its tick');
				})
				.catch((error: unknown) => Logger.warn({error, key}, 'fluxer_voice operations lock renewal failed'));
		},
		Math.max(250, Math.floor((ttlSeconds * 1000) / 3)),
	);
	renew.unref();
	try {
		await run(lost.signal);
	} finally {
		clearInterval(renew);
		await kv.releaseLock(key, token);
	}
}

export interface VoiceOpsWorker {
	stop(): Promise<void>;
}

export function startVoiceOpsWorker(): VoiceOpsWorker {
	let executor: {parts: VoiceOpsParts; executor: VoiceOpsExecutor} | null = null;
	let standbys: {parts: VoiceOpsParts; standbys: VoiceOpsStandbys} | null = null;
	let stopped = false;
	const busy = new Map<string, Promise<void>>();
	const ensure = () => {
		const parts = voiceOpsParts();
		if (parts === null) return null;
		if (executor?.parts === parts) return executor;
		executor = {parts, executor: executorFor(parts)};
		return executor;
	};
	const guard = (label: string, run: () => Promise<void>) => {
		if (stopped || busy.has(label)) return;
		const task = run()
			.catch((error: unknown) => Logger.error({error}, `fluxer_voice operations ${label} failed`))
			.finally(() => busy.delete(label));
		busy.set(label, task);
	};
	const fast = setInterval(
		() =>
			guard('executor', async () => {
				await ensure()?.executor.tick();
			}),
		EXECUTOR_TICK_MS,
	);
	const lease = setInterval(
		() =>
			guard('lease', async () => {
				const current = ensure();
				if (current === null) return;
				await withLock(current.parts.kv, LEASE_TICK_LOCK, LEASE_TICK_LOCK_TTL_SECONDS, async () => {
					await current.parts.lease.tick();
				});
			}),
		VOICE_MIG_LEASE_RENEW_MS,
	);
	let rescueDue: NodeJS.Timeout | null = null;
	const runRescue = () =>
		guard('rescue', async () => {
			const current = ensure();
			if (current === null) return;
			const {parts} = current;
			let dueInMs: number | null = null;
			await withLock(parts.kv, RESCUE_TICK_LOCK, RESCUE_TICK_LOCK_TTL_SECONDS, async () => {
				await parts.repair.rescueLostHomes((serverId) => parts.directory.up(serverId));
				dueInMs = parts.repair.rescueDueInMs();
			});
			if (rescueDue !== null) clearTimeout(rescueDue);
			rescueDue = null;
			if (stopped || dueInMs === null || dueInMs >= VOICE_MIG_DEAD_HOME_POLL_MS) return;
			rescueDue = setTimeout(() => {
				rescueDue = null;
				runRescue();
			}, dueInMs);
			rescueDue.unref();
		});
	const rescue = setInterval(runRescue, VOICE_MIG_DEAD_HOME_POLL_MS);
	const standby = setInterval(
		() =>
			guard('standby', async () => {
				const current = ensure();
				if (current === null) return;
				if (standbys?.parts !== current.parts) {
					standbys = {parts: current.parts, standbys: standbysFor(current.parts)};
				}
				const reconciler = standbys.standbys;
				await withLock(current.parts.kv, STANDBY_TICK_LOCK, STANDBY_TICK_LOCK_TTL_SECONDS, async (signal) => {
					await reconciler.tick(signal);
				});
			}),
		VOICE_OPS_STANDBY_TICK_MS,
	);
	const slow = setInterval(
		() =>
			guard('reconcile', async () => {
				const current = ensure();
				if (current === null) return;
				const {parts} = current;
				await parts.builds.heartbeat({
					pod: `${VOICE_OPS_POD_ID}:worker`,
					role: 'worker',
					build: apiBuild(),
					capabilities: [...VOICE_API_CAPABILITIES],
				});
				await parts.pins.refresh();
				await refreshVoiceOpsGauges(parts);
				await withLock(parts.kv, RECONCILE_LOCK, RECONCILE_LOCK_TTL_SECONDS, async (signal) => {
					await parts.states.reconcile(
						parts.servers().map((server) => ({regionId: server.regionId, serverId: server.serverId})),
						async (node) => {
							if ((await parts.states.read(node)).adminState === 'active') {
								await recordVoiceOpsCanaryNodeRestart(parts.kv, (await parts.config.read()).canary, node.serverId);
							}
							await parts.repair.nodeRestarted(node.serverId);
						},
						async (node, bootId) => {
							if (await parts.service.returnAfterEvacuation(node, bootId)) {
								Logger.info({serverId: node.serverId, bootId}, 'fluxer_voice server is back after its evacuation');
							}
						},
					);
					if (signal.aborted) return;
					await drainVoiceOpsRegionQueue(parts.kv, parts.service, signal);
					if (signal.aborted) return;
					const policies = policyDepsFor(parts);
					await guardVoiceOpsCanary(policies, () => activeJobs(parts));
					if (signal.aborted) return;
					await runVoiceOpsAutobalance(policies);
					if (signal.aborted) return;
					await parts.service.sweepHeld();
				});
			}),
		SLOW_TICK_MS,
	);
	const sweep = setInterval(
		() =>
			guard('sweep', async () => {
				const current = ensure();
				if (current === null) return;
				await withLock(current.parts.kv, SWEEP_LOCK, SWEEP_LOCK_TTL_SECONDS, async () => {
					await sweeperFor(current.parts).run();
				});
			}),
		SWEEP_TICK_MS,
	);
	for (const timer of [fast, lease, rescue, standby, slow, sweep]) timer.unref();
	return {
		async stop() {
			stopped = true;
			for (const timer of [fast, lease, rescue, standby, slow, sweep]) clearInterval(timer);
			if (rescueDue !== null) clearTimeout(rescueDue);
			await Promise.all(busy.values());
			await (executor as {executor: VoiceOpsExecutor} | null)?.executor.stop();
		},
	};
}

function policyDepsFor(parts: VoiceOpsParts) {
	return {config: parts.config, kvClient: parts.kv, service: parts.service, now: Date.now};
}

async function refreshVoiceOpsGauges(parts: VoiceOpsParts): Promise<void> {
	const jobs = await activeJobs(parts);
	const withRooms = await Promise.all(jobs.map(async (job) => ({job, rooms: await parts.store.rooms(job.jobId)})));
	const spanned = await Promise.all((await parts.topology.spannedRooms()).map((room) => parts.topology.read(room)));
	const records = spanned.flatMap((stored) =>
		stored !== null && isVoiceRoomSpanned(stored.record) ? [stored.record] : [],
	);
	const now = Date.now();
	voiceOpsMovesEnabled.replace(new Map([['', (await parts.config.read()).movesEnabled ? 1 : 0]]));
	voiceOpsJobs.replace(voiceOpsJobGaugeValues(jobs));
	const drains = voiceOpsDrainGaugeValues(jobs, now);
	voiceOpsDrainEtaSeconds.replace(drains.eta);
	voiceOpsDrainRoomsRemaining.replace(drains.remaining);
	voiceOpsRoomStepAgeSeconds.replace(voiceOpsRoomStepAgeGaugeValues(withRooms, now));
	voiceOpsBreakerPausedJobs.replace(voiceOpsBreakerPausedGaugeValues(jobs));
	voiceTopologySpannedRooms.replace(voiceTopologySpannedGaugeValues(records));
	voiceTopologySpanAgeSeconds.replace(voiceTopologySpanAgeGaugeValues(records, now));
	voiceTopologySpanOverdueSeconds.replace(voiceTopologySpanOverdueGaugeValues(records, now));
}

async function activeJobs(parts: VoiceOpsParts): Promise<Array<VoiceOpsJob>> {
	const ids = await parts.kv.smembers(VOICE_OPS_ACTIVE_JOBS_KEY);
	const jobs = await Promise.all(ids.map((jobId) => parts.store.get(jobId)));
	return jobs.filter((job): job is VoiceOpsJob => job !== null);
}

function sweeperFor(parts: VoiceOpsParts): VoiceOpsSweep {
	const liveKit = getLiveKitServiceInstance();
	return new VoiceOpsSweep({
		topology: parts.topology,
		locks: parts.locks,
		stageTrees: parts.stageStore,
		nodes: parts.nodes,
		repair: parts.repair,
		up: (serverId) => parts.directory.up(serverId),
		closesMovedToRejoin: (serverId) => parts.directory.info(serverId)?.closesMovedToRejoin === true,
		endpointOf: (serverId) => parts.directory.info(serverId)?.endpoint ?? '',
		grants: parts.grants,
		liveKit: {
			listParticipants: (params) =>
				liveKit?.listParticipants(params) ?? Promise.resolve({status: 'ok', participants: []}),
			removeParticipant: async (ref, cause) => {
				await liveKit?.removeParticipant(ref, cause);
			},
			listServers: () => parts.servers().map((server) => ({regionId: server.regionId, serverId: server.serverId})),
		},
		listRooms: (node) => listRooms(parts.fluxerVoice, node),
		gateway: getGatewayService(),
		kvClient: parts.kv,
		activeJobs: async () => new Set(await parts.kv.smembers(VOICE_OPS_ACTIVE_JOBS_KEY)),
		gather: (room, cause) => parts.service.gather(room, cause),
		now: Date.now,
	});
}

function standbysFor(parts: VoiceOpsParts): VoiceOpsStandbys {
	return new VoiceOpsStandbys({
		topology: parts.topology,
		nodes: parts.nodes,
		directory: parts.directory,
		tokens: new VoiceOpsTokenMinter(parts.grants, parts.fluxerVoice),
		newMoveId: randomUUID,
		now: Date.now,
	});
}

function executorFor(parts: VoiceOpsParts): VoiceOpsExecutor {
	const liveKit = getLiveKitServiceInstance();
	return new VoiceOpsExecutor({
		store: parts.store,
		kvClient: parts.kv,
		nodes: parts.nodes,
		topology: parts.topology,
		locks: parts.locks,
		pacer: parts.pacer,
		directory: parts.directory,
		tokens: new VoiceOpsTokenMinter(parts.grants, parts.fluxerVoice),
		lease: (room) => parts.lease.lease(room),
		leaseHome: (room, record) => parts.lease.renewHome(room, record),
		removeParticipant: async (node, room, conn, userId, cause) => {
			await liveKit?.removeParticipant(
				{
					...node,
					roomName: room,
					identity: voiceParticipantIdentity(createUserID(BigInt(userId)), conn),
				},
				cause,
			);
		},
		roomParticipants: (node, room) => roomParticipants(parts.fluxerVoice, node, room),
		drainSettled: (job) => drainSettled(parts, job, liveKit),
		replan: (job) => parts.service.replanDrain(job),
		gather: async (room, cause, from) => {
			await parts.service.gather(room, cause, from);
		},
		rescue: (room, lost, job) => parts.repair.repair(room, lost, null, job),
		replacer: parts.legacyReplace,
		moved: parts.serverMoved,
		stage: parts.stageTree,
		stageRole: async (conn) => (await parts.grants.read(conn))?.stageRole ?? null,
		now: Date.now,
		executorId: VOICE_OPS_POD_ID,
	});
}

const PARTICIPANT_IDENTITY = /^user_(\d+)_(.+)$/;

async function roomParticipants(
	fluxerVoice: FluxerVoiceService,
	node: {regionId: string; serverId: string},
	room: string,
): Promise<Array<{userId: string; conn: string}> | null> {
	const listed = await fluxerVoice.listParticipants({...node, roomName: room});
	if (listed.status !== 'ok') return listed.errorCode === 'not_found' ? [] : null;
	return listed.participants.flatMap((participant) => {
		const match = PARTICIPANT_IDENTITY.exec(participant.identity);
		return match === null ? [] : [{userId: match[1]!, conn: match[2]!}];
	});
}

async function drainSettled(
	parts: VoiceOpsParts,
	job: VoiceOpsJob,
	liveKit: ReturnType<typeof getLiveKitServiceInstance>,
): Promise<boolean> {
	const drain = job.spec.drain;
	if (job.kind !== 'drain' || drain === null) return true;
	const node = {regionId: drain.regionId, serverId: drain.serverId};
	const listing = await listRooms(parts.fluxerVoice, node);
	const empty = await drainRoomsSettled(listing, async (room) => {
		const members = await roomParticipants(parts.fluxerVoice, node, room);
		await Promise.all(
			(members ?? []).map((member) =>
				liveKit?.removeParticipant(
					{
						...node,
						roomName: room,
						identity: voiceParticipantIdentity(createUserID(BigInt(member.userId)), member.conn),
					},
					'moved',
				),
			),
		);
	});
	if (empty) {
		const current = await parts.states.read(node);
		if (current.adminState === 'draining') {
			await parts.states.change(node, {
				adminState: 'drained',
				reason: job.reason,
				by: job.actorId ?? `system:${job.actorCause ?? 'drain'}`,
			});
		}
		return true;
	}
	return job.deadlineAt !== null && Date.now() >= job.deadlineAt && drain.mode === 'move';
}

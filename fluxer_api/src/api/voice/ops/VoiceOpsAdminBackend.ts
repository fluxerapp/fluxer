// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import type {VoiceOpsBuildRegistry} from '@app/api/voice/ops/VoiceOpsBuildRegistry';
import {VoiceOpsBuildRegistry as BuildRegistry} from '@app/api/voice/ops/VoiceOpsBuildRegistry';
import {VoiceOpsConfig} from '@app/api/voice/ops/VoiceOpsConfig';
import type {VoiceOpsFleetSnapshot} from '@app/api/voice/ops/VoiceOpsFleetReader';
import type {VoiceOpsJobStore} from '@app/api/voice/ops/VoiceOpsJobModel';
import {VoiceOpsJobRepository} from '@app/api/voice/ops/VoiceOpsJobRepository';
import type {VoiceOpsCallResult} from '@app/api/voice/ops/VoiceOpsNodeClient';
import {VoiceOpsNodeStates, type VoiceOpsOperatorState} from '@app/api/voice/ops/VoiceOpsNodeStates';
import {type VoiceOpsPin, VoiceOpsPinIndex, VoiceOpsPinRepository} from '@app/api/voice/ops/VoiceOpsPins';
import type {VoiceOpsNodeView} from '@app/api/voice/ops/VoiceOpsScoring';
import {VoiceOpsService} from '@app/api/voice/ops/VoiceOpsService';
import {VoiceRoomMoveLock, type VoiceRoomMoveLockHolder} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import {VoiceQosNodePolicyStore} from '@app/api/voice/qos/VoiceQosNodePolicyStore';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {MigPingFields, MigStatusReply} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export interface VoiceOpsAdminNode {
	view: VoiceOpsNodeView;
	capabilities: ReadonlyArray<string>;
	ping: MigPingFields | null;
	state: VoiceOpsOperatorState;
	reported: boolean;
}

export interface VoiceOpsPinStore {
	listAll(): Promise<Array<VoiceOpsPin>>;
	create(pin: VoiceOpsPin): Promise<boolean>;
	update(pin: VoiceOpsPin): Promise<boolean>;
	delete(ruleId: string, expectedVersion: number): Promise<boolean>;
}

export interface VoiceOpsAdminBackend {
	live: boolean;
	service: VoiceOpsService;
	store: VoiceOpsJobStore;
	pins: VoiceOpsPinStore;
	pinIndex: Pick<VoiceOpsPinIndex, 'refresh' | 'match'>;
	config: VoiceOpsConfig;
	kv: IKVProvider;
	locks: Pick<VoiceRoomMoveLock, 'holder'>;
	builds: Pick<VoiceOpsBuildRegistry, 'readiness'>;
	nodes(): Promise<Array<VoiceOpsAdminNode>>;
	fleet(): Promise<VoiceOpsFleetSnapshot>;
	status(serverId: string, body: {room: string} | {peer: string}): Promise<VoiceOpsCallResult<MigStatusReply>>;
	evacuate(serverId: string): Promise<VoiceOpsCallResult<unknown>>;
}

const LOCK_TTL_SECONDS = 45;

const UNREACHABLE: VoiceOpsCallResult<never> = {status: 'error', errorCode: 'no_runtime', retryable: true};

function offlineView(server: VoiceServerRecord, state: VoiceOpsOperatorState, canary: ReadonlyArray<string>) {
	const view: VoiceOpsNodeView = {
		regionId: server.regionId,
		serverId: server.serverId,
		latitude: server.latitude,
		longitude: server.longitude,
		up: false,
		selfDraining: server.draining,
		adminState: state.adminState,
		migrateCapable: false,
		linkMajor: null,
		linkReady: false,
		importingForDrain: false,
		softLimited: false,
		pendingSaturated: false,
		build: null,
		canary: canary.includes(server.serverId),
		labels: state.labels,
		sessions: null,
		sessionsMax: null,
		egressBps: null,
		egressBudgetBps: null,
		ingressBps: null,
		ingressBudgetBps: null,
		sessionReservePercent: 0,
		ingressReservePercent: 0,
		qos: null,
		recentMovesIn: 0,
	};
	return view;
}

export function createOfflineVoiceOpsNodeStates(kv: IKVProvider, now: () => number = Date.now): VoiceOpsNodeStates {
	return new VoiceOpsNodeStates(
		new VoiceQosNodePolicyStore(kv),
		kv,
		{nodeState: async () => ({status: 'error', errorCode: 'unsupported', retryable: false})},
		{migrate: () => null, boot: () => null, capability: () => 'unknown'},
		now,
	);
}

export function createOfflineVoiceOpsAdminBackend(params: {
	kv: IKVProvider;
	servers: () => Promise<Array<VoiceServerRecord>>;
	newJobId: () => Promise<string>;
	now?: () => number;
	store?: VoiceOpsJobStore;
	pins?: VoiceOpsPinStore;
}): VoiceOpsAdminBackend {
	const now = params.now ?? Date.now;
	const kv = params.kv;
	const config = new VoiceOpsConfig(kv, now);
	const states = createOfflineVoiceOpsNodeStates(kv, now);
	const fluxerVoiceServers = async () => (await params.servers()).filter((server) => server.backend === 'fluxer_voice');
	const store = params.store ?? new VoiceOpsJobRepository();
	const pins = params.pins ?? new VoiceOpsPinRepository();
	const pinIndex = new VoiceOpsPinIndex(pins, now);
	const builds = new BuildRegistry(kv, now);
	const locks = new VoiceRoomMoveLock(kv, LOCK_TTL_SECONDS);
	const known = new Map<string, {regionId: string; serverId: string}>();
	const nodes = async (): Promise<Array<VoiceOpsAdminNode>> => {
		const canary = (await config.read()).canary?.nodes ?? [];
		const servers = await fluxerVoiceServers();
		known.clear();
		return Promise.all(
			servers.map(async (server) => {
				const ref = {regionId: server.regionId, serverId: server.serverId};
				known.set(server.serverId, ref);
				const state = await states.read(ref);
				return {view: offlineView(server, state, canary), capabilities: [], ping: null, state, reported: false};
			}),
		);
	};
	const service = new VoiceOpsService({
		store,
		kvClient: kv,
		config,
		builds,
		fleet: {
			read: async () => ({
				nodes: (await nodes()).map((node) => node.view),
				rooms: [],
				guildMovedAtMs: new Map(),
				fleetBuild: null,
				nowMs: now(),
			}),
		},
		pins: pinIndex,
		states,
		locks: {
			holder: (room) => locks.holder(room),
			acquire: (room, holder) => locks.acquire(room, holder),
			release: (room, holder: VoiceRoomMoveLockHolder) => locks.release(room, holder),
			handover: (room, from, to) => locks.handover(room, from, to),
		},
		home: async () => null,
		node: (serverId) => known.get(serverId) ?? null,
		stageHolds: async () => false,
		newJobId: params.newJobId,
		now,
	});
	return {
		live: false,
		service,
		store,
		pins,
		pinIndex,
		config,
		kv,
		locks,
		builds,
		nodes,
		fleet: async () => ({
			nodes: (await nodes()).map((node) => node.view),
			rooms: [],
			guildMovedAtMs: new Map(),
			fleetBuild: null,
			nowMs: now(),
		}),
		status: async () => UNREACHABLE,
		evacuate: async () => UNREACHABLE,
	};
}

export async function primeOfflineVoiceOpsAdminBackend(backend: VoiceOpsAdminBackend): Promise<void> {
	if (backend.live) return;
	try {
		await backend.nodes();
	} catch (error) {
		Logger.warn({error}, 'Failed to read voice servers for voice operations');
	}
}

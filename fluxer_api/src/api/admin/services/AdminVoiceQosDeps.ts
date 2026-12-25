// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {
	AdminVoiceQosService,
	type VoiceQosAdminNodePolicyStore,
	type VoiceQosAdminNodes,
	type VoiceQosAdminPublisher,
	type VoiceQosAdminResolver,
	type VoiceQosCapability,
} from '@app/api/admin/services/AdminVoiceQosService';
import {type ChannelID, createChannelID, createGuildID, createUserID, type GuildID} from '@app/api/BrandedTypes';
import type {FluxerVoiceControlResult} from '@app/api/infrastructure/FluxerVoiceService';
import type {InstanceConfigRepository} from '@app/api/instance/InstanceConfigRepository';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {getFluxerVoiceQosResources} from '@app/api/middleware/ServiceRegistry';
import type {User} from '@app/api/models/User';
import type {VoiceOpsAdminBackend} from '@app/api/voice/ops/VoiceOpsAdminBackend';
import {getVoiceOpsAdminBackend} from '@app/api/voice/ops/VoiceOpsRuntime';
import {
	parseVoiceRoomTopology,
	voiceRoomMoveLockKey,
	voiceRoomTopologyKey,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {VoiceQosNodeRef} from '@app/api/voice/qos/VoiceQosControlClient';
import {VoiceQosEpochClock} from '@app/api/voice/qos/VoiceQosEpoch';
import {VoiceQosEventRepository} from '@app/api/voice/qos/VoiceQosEventRepository';
import {enqueueVoiceQos} from '@app/api/voice/qos/VoiceQosHooks';
import {VoiceQosNodePolicyStore} from '@app/api/voice/qos/VoiceQosNodePolicyStore';
import {VoiceQosProfileRepository} from '@app/api/voice/qos/VoiceQosProfileRepository';
import {readVoiceQosNodeDrift} from '@app/api/voice/qos/VoiceQosReconciler';
import {VoiceQosRuleRepository} from '@app/api/voice/qos/VoiceQosRuleRepository';
import {getVoiceQosService} from '@app/api/voice/qos/VoiceQosRuntime';
import {
	resolveVoiceQosSession,
	type VoiceQosService,
	type VoiceQosSessionInputs,
	voiceQosRefreshScopeOf,
} from '@app/api/voice/qos/VoiceQosService';
import type {VoiceRepository} from '@app/api/voice/VoiceRepository';
import {VOICE_QOS_CAPABILITY} from '@fluxer/constants/src/VoiceQosConstants';
import {voiceQosRuleActiveAt, voiceQosRuleMatches} from '@fluxer/limits/src/VoiceQos';
import type {VoiceQosProfile} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const NO_RUNTIME: FluxerVoiceControlResult<never> = {status: 'error', errorCode: 'no_ping', retryable: true};

export interface AdminVoiceQosRuntime {
	service: VoiceQosService;
	capability(node: VoiceQosNodeRef): VoiceQosCapability;
}

export interface AdminVoiceQosDepsParams {
	kv: IKVProvider;
	runtime: () => AdminVoiceQosRuntime | null;
	voiceRepository: Pick<VoiceRepository, 'listAllServers'>;
	users: {findUnique(userId: ReturnType<typeof createUserID>): Promise<User | null>};
	channels: {findUnique(channelId: ChannelID): Promise<{bitrate: number | null; guildId: GuildID | null} | null>};
	guilds: {findUnique(guildId: GuildID): Promise<{features: ReadonlySet<string>} | null>};
	limits: Pick<LimitConfigService, 'getConfigSnapshot'>;
	instanceConfig: Pick<InstanceConfigRepository, 'getVoiceQosProfile' | 'updateVoiceQosProfile'>;
	snowflake: {generate(): Promise<bigint>};
	auditService: Pick<AdminAuditService, 'createAuditLog'>;
	ops?: () => Pick<VoiceOpsAdminBackend, 'status'> | null;
	now?: () => number;
}

interface AdminVoiceQosInputs {
	session: VoiceQosSessionInputs;
	profile: VoiceQosProfile;
	limits: ReturnType<LimitConfigService['getConfigSnapshot']>;
}

export function adminVoiceQosRuntime(): AdminVoiceQosRuntime | null {
	const service = getVoiceQosService();
	const resources = getFluxerVoiceQosResources();
	if (service === null || resources === null) return null;
	return {service, capability: (node) => resources.nodeLoad.capability(node, VOICE_QOS_CAPABILITY)};
}

function parseRoom(room: string): {guildId: string | null; channelId: string} | null {
	const dm = /^dm_channel_(\d{1,20})$/.exec(room);
	if (dm !== null) return {guildId: null, channelId: dm[1]!};
	const guild = /^guild_(\d{1,20})_channel_(\d{1,20})$/.exec(room);
	return guild === null ? null : {guildId: guild[1]!, channelId: guild[2]!};
}

function resolverOf(params: AdminVoiceQosDepsParams, now: () => number): VoiceQosAdminResolver<AdminVoiceQosInputs> {
	return {
		async inputs(session) {
			const channelId = createChannelID(BigInt(session.channel_id));
			const guildId = session.guild_id === null ? null : createGuildID(BigInt(session.guild_id));
			const [user, channel, guild, profile] = await Promise.all([
				params.users.findUnique(createUserID(BigInt(session.user_id))),
				params.channels.findUnique(channelId),
				guildId === null ? Promise.resolve(null) : params.guilds.findUnique(guildId),
				params.instanceConfig.getVoiceQosProfile(),
			]);
			return {
				session: {
					user,
					session,
					guildFeatures: guild?.features ?? new Set(),
					channelBitrate: channel?.bitrate ?? null,
				},
				profile,
				limits: params.limits.getConfigSnapshot(),
			};
		},
		resolve(inputs, rules) {
			const at = now();
			return resolveVoiceQosSession({
				...inputs.session,
				now: at,
				profile: inputs.profile,
				limits: inputs.limits,
				rules: rules.filter(
					(rule) => voiceQosRuleActiveAt(rule, at) && voiceQosRuleMatches(rule, inputs.session.session),
				),
			});
		},
	};
}

function nodesOf(params: AdminVoiceQosDepsParams): VoiceQosAdminNodes {
	return {
		async list() {
			const servers = await params.voiceRepository.listAllServers();
			return servers
				.filter((server) => server.backend === 'fluxer_voice' && server.isActive)
				.map((server) => ({regionId: server.regionId, serverId: server.serverId}))
				.sort((left, right) => left.serverId.localeCompare(right.serverId));
		},
		async capability(node) {
			const runtime = params.runtime();
			if (runtime === null) return 'unknown';
			if (await runtime.service.control.supports(node)) return 'supported';
			return runtime.capability(node);
		},
		async sessions(node, query) {
			return (await params.runtime()?.service.control.sessions(node, query)) ?? NO_RUNTIME;
		},
		async summary(node) {
			return (await params.runtime()?.service.control.summary(node)) ?? NO_RUNTIME;
		},
		async action(node, action) {
			return (await params.runtime()?.service.control.action(node, action)) ?? NO_RUNTIME;
		},
		async roomNode(room) {
			const runtime = params.runtime();
			const location = parseRoom(room);
			if (runtime === null || location === null) return null;
			const owner = await runtime.service.channelRoom(location.channelId, location.guildId);
			return owner === null ? null : {regionId: owner.regionId, serverId: owner.serverId};
		},
		async outboxDepth() {
			return (await params.runtime()?.service.outbox.depth()) ?? null;
		},
		drift() {
			return readVoiceQosNodeDrift(params.kv);
		},
	};
}

function nodePoliciesOf(params: AdminVoiceQosDepsParams, epochs: VoiceQosEpochClock, now: () => number) {
	const store = new VoiceQosNodePolicyStore(params.kv);
	const policies: VoiceQosAdminNodePolicyStore = {
		get: (node) => store.get(node),
		async set(node, patch) {
			const runtime = params.runtime();
			if (runtime === null) return store.patch(node, patch, [await epochs.current(), now()]);
			const before = await store.get(node);
			const [after] = await runtime.service.setNodePolicy([node], patch);
			return {before, after: after!};
		},
	};
	return policies;
}

function publisherOf(params: AdminVoiceQosDepsParams, epochs: VoiceQosEpochClock): VoiceQosAdminPublisher {
	return {
		async ruleWritten(scope) {
			let epoch: number | undefined;
			try {
				epoch = await epochs.publishWrite(voiceQosRefreshScopeOf(scope));
			} catch (error) {
				Logger.warn({error, scope: scope.kind}, 'fluxer_voice qos epoch publish after a rule write failed');
			}
			enqueueVoiceQos(scope, epoch);
		},
		async reconcile(scope) {
			const runtime = params.runtime();
			if (runtime === null) return false;
			if (scope.kind === 'node') {
				void runtime.service.reconciler.reconcileOne(scope.node).catch((error: unknown) => {
					Logger.warn({error, serverId: scope.node.serverId}, 'fluxer_voice qos reconcile of a node failed');
				});
				return true;
			}
			enqueueVoiceQos(scope, await epochs.current());
			return true;
		},
	};
}

async function homeConnectionOwners(
	params: AdminVoiceQosDepsParams,
	home: string,
	room: string,
): Promise<Record<string, string>> {
	const ops = (params.ops ?? getVoiceOpsAdminBackend)();
	if (ops === null) return {};
	const status = await ops.status(home, {room});
	if (status.status !== 'ok' || status.value.room === undefined) return {};
	return Object.fromEntries(status.value.room.owners.map((entry) => [entry.conn, entry.owner]));
}

export function createAdminVoiceQosService(params: AdminVoiceQosDepsParams): AdminVoiceQosService {
	const now = params.now ?? Date.now;
	const epochs = new VoiceQosEpochClock(params.kv);
	const profiles = new VoiceQosProfileRepository(params.instanceConfig, epochs);
	const channels = params.channels;
	return new AdminVoiceQosService({
		rules: new VoiceQosRuleRepository(),
		resolver: resolverOf(params, now),
		profiles: {
			get: () => profiles.get(),
			replace: async (next) => (await profiles.replace(next)).profile,
		},
		events: new VoiceQosEventRepository(),
		nodes: nodesOf(params),
		nodePolicies: nodePoliciesOf(params, epochs, now),
		publisher: publisherOf(params, epochs),
		channels: {
			async guildOfChannel(channelId) {
				if (!/^[0-9]{1,20}$/.test(channelId)) return {exists: false, guildId: null};
				const channel = await channels.findUnique(createChannelID(BigInt(channelId)));
				return {exists: channel !== null, guildId: channel?.guildId?.toString() ?? null};
			},
		},
		topology: {
			async read(room, withOwners) {
				const [raw, lock] = await params.kv.mget(voiceRoomTopologyKey(room), voiceRoomMoveLockKey(room));
				const record = raw == null ? null : parseVoiceRoomTopology(raw);
				if (record === null) return null;
				const connectionOwners =
					withOwners && record.satellites.length > 0 ? await homeConnectionOwners(params, record.home, room) : {};
				return {
					home: record.home,
					home_epoch: record.home_epoch,
					topology_epoch: record.topology_epoch,
					satellites: record.satellites.map((satellite) => satellite.server_id),
					moving: lock != null,
					owners: {...record.owners_hint},
					connectionOwners,
				};
			},
		},
		generateRuleId: () => params.snowflake.generate(),
		auditService: params.auditService,
		now,
	});
}

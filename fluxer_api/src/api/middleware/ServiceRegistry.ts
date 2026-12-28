// SPDX-License-Identifier: AGPL-3.0-or-later

import {BillingRepository} from '@app/api/billing/repositories/BillingRepository';
import type {IBlueskyOAuthService} from '@app/api/bluesky/IBlueskyOAuthService';
import {Config} from '@app/api/Config';
import type {BlueskyOAuthConfig} from '@app/api/config/APIConfig';
import {DisabledLiveKitService} from '@app/api/infrastructure/DisabledLiveKitService';
import {FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import {GatewayService as ProdGatewayService} from '@app/api/infrastructure/GatewayService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ILiveKitService} from '@app/api/infrastructure/ILiveKitService';
import type {IMediaService} from '@app/api/infrastructure/IMediaService';
import {InMemoryVoiceRoomStore} from '@app/api/infrastructure/InMemoryVoiceRoomStore';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {IUnfurlerService} from '@app/api/infrastructure/IUnfurlerService';
import type {IVoiceRoomStore} from '@app/api/infrastructure/IVoiceRoomStore';
import {LiveKitService} from '@app/api/infrastructure/LiveKitService';
import {MediaService as ProdMediaService} from '@app/api/infrastructure/MediaService';
import {SnowflakeService} from '@app/api/infrastructure/SnowflakeService';
import {VoiceBackendRouter} from '@app/api/infrastructure/VoiceBackendRouter';
import {VoiceRoomStore} from '@app/api/infrastructure/VoiceRoomStore';
import type {InstanceConfigRepository} from '@app/api/instance/InstanceConfigRepository';
import {NatsConfigPublisher} from '@app/api/instance/NatsConfigPublisher';
import {Logger} from '@app/api/Logger';
import {singleton} from '@app/api/middleware/Singleton';
import {readOptionalEnv, readOptionalIntegerEnv} from '@app/api/utils/IntegerOptions';
import {syncDirectSwitch} from '@app/api/voice/FluxerVoiceDirectSwitch';
import {registerFluxerVoiceServerUp} from '@app/api/voice/FluxerVoiceMetrics';
import {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import {FluxerVoicePlacement} from '@app/api/voice/FluxerVoicePlacement';
import {FluxerVoiceRemovalOutbox} from '@app/api/voice/FluxerVoiceRemovalOutbox';
import {voiceOpsPlacementHooks} from '@app/api/voice/ops/VoiceOpsHooks';
import {voiceQosRoomClass} from '@app/api/voice/qos/VoiceQosHooks';
import {VoiceAvailabilityService} from '@app/api/voice/VoiceAvailabilityService';
import {VOICE_CONFIGURATION_CHANNEL} from '@app/api/voice/VoiceConstants';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {VoiceRepository} from '@app/api/voice/VoiceRepository';
import {VoiceBackendHealthSource} from '@app/api/voice/VoiceServerHealth';
import {VoiceServerLoadTracker} from '@app/api/voice/VoiceServerLoad';
import {VoiceTopology} from '@app/api/voice/VoiceTopology';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {registerMetricsSection} from '@fluxer/hono/src/middleware/Metrics';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import {KVClient} from '@pkgs/kv_client/src/KVClient';
import type {KVConnectionStats} from '@pkgs/kv_client/src/KVConnectionPool';
import {PostgresKVProvider} from '@pkgs/kv_client/src/PostgresKVProvider';
import {NatsConnectionManager} from '@pkgs/nats/src/NatsConnectionManager';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';

export function createSnowflakeService(): SnowflakeService {
	const connectionManager = new NatsConnectionManager({
		url: Config.nats.coreUrl,
		token: Config.nats.authToken || undefined,
		name: readOptionalEnv('FLUXER_SNOWFLAKE_SERVICE_NATS_CLIENT_NAME') ?? 'fluxer-api-snowflakes',
	});
	return new SnowflakeService({
		connectionManager,
		subject: readOptionalEnv('FLUXER_SNOWFLAKE_SERVICE_SUBJECT'),
		batchSize: readOptionalIntegerEnv('FLUXER_SNOWFLAKE_SERVICE_BATCH_SIZE'),
		lowWatermark: readOptionalIntegerEnv('FLUXER_SNOWFLAKE_SERVICE_LOW_WATERMARK'),
		maxBufferAgeMs: readOptionalIntegerEnv('FLUXER_SNOWFLAKE_SERVICE_MAX_BUFFER_AGE_MS'),
		requestTimeoutMs: readOptionalIntegerEnv('FLUXER_SNOWFLAKE_SERVICE_REQUEST_TIMEOUT_MS'),
	});
}

const getVoiceHealthPublisher = singleton(
	() =>
		new NatsConfigPublisher(
			new NatsConnectionManager({
				url: Config.nats.coreUrl,
				token: Config.nats.authToken || undefined,
				name: 'fluxer-api-voice-health',
			}),
		),
);

function publishVoiceServersDown(serverIds: Array<string>): void {
	void getVoiceHealthPublisher()
		.publish('voice.servers.down', 'voice_servers_down', {server_ids: serverIds})
		.catch((error) => Logger.debug({error}, 'Voice server down notice failed'));
}

function publishVoiceServersUp(serverIds: Array<string>): void {
	void getVoiceHealthPublisher()
		.publish('voice.servers.up', 'voice_servers_up', {server_ids: serverIds})
		.catch((error) => Logger.debug({error}, 'Voice server up notice failed'));
}

function announceVoiceServerDown(kv: IKVProvider, server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): void {
	const message = {type: 'server_updated', regionId: server.regionId, serverId: server.serverId, node: 'down'};
	void kv
		.publish(VOICE_CONFIGURATION_CHANNEL, JSON.stringify(message))
		.catch((error) => Logger.debug({error}, 'Voice server down announcement failed'));
}

let _kvClient: KVClient | PostgresKVProvider | null = null;
let _unregisterKVMetrics: (() => void) | null = null;
let _injectedKVProvider: IKVProvider | undefined;

export function setInjectedKVProvider(provider: IKVProvider | undefined): void {
	_injectedKVProvider = provider;
}

export function getKVClient(): IKVProvider {
	if (_injectedKVProvider) {
		return _injectedKVProvider;
	}
	_kvClient ??= createKVClient();
	return _kvClient;
}

function createKVClient(): KVClient | PostgresKVProvider {
	const {kv, postgres} = Config;
	if (kv.mode === 'postgres') {
		return new PostgresKVProvider({
			connection: {
				url: postgres.url,
				host: postgres.host,
				port: postgres.port,
				database: postgres.database,
				username: postgres.username,
				password: postgres.password,
				ssl: postgres.ssl,
				sslCa: postgres.sslCa,
			},
			maxConnections: kv.postgresMaxConnections,
			maxBytes: kv.postgresMaxBytes,
		});
	}
	const client = new KVClient({
		url: kv.url,
		mode: kv.mode,
		poolSize: readOptionalIntegerEnv('FLUXER_KV_POOL_SIZE'),
		commandTimeoutMs: readOptionalIntegerEnv('FLUXER_KV_COMMAND_TIMEOUT_MS'),
	});
	_unregisterKVMetrics = registerMetricsSection(() => renderKVConnectionMetrics(client));
	return client;
}

function renderKVConnectionMetrics(client: KVClient): string {
	const stats = client.connectionStats();
	const gauge = (name: string, help: string, value: (entry: KVConnectionStats) => number): Array<string> => [
		`# HELP ${name} ${help}`,
		`# TYPE ${name} gauge`,
		...stats.map((entry) => `${name}{lane="${entry.lane}",connection="${entry.index}"} ${value(entry)}`),
	];
	return [
		...gauge('fluxer_api_kv_connection_ready', 'Whether each pooled KV connection is ready', (entry) =>
			entry.ready ? 1 : 0,
		),
		...gauge('fluxer_api_kv_connection_stalled', 'Whether each pooled KV connection is skipped as stalled', (entry) =>
			entry.stalled ? 1 : 0,
		),
		...gauge(
			'fluxer_api_kv_connection_pending_calls',
			'KV calls waiting on each pooled connection',
			(entry) => entry.pending,
		),
		...gauge(
			'fluxer_api_kv_connection_oldest_pending_seconds',
			'Age of the oldest KV call waiting on each pooled connection',
			(entry) => entry.oldestPendingMs / 1000,
		),
	].join('\n');
}

export function getPostgresKVProvider(): PostgresKVProvider | null {
	const client = getKVClient();
	return client instanceof PostgresKVProvider ? client : null;
}

export async function closeOwnedKVClient(): Promise<void> {
	const client = _kvClient;
	if (client === null) {
		return;
	}
	_kvClient = null;
	_unregisterKVMetrics?.();
	_unregisterKVMetrics = null;
	await client.close();
}

let _injectedWorkerService: IWorkerService<WorkerTaskName> | undefined;

export function setInjectedWorkerService(service: IWorkerService<WorkerTaskName> | undefined): void {
	_injectedWorkerService = service;
}

export function getWorkerService(): IWorkerService<WorkerTaskName> {
	if (_injectedWorkerService) {
		return _injectedWorkerService;
	}
	throw new Error('WorkerService has not been initialized. Call setInjectedWorkerService() during startup.');
}

let _injectedGatewayService: IGatewayService | undefined;

export function setInjectedGatewayService(service: IGatewayService | undefined): void {
	_injectedGatewayService = service;
}

export function getGatewayService(): IGatewayService {
	if (_injectedGatewayService) {
		return _injectedGatewayService;
	}
	return new ProdGatewayService();
}

let _snowflakeService: SnowflakeService | null = null;
let _injectedSnowflakeService: ISnowflakeService | undefined;

export interface SnowflakeServiceHandle {
	readonly service: ISnowflakeService;
	readonly owned: boolean;
}

export function setInjectedSnowflakeService(service: ISnowflakeService | undefined): void {
	_injectedSnowflakeService = service;
}

export function getSnowflakeService(): ISnowflakeService {
	if (_injectedSnowflakeService) {
		return _injectedSnowflakeService;
	}
	if (!_snowflakeService) {
		_snowflakeService = createSnowflakeService();
	}
	return _snowflakeService;
}

export function acquireSnowflakeService(): SnowflakeServiceHandle {
	return {service: getSnowflakeService(), owned: _injectedSnowflakeService === undefined};
}

export async function releaseSnowflakeService({service, owned}: SnowflakeServiceHandle): Promise<void> {
	if (!owned) return;
	try {
		await service.shutdown();
	} finally {
		if (_snowflakeService === service) _snowflakeService = null;
	}
}

export const getBillingRepository = singleton(() => new BillingRepository(getKVClient()));

let _injectedMediaService: IMediaService | undefined;

export function setInjectedMediaService(mediaService: IMediaService | undefined): void {
	_injectedMediaService = mediaService;
}

export function getMediaService(): IMediaService {
	if (_injectedMediaService) {
		return _injectedMediaService;
	}
	return new ProdMediaService();
}

interface BlueskyOAuthServiceSelection {
	readonly config: BlueskyOAuthConfig;
	readonly signature: string;
	readonly service: Promise<IBlueskyOAuthService | null>;
}

let _injectedBlueskyOAuthService: IBlueskyOAuthService | undefined;
let _blueskyOAuthSelection: BlueskyOAuthServiceSelection | undefined;
let _blueskyOAuthGeneration = Symbol();
export function setInjectedBlueskyOAuthService(service: IBlueskyOAuthService | undefined): void {
	_injectedBlueskyOAuthService = service;
	resetBlueskyOAuthServiceCache();
}

function resetBlueskyOAuthServiceCache(): void {
	_blueskyOAuthSelection = undefined;
	_blueskyOAuthGeneration = Symbol();
}

async function createBlueskyOAuthService(
	config: BlueskyOAuthConfig,
	unfurler: IUnfurlerService,
): Promise<IBlueskyOAuthService | null> {
	if (!config.enabled) return null;
	if (config.keys.length === 0) {
		Logger.warn('Bluesky OAuth is enabled but no signing keys are configured; disabling Bluesky OAuth.');
		return null;
	}
	try {
		const {BlueskyOAuthService} = await import('@app/api/bluesky/BlueskyOAuthService');
		return await BlueskyOAuthService.create(config, getKVClient(), unfurler, Config.endpoints.apiPublic);
	} catch (error) {
		Logger.error({error}, 'Bluesky OAuth initialization failed; disabling Bluesky OAuth for this configuration.');
		return null;
	}
}

export async function resolveBlueskyOAuthService(
	unfurler: IUnfurlerService,
	instanceConfigRepository?: Pick<InstanceConfigRepository, 'getEffectiveBlueskyConfig'>,
): Promise<IBlueskyOAuthService | null> {
	if (_injectedBlueskyOAuthService) {
		return _injectedBlueskyOAuthService;
	}
	const generation = _blueskyOAuthGeneration;
	const blueskyConfig = instanceConfigRepository
		? await instanceConfigRepository.getEffectiveBlueskyConfig()
		: Config.auth.bluesky;
	if (_injectedBlueskyOAuthService) {
		return _injectedBlueskyOAuthService;
	}
	if (generation !== _blueskyOAuthGeneration) {
		throw new Error('Bluesky OAuth service resolution was invalidated before initialization');
	}
	const selection = _blueskyOAuthSelection;
	if (selection?.config === blueskyConfig) return selection.service;
	const signature = JSON.stringify(blueskyConfig);
	if (selection?.signature === signature) return selection.service;
	const next: BlueskyOAuthServiceSelection = {
		config: blueskyConfig,
		signature,
		service: createBlueskyOAuthService(blueskyConfig, unfurler),
	};
	_blueskyOAuthSelection = next;
	return next.service;
}

interface VoiceResources {
	readonly topology: VoiceTopology | null;
	readonly availability: VoiceAvailabilityService | null;
	readonly liveKit: ILiveKitService;
	readonly roomStore: IVoiceRoomStore;
	readonly health: VoiceBackendHealthSource | null;
	readonly removalOutbox: FluxerVoiceRemovalOutbox | null;
	readonly fluxerVoice: VoiceFluxerVoiceResources | null;
}

interface VoiceFluxerVoiceResources {
	readonly placement: FluxerVoicePlacement;
	readonly tokens: FluxerVoiceService;
	readonly nodeLoad: FluxerVoiceNodeLoad;
	readonly stopMetrics: () => void;
}

class VoiceResourceSession {
	readonly ready: Promise<void>;
	private current: VoiceResources | null = null;
	private stopCompletion: Promise<void> | null = null;

	constructor(
		private readonly topology: VoiceTopology | null,
		createResources: () => VoiceResources,
	) {
		this.ready = Promise.resolve().then(() => this.initialize(createResources));
	}

	get resources(): VoiceResources | null {
		return this.current;
	}

	get isStopped(): boolean {
		return this.stopCompletion !== null;
	}

	private async initialize(createResources: () => VoiceResources): Promise<void> {
		try {
			if (this.isStopped) throw new Error('Voice resources stopped before initialization');
			await this.topology?.initialize();
			if (this.isStopped) throw new Error('Voice resources stopped during initialization');
			this.current = createResources();
		} catch (error) {
			try {
				await this.topology?.shutdown();
			} catch (cleanupError) {
				throw new AggregateError([error, cleanupError], 'Failed to initialize and close voice resources');
			}
			throw error;
		}
	}

	shutdown(): Promise<void> {
		this.current?.health?.stop();
		this.current?.fluxerVoice?.stopMetrics();
		this.current = null;
		this.stopCompletion ??= this.close();
		return this.stopCompletion;
	}

	private async close(): Promise<void> {
		const [closed] = await Promise.allSettled([this.topology?.shutdown(), this.ready]);
		if (closed.status === 'rejected') throw closed.reason;
	}
}

let voiceSession: VoiceResourceSession | null = null;
let voiceResourcesStopped = false;

function createVoiceSession(): VoiceResourceSession {
	if (!Config.voice.enabled) {
		return new VoiceResourceSession(null, () => ({
			topology: null,
			availability: null,
			liveKit: new DisabledLiveKitService(),
			roomStore: new InMemoryVoiceRoomStore(),
			health: null,
			removalOutbox: null,
			fluxerVoice: null,
		}));
	}
	const kvClient = getKVClient();
	const gatewayService = getGatewayService();
	const topology = new VoiceTopology(new VoiceRepository(), kvClient);
	return new VoiceResourceSession(topology, () => {
		const nodeLoad = new FluxerVoiceNodeLoad();
		const fluxerVoice = new FluxerVoiceService(topology, nodeLoad);
		const health = new VoiceBackendHealthSource(topology, {
			sampleFluxerVoice: async (server) => {
				await nodeLoad.sample(fluxerVoice, server);
				await syncDirectSwitch(fluxerVoice, server, nodeLoad.boot(server)?.bootId ?? null);
			},
			fluxerVoiceBoot: (server) => nodeLoad.boot(server)?.bootId ?? null,
			onDown: publishVoiceServersDown,
			onUp: publishVoiceServersUp,
			announceDown: (server) => announceVoiceServerDown(kvClient, server),
		});
		health.start();
		const removalOutbox = new FluxerVoiceRemovalOutbox(kvClient, fluxerVoice);
		const availability = new VoiceAvailabilityService(topology, new VoiceServerLoadTracker({gatewayService}), health);
		const roomStore = new VoiceRoomStore(kvClient);
		return {
			topology,
			availability,
			liveKit: new VoiceBackendRouter(
				new LiveKitService(topology),
				fluxerVoice,
				topology,
				removalOutbox,
				roomStore.fluxerVoice,
				gatewayService,
			),
			roomStore,
			health,
			removalOutbox,
			fluxerVoice: {
				placement: new FluxerVoicePlacement(
					availability,
					nodeLoad,
					roomStore,
					fluxerVoice,
					voiceQosRoomClass,
					voiceOpsPlacementHooks,
				),
				tokens: fluxerVoice,
				nodeLoad,
				stopMetrics: registerFluxerVoiceServerUp(() =>
					topology.listFluxerVoiceServers().map((server) => ({
						regionId: server.regionId,
						serverId: server.serverId,
						up: health.get(server).status === 'up',
					})),
				),
			},
		};
	});
}

export async function ensureVoiceResourcesInitialized(): Promise<void> {
	if (voiceResourcesStopped) throw new Error('Voice resources are shut down');
	const session = (voiceSession ??= createVoiceSession());
	try {
		await session.ready;
	} catch (error) {
		if (voiceSession === session) voiceSession = null;
		throw error;
	}
	if (voiceSession !== session) throw new Error('Voice resource initialization was superseded');
	if (session.isStopped) throw new Error('Voice resources stopped during initialization');
}

export async function shutdownVoiceResources(): Promise<void> {
	voiceResourcesStopped = true;
	await voiceSession?.shutdown();
}

export function getVoiceTopology(): VoiceTopology | null {
	return voiceSession?.resources?.topology ?? null;
}

export function getVoiceServerHealth(): VoiceBackendHealthSource | null {
	return voiceSession?.resources?.health ?? null;
}

export function getVoiceAvailabilityService(): VoiceAvailabilityService | null {
	return voiceSession?.resources?.availability ?? null;
}

export function getLiveKitServiceInstance(): ILiveKitService | null {
	return voiceSession?.resources?.liveKit ?? null;
}

export function getFluxerVoiceQosResources(): Pick<VoiceFluxerVoiceResources, 'tokens' | 'nodeLoad'> | null {
	return voiceSession?.resources?.fluxerVoice ?? null;
}

export function getFluxerVoiceResources(): Pick<VoiceFluxerVoiceResources, 'placement' | 'tokens'> | null {
	return voiceSession?.resources?.fluxerVoice ?? null;
}

export function getVoiceRoomStoreInstance(): IVoiceRoomStore | null {
	return voiceSession?.resources?.roomStore ?? null;
}

export function getFluxerVoiceRemovalOutbox(): FluxerVoiceRemovalOutbox | null {
	return voiceSession?.resources?.removalOutbox ?? null;
}

export function resetServiceRegistryForTesting(): void {
	_kvClient = null;
	_snowflakeService = null;
	resetBlueskyOAuthServiceCache();
	const previousVoiceSession = voiceSession;
	voiceSession = null;
	voiceResourcesStopped = false;
	void previousVoiceSession?.shutdown().catch((error) => {
		Logger.error({error}, 'Failed to close voice resources during registry reset');
	});
}

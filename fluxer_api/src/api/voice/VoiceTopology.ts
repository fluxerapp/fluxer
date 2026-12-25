// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {RefreshSubscription, RefreshSubscriptionUnavailableError} from '@app/api/utils/RefreshSubscription';
import {VOICE_CONFIGURATION_CHANNEL} from '@app/api/voice/VoiceConstants';
import type {VoiceRegionMetadata, VoiceRegionRecord, VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {VoiceRepository} from '@app/api/voice/VoiceRepository';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

type Subscriber = () => void;

export type VoiceServerNodeState = 'stopping' | 'ready' | 'down';

export interface VoiceServerConfigurationMessage {
	type: 'server_created' | 'server_updated' | 'server_deleted';
	regionId: string;
	serverId: string;
	node?: VoiceServerNodeState;
}

type ServerMessageListener = (message: VoiceServerConfigurationMessage) => void;

interface ReceivedServerMessage {
	message: VoiceServerConfigurationMessage;
	sequence: number;
}

function serverKey(server: Pick<VoiceServerConfigurationMessage, 'regionId' | 'serverId'>): string {
	return `${server.regionId}\u0000${server.serverId}`;
}

const SERVER_MESSAGE_TYPES: ReadonlySet<string> = new Set(['server_created', 'server_updated', 'server_deleted']);

function parseVoiceServerConfigurationMessage(raw: string): VoiceServerConfigurationMessage | null {
	let value: unknown;
	try {
		value = JSON.parse(raw);
	} catch {
		return null;
	}
	if (value === null || typeof value !== 'object') return null;
	const {type, regionId, serverId, node} = value as Record<string, unknown>;
	if (typeof type !== 'string' || !SERVER_MESSAGE_TYPES.has(type)) return null;
	if (typeof regionId !== 'string' || typeof serverId !== 'string') return null;
	return {
		type: type as VoiceServerConfigurationMessage['type'],
		regionId,
		serverId,
		...((node === 'stopping' || node === 'ready' || node === 'down') && {node}),
	};
}

export class VoiceTopology {
	private regions: Map<string, VoiceRegionRecord> = new Map();
	private serversByRegion: Map<string, Array<VoiceServerRecord>> = new Map();
	private fluxerVoiceServersByRegion: Map<string, Array<VoiceServerRecord>> = new Map();
	private defaultRegionId: string | null = null;
	private subscribers: Set<Subscriber> = new Set();
	private serverMessageListeners: Set<ServerMessageListener> = new Set();
	private pendingServerMessages: Array<ReceivedServerMessage> = [];
	private receivedServerMessages = 0;
	private stoppingReceivedAt: Map<string, number> = new Map();
	private serverIdRegions: Map<string, string | null> = new Map();
	private serverRotationIndex: Map<string, number> = new Map();
	private stopped = false;
	private readonly refreshSubscription = new RefreshSubscription({
		name: 'VoiceTopology',
		channels: [VOICE_CONFIGURATION_CHANNEL],
		refresh: () => this.reload(),
		shouldRefresh: (_channel, message) => this.receiveServerMessage(message),
		onRefreshError: (error) => {
			Logger.error({error}, 'Failed to reload voice topology from KV notification');
		},
	});

	constructor(
		private voiceRepository: VoiceRepository,
		private kvClient: IKVProvider | null,
	) {}

	async initialize(): Promise<void> {
		try {
			await this.refreshSubscription.start(this.kvClient);
		} catch (error) {
			if (!(error instanceof RefreshSubscriptionUnavailableError)) throw error;
			Logger.error({error}, 'Voice configuration subscription unavailable, loading topology without live updates');
			await this.reload();
		}
	}

	getDefaultRegionId(): string | null {
		return this.defaultRegionId;
	}

	getAllRegions(): Array<VoiceRegionRecord> {
		return Array.from(this.regions.values());
	}

	getRegionMetadataList(): Array<VoiceRegionMetadata> {
		return this.getAllRegions().map((region) => ({
			id: region.id,
			name: region.name,
			emoji: region.emoji,
			latitude: region.latitude,
			longitude: region.longitude,
			isDefault: region.isDefault,
			hidden: region.hidden,
			vipOnly: region.restrictions.vipOnly,
			requiredGuildFeatures: Array.from(region.restrictions.requiredGuildFeatures),
		}));
	}

	getServersForRegion(regionId: string): Array<VoiceServerRecord> {
		return (this.serversByRegion.get(regionId) ?? []).slice();
	}

	getServer(regionId: string, serverId: string): VoiceServerRecord | null {
		const servers = this.serversByRegion.get(regionId);
		if (!servers) {
			return null;
		}
		return servers.find((server) => server.serverId === serverId) ?? null;
	}

	getFluxerVoiceServersForRegion(regionId: string): Array<VoiceServerRecord> {
		return (this.fluxerVoiceServersByRegion.get(regionId) ?? []).slice();
	}

	getFluxerVoiceServer(regionId: string, serverId: string): VoiceServerRecord | null {
		return this.fluxerVoiceServersByRegion.get(regionId)?.find((server) => server.serverId === serverId) ?? null;
	}

	listFluxerVoiceServers(): Array<VoiceServerRecord> {
		return Array.from(this.fluxerVoiceServersByRegion.values()).flat();
	}

	registerSubscriber(subscriber: Subscriber): void {
		this.subscribers.add(subscriber);
	}

	onServerMessage(listener: ServerMessageListener): () => void {
		this.serverMessageListeners.add(listener);
		return () => {
			this.serverMessageListeners.delete(listener);
		};
	}

	getServerIdRegion(serverId: string): string | null | undefined {
		return this.serverIdRegions.get(serverId);
	}

	private receiveServerMessage(raw: string): boolean {
		const message = parseVoiceServerConfigurationMessage(raw);
		if (message?.node === 'down') {
			this.deliverServerMessages([message]);
			return false;
		}
		if (message === null || this.serverMessageListeners.size === 0) return true;
		this.receivedServerMessages += 1;
		const sequence = this.receivedServerMessages;
		if (message.node === 'stopping') {
			this.stoppingReceivedAt.set(serverKey(message), sequence);
			this.deliverServerMessages([message]);
			return true;
		}
		this.pendingServerMessages.push({message, sequence});
		return true;
	}

	private supersededByStopping({message, sequence}: ReceivedServerMessage): boolean {
		return message.node === 'ready' && (this.stoppingReceivedAt.get(serverKey(message)) ?? 0) > sequence;
	}

	private async reload(): Promise<void> {
		const received = this.pendingServerMessages.splice(0);
		try {
			await this.load();
		} finally {
			this.deliverServerMessages(
				received.filter((entry) => !this.supersededByStopping(entry)).map((entry) => entry.message),
			);
		}
	}

	private deliverServerMessages(messages: Array<VoiceServerConfigurationMessage>): void {
		if (this.stopped) return;
		for (const message of messages) {
			for (const listener of this.serverMessageListeners) {
				try {
					listener(message);
				} catch (error) {
					Logger.error({error}, 'VoiceTopology server message listener threw an error');
				}
			}
		}
	}

	private async load(): Promise<void> {
		const regionsWithServers = await this.voiceRepository.listRegionsWithServers();
		if (this.stopped) return;
		const newRegions: Map<string, VoiceRegionRecord> = new Map();
		const newServers: Map<string, Array<VoiceServerRecord>> = new Map();
		const newFluxerVoiceServers: Map<string, Array<VoiceServerRecord>> = new Map();
		const newServerIdRegions: Map<string, string | null> = new Map();
		for (const region of regionsWithServers) {
			for (const server of region.servers) {
				const known = newServerIdRegions.get(server.serverId);
				newServerIdRegions.set(server.serverId, known === undefined || known === region.id ? region.id : null);
			}
			const sortedServers = region.servers
				.slice()
				.sort((a, b) => a.serverId.localeCompare(b.serverId))
				.map((server) => ({
					...server,
					restrictions: {
						vipOnly: server.restrictions.vipOnly,
						requiredGuildFeatures: new Set(server.restrictions.requiredGuildFeatures),
						allowedGuildIds: new Set(server.restrictions.allowedGuildIds),
						allowedUserIds: new Set(server.restrictions.allowedUserIds),
					},
				}));
			const regionRecord: VoiceRegionRecord = {
				id: region.id,
				name: region.name,
				emoji: region.emoji,
				latitude: region.latitude,
				longitude: region.longitude,
				isDefault: region.isDefault,
				hidden: region.hidden,
				restrictions: {
					vipOnly: region.restrictions.vipOnly,
					requiredGuildFeatures: new Set(region.restrictions.requiredGuildFeatures),
					allowedGuildIds: new Set(region.restrictions.allowedGuildIds),
					allowedUserIds: new Set(region.restrictions.allowedUserIds),
				},
				createdAt: region.createdAt,
				updatedAt: region.updatedAt,
			};
			newRegions.set(region.id, regionRecord);
			newServers.set(
				region.id,
				sortedServers.filter((server) => server.backend === 'livekit'),
			);
			newFluxerVoiceServers.set(
				region.id,
				sortedServers.filter((server) => server.backend === 'fluxer_voice'),
			);
		}
		this.regions = newRegions;
		this.serversByRegion = newServers;
		this.fluxerVoiceServersByRegion = newFluxerVoiceServers;
		this.serverIdRegions = newServerIdRegions;
		this.recalculateServerRotation();
		this.recalculateDefaultRegion();
		this.notifySubscribers();
	}

	private recalculateServerRotation(): void {
		const newIndex = new Map<string, number>();
		for (const [regionId, servers] of this.serversByRegion.entries()) {
			if (servers.length === 0) {
				continue;
			}
			const previousIndex = this.serverRotationIndex.get(regionId) ?? 0;
			newIndex.set(regionId, previousIndex % servers.length);
		}
		this.serverRotationIndex = newIndex;
	}

	private recalculateDefaultRegion(): void {
		const regions = Array.from(this.regions.values());
		let defaultRegion: VoiceRegionRecord | null = null;
		for (const region of regions) {
			if (region.isDefault) {
				defaultRegion = region;
				break;
			}
		}
		if (!defaultRegion && regions.length > 0) {
			defaultRegion = regions[0];
		}
		this.defaultRegionId = defaultRegion ? defaultRegion.id : null;
	}

	private notifySubscribers(): void {
		for (const subscriber of this.subscribers) {
			try {
				subscriber();
			} catch (error) {
				Logger.error({error}, 'VoiceTopology subscriber threw an error');
			}
		}
	}

	shutdown(): Promise<void> {
		this.stopped = true;
		return this.refreshSubscription.stop();
	}
}

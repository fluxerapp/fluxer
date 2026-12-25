// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import {FluxerVoiceRoomStore, type IFluxerVoiceRoomStore} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import type {VoiceServerBackend} from '@app/api/voice/VoiceModel';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export interface PinnedRoomServer {
	regionId: string;
	serverId: string;
	endpoint: string;
}

export interface VoiceRoomServer {
	backend: VoiceServerBackend;
	regionId: string;
	serverId: string;
}

export class VoiceRoomStore {
	private kvClient: IKVProvider;
	private readonly keyPrefix = 'voice:room:server';
	readonly fluxerVoice: IFluxerVoiceRoomStore;

	constructor(kvClient: IKVProvider) {
		this.kvClient = kvClient;
		this.fluxerVoice = new FluxerVoiceRoomStore(kvClient);
	}

	private getRoomKey(guildId: GuildID | undefined, channelId: ChannelID): string {
		if (guildId === undefined) {
			return `${this.keyPrefix}:dm:${channelId}`;
		}
		return `${this.keyPrefix}:guild:${guildId}:${channelId}`;
	}

	async pinRoomServer(
		guildId: GuildID | undefined,
		channelId: ChannelID,
		regionId: string,
		serverId: string,
		endpoint: string,
	): Promise<void> {
		const key = this.getRoomKey(guildId, channelId);
		await this.kvClient.set(
			key,
			JSON.stringify({
				regionId,
				serverId,
				endpoint,
				updatedAt: new Date().toISOString(),
			}),
		);
	}

	async getPinnedRoomServer(guildId: GuildID | undefined, channelId: ChannelID): Promise<PinnedRoomServer | null> {
		const key = this.getRoomKey(guildId, channelId);
		const data = await this.kvClient.get(key);
		if (!data) return null;
		const parsed = parseJsonRecord(data);
		const regionId = typeof parsed?.regionId === 'string' ? parsed.regionId : null;
		const serverId = typeof parsed?.serverId === 'string' ? parsed.serverId : null;
		const endpoint = typeof parsed?.endpoint === 'string' ? parsed.endpoint : null;
		if (!regionId || !serverId || !endpoint) {
			return null;
		}
		return {
			regionId,
			serverId,
			endpoint,
		};
	}

	async deleteRoomServer(guildId: GuildID | undefined, channelId: ChannelID): Promise<void> {
		const key = this.getRoomKey(guildId, channelId);
		await this.kvClient.del(key);
	}

	async resolveRoomServers(guildId: GuildID | undefined, channelId: ChannelID): Promise<Array<VoiceRoomServer>> {
		const [affinity, pin] = await Promise.all([
			this.fluxerVoice.get(guildId, channelId),
			this.getPinnedRoomServer(guildId, channelId),
		]);
		const servers: Array<VoiceRoomServer> = [];
		if (affinity) servers.push({backend: 'fluxer_voice', regionId: affinity.regionId, serverId: affinity.serverId});
		if (pin) servers.push({backend: 'livekit', regionId: pin.regionId, serverId: pin.serverId});
		return servers;
	}
}

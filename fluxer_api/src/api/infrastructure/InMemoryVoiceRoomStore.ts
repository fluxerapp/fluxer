// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import type {IFluxerVoiceRoomStore} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import type {VoiceRoomServer} from '@app/api/infrastructure/VoiceRoomStore';

export class InMemoryVoiceRoomStore {
	readonly fluxerVoice: IFluxerVoiceRoomStore = {
		claim: async () => null,
		refresh: async () => {},
		get: async () => null,
		release: async () => {},
		replace: async () => false,
		delete: async () => {},
		recordGrant: async () => {},
		recordMode: async () => {},
		isMesh: async () => false,
		wasMinted: async () => false,
		isConnecting: async () => false,
		nextControlVersion: async () => 0,
		nextSubscribeVersion: async () => 0,
	};

	async pinRoomServer(
		_guildId: GuildID | undefined,
		_channelId: ChannelID,
		_regionId: string,
		_serverId: string,
		_endpoint: string,
	): Promise<void> {}

	async getPinnedRoomServer(
		_guildId: GuildID | undefined,
		_channelId: ChannelID,
	): Promise<{
		regionId: string;
		serverId: string;
		endpoint: string;
	} | null> {
		return null;
	}

	async deleteRoomServer(_guildId: GuildID | undefined, _channelId: ChannelID): Promise<void> {}

	async resolveRoomServers(_guildId: GuildID | undefined, _channelId: ChannelID): Promise<Array<VoiceRoomServer>> {
		return [];
	}
}

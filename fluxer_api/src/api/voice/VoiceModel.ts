// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID, UserID} from '@app/api/BrandedTypes';

interface VoiceRestriction {
	vipOnly: boolean;
	requiredGuildFeatures: Set<string>;
	allowedGuildIds: Set<GuildID>;
	allowedUserIds: Set<UserID>;
}

export interface VoiceRegionRecord {
	id: string;
	name: string;
	emoji: string;
	latitude: number;
	longitude: number;
	isDefault: boolean;
	hidden: boolean;
	restrictions: VoiceRestriction;
	createdAt: Date | null;
	updatedAt: Date | null;
}

export type VoiceServerBackend = 'livekit' | 'fluxer_voice';

export interface VoiceServerRecord {
	regionId: string;
	serverId: string;
	endpoint: string;
	apiKey: string;
	apiSecret: string;
	latitude: number | null;
	longitude: number | null;
	isActive: boolean;
	softConnectionLimit: number | null;
	notes: string | null;
	restrictions: VoiceRestriction;
	internalEndpoint: string | null;
	draining: boolean;
	pinnedHostname: string | null;
	pinnedSoftLimit: boolean;
	publicIpv4: string | null;
	publicIpv6: string | null;
	backend: VoiceServerBackend;
	mediaOrigin: string | null;
	createdAt: Date | null;
	updatedAt: Date | null;
}

export interface VoiceRegionWithServers extends VoiceRegionRecord {
	servers: Array<VoiceServerRecord>;
}

export interface VoiceRegionMetadata {
	id: string;
	name: string;
	emoji: string;
	latitude: number;
	longitude: number;
	isDefault: boolean;
	hidden: boolean;
	vipOnly: boolean;
	requiredGuildFeatures: Array<string>;
}

export interface VoiceRegionAvailability extends VoiceRegionMetadata {
	isAccessible: boolean;
	restrictions: VoiceRestriction;
	serverCount: number;
	activeServerCount: number;
}

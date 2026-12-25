// SPDX-License-Identifier: AGPL-3.0-or-later

import {createGuildIDSet, createUserIDSet} from '@app/api/BrandedTypes';
import {
	BatchBuilder,
	deleteOneOrMany,
	executeConditional,
	fetchMany,
	fetchOne,
	upsertOne,
} from '@app/api/database/CassandraQueryExecution';
import {defineTable} from '@app/api/database/CassandraTableDsl';
import {Db} from '@app/api/database/CassandraTypes';
import {
	VOICE_REGION_COLUMNS,
	VOICE_SERVER_COLUMNS,
	type VoiceRegionRow,
	type VoiceServerRow,
} from '@app/api/database/types/VoiceTypes';
import type {
	VoiceRegionRecord,
	VoiceRegionWithServers,
	VoiceServerBackend,
	VoiceServerRecord,
} from '@app/api/voice/VoiceModel';

export type VoiceServerNodeFields = Partial<
	Pick<
		VoiceServerRecord,
		| 'endpoint'
		| 'draining'
		| 'latitude'
		| 'longitude'
		| 'softConnectionLimit'
		| 'publicIpv4'
		| 'publicIpv6'
		| 'mediaOrigin'
	>
>;

function readBackend(value: string | null): VoiceServerBackend {
	return value === null || value === 'livekit' ? 'livekit' : 'fluxer_voice';
}

function toIterable<T>(value: unknown): Array<T> {
	if (value === null || value === undefined) return [];
	if (value instanceof Set) return Array.from(value) as Array<T>;
	if (Array.isArray(value)) return value as Array<T>;
	return [value as T];
}

const VoiceRegions = defineTable<VoiceRegionRow, 'id'>({
	name: 'voice_regions',
	columns: VOICE_REGION_COLUMNS,
	primaryKey: ['id'],
});
const VoiceServers = defineTable<VoiceServerRow, 'region_id' | 'server_id'>({
	name: 'voice_servers',
	columns: VOICE_SERVER_COLUMNS,
	primaryKey: ['region_id', 'server_id'],
});
const LIST_REGIONS_CQL = VoiceRegions.selectCql();
const GET_REGION_CQL = VoiceRegions.selectCql({
	where: VoiceRegions.where.eq('id'),
});
const LIST_SERVERS_FOR_REGION_CQL = VoiceServers.selectCql({
	where: VoiceServers.where.eq('region_id'),
});
const GET_SERVER_CQL = VoiceServers.selectCql({
	where: [VoiceServers.where.eq('region_id'), VoiceServers.where.eq('server_id')],
});

export class VoiceRepository {
	async listRegions(): Promise<Array<VoiceRegionRecord>> {
		const rows = await fetchMany<VoiceRegionRow>(LIST_REGIONS_CQL, {});
		return rows.map((row) => this.mapRegionRow(row));
	}

	async listRegionsWithServers(): Promise<Array<VoiceRegionWithServers>> {
		const regions = await this.listRegions();
		const results: Array<VoiceRegionWithServers> = [];
		for (const region of regions) {
			const servers = await this.listServersForRegion(region.id);
			results.push({
				...region,
				servers,
			});
		}
		return results;
	}

	async getRegion(id: string): Promise<VoiceRegionRecord | null> {
		const row = await fetchOne<VoiceRegionRow>(GET_REGION_CQL, {id});
		return row ? this.mapRegionRow(row) : null;
	}

	async getRegionWithServers(id: string): Promise<VoiceRegionWithServers | null> {
		const region = await this.getRegion(id);
		if (!region) {
			return null;
		}
		const servers = await this.listServersForRegion(id);
		return {...region, servers};
	}

	async upsertRegion(region: VoiceRegionRecord): Promise<void> {
		const row: VoiceRegionRow = {
			id: region.id,
			name: region.name,
			emoji: region.emoji,
			latitude: region.latitude,
			longitude: region.longitude,
			is_default: region.isDefault,
			hidden: region.hidden,
			vip_only: region.restrictions.vipOnly,
			required_guild_features: new Set(region.restrictions.requiredGuildFeatures),
			allowed_guild_ids: new Set(Array.from(region.restrictions.allowedGuildIds).map((id) => BigInt(id))),
			allowed_user_ids: new Set(Array.from(region.restrictions.allowedUserIds).map((id) => BigInt(id))),
			created_at: region.createdAt ?? new Date(),
			updated_at: region.updatedAt ?? new Date(),
		};
		await upsertOne(VoiceRegions.upsertAll(row));
	}

	async deleteRegion(regionId: string): Promise<void> {
		const batch = new BatchBuilder();
		batch.addPrepared(VoiceRegions.deleteByPk({id: regionId}));
		const servers = await this.listServersForRegion(regionId);
		for (const server of servers) {
			batch.addPrepared(VoiceServers.deleteByPk({region_id: regionId, server_id: server.serverId}));
		}
		await batch.execute();
	}

	async createRegion(region: Omit<VoiceRegionRecord, 'createdAt' | 'updatedAt'>): Promise<VoiceRegionRecord> {
		const now = new Date();
		const fullRegion: VoiceRegionRecord = {
			...region,
			createdAt: now,
			updatedAt: now,
		};
		await this.upsertRegion(fullRegion);
		return fullRegion;
	}

	private async listServersForRegion(regionId: string): Promise<Array<VoiceServerRecord>> {
		const rows = await fetchMany<VoiceServerRow>(LIST_SERVERS_FOR_REGION_CQL, {region_id: regionId});
		return rows.map((row) => this.mapServerRow(row));
	}

	async listServers(regionId: string): Promise<Array<VoiceServerRecord>> {
		return this.listServersForRegion(regionId);
	}

	async getServer(regionId: string, serverId: string): Promise<VoiceServerRecord | null> {
		const row = await fetchOne<VoiceServerRow>(GET_SERVER_CQL, {region_id: regionId, server_id: serverId});
		return row ? this.mapServerRow(row) : null;
	}

	async createServer(server: Omit<VoiceServerRecord, 'createdAt' | 'updatedAt'>): Promise<VoiceServerRecord> {
		const now = new Date();
		const fullServer: VoiceServerRecord = {
			...server,
			createdAt: now,
			updatedAt: now,
		};
		await this.upsertServer(fullServer);
		return fullServer;
	}

	async createServerIfAbsent(server: Omit<VoiceServerRecord, 'createdAt' | 'updatedAt'>): Promise<boolean> {
		const now = new Date();
		return executeConditional(
			VoiceServers.insertIfNotExists(this.toServerRow({...server, createdAt: now, updatedAt: now})),
		);
	}

	async listAllServers(): Promise<Array<VoiceServerRecord>> {
		const regions = await this.listRegionsWithServers();
		return regions.flatMap((region) => region.servers);
	}

	async upsertServer(server: VoiceServerRecord): Promise<void> {
		await upsertOne(VoiceServers.upsertAll(this.toServerRow(server)));
	}

	async patchServerNodeFields(
		regionId: string,
		serverId: string,
		fields: VoiceServerNodeFields,
		updatedAt: Date,
	): Promise<void> {
		await fetchOne(
			VoiceServers.patchByPk(
				{region_id: regionId, server_id: serverId},
				{
					...(fields.endpoint !== undefined && {endpoint: Db.set(fields.endpoint)}),
					...(fields.draining !== undefined && {draining: Db.set(fields.draining)}),
					...(fields.latitude !== undefined && {latitude: Db.set(fields.latitude)}),
					...(fields.longitude !== undefined && {longitude: Db.set(fields.longitude)}),
					...(fields.softConnectionLimit !== undefined && {
						soft_connection_limit: Db.set(fields.softConnectionLimit),
					}),
					...(fields.publicIpv4 !== undefined && {public_ipv4: Db.set(fields.publicIpv4)}),
					...(fields.publicIpv6 !== undefined && {public_ipv6: Db.set(fields.publicIpv6)}),
					...(fields.mediaOrigin !== undefined && {media_origin: Db.set(fields.mediaOrigin)}),
					updated_at: Db.set(updatedAt),
				},
			),
		);
	}

	private toServerRow(server: VoiceServerRecord): VoiceServerRow {
		return {
			region_id: server.regionId,
			server_id: server.serverId,
			endpoint: server.endpoint,
			api_key: server.apiKey,
			api_secret: server.apiSecret,
			latitude: server.latitude ?? null,
			longitude: server.longitude ?? null,
			is_active: server.backend === 'fluxer_voice' ? false : server.isActive,
			fluxer_voice_active: server.backend === 'fluxer_voice' ? server.isActive : null,
			soft_connection_limit: server.softConnectionLimit ?? null,
			notes: server.notes,
			vip_only: server.restrictions.vipOnly,
			required_guild_features: new Set(server.restrictions.requiredGuildFeatures),
			allowed_guild_ids: new Set(Array.from(server.restrictions.allowedGuildIds).map((id) => BigInt(id))),
			allowed_user_ids: new Set(Array.from(server.restrictions.allowedUserIds).map((id) => BigInt(id))),
			internal_endpoint: server.internalEndpoint,
			draining: server.draining,
			pinned_hostname: server.pinnedHostname,
			pinned_soft_limit: server.pinnedSoftLimit,
			public_ipv4: server.publicIpv4,
			public_ipv6: server.publicIpv6,
			backend: server.backend,
			media_origin: server.mediaOrigin,
			created_at: server.createdAt ?? new Date(),
			updated_at: server.updatedAt ?? new Date(),
		};
	}

	async deleteServer(regionId: string, serverId: string): Promise<void> {
		await deleteOneOrMany(VoiceServers.deleteByPk({region_id: regionId, server_id: serverId}));
	}

	private mapRegionRow(row: VoiceRegionRow): VoiceRegionRecord {
		return {
			id: row.id,
			name: row.name,
			emoji: row.emoji,
			latitude: row.latitude,
			longitude: row.longitude,
			isDefault: row.is_default ?? false,
			hidden: row.hidden ?? false,
			restrictions: {
				vipOnly: row.vip_only ?? false,
				requiredGuildFeatures: new Set(toIterable<string>(row.required_guild_features)),
				allowedGuildIds: createGuildIDSet(new Set(toIterable<bigint>(row.allowed_guild_ids))),
				allowedUserIds: createUserIDSet(new Set(toIterable<bigint>(row.allowed_user_ids))),
			},
			createdAt: row.created_at,
			updatedAt: row.updated_at,
		};
	}

	private mapServerRow(row: VoiceServerRow): VoiceServerRecord {
		const backend = readBackend(row.backend ?? null);
		return {
			regionId: row.region_id,
			serverId: row.server_id,
			endpoint: row.endpoint,
			apiKey: row.api_key,
			apiSecret: row.api_secret,
			latitude: row.latitude ?? null,
			longitude: row.longitude ?? null,
			isActive: backend === 'fluxer_voice' ? (row.fluxer_voice_active ?? true) : (row.is_active ?? true),
			softConnectionLimit: row.soft_connection_limit ?? null,
			notes: row.notes ?? null,
			restrictions: {
				vipOnly: row.vip_only ?? false,
				requiredGuildFeatures: new Set(toIterable<string>(row.required_guild_features)),
				allowedGuildIds: createGuildIDSet(new Set(toIterable<bigint>(row.allowed_guild_ids))),
				allowedUserIds: createUserIDSet(new Set(toIterable<bigint>(row.allowed_user_ids))),
			},
			internalEndpoint: row.internal_endpoint ?? null,
			draining: row.draining ?? false,
			pinnedHostname: row.pinned_hostname ?? null,
			pinnedSoftLimit: row.pinned_soft_limit ?? false,
			publicIpv4: row.public_ipv4 ?? null,
			publicIpv6: row.public_ipv6 ?? null,
			backend,
			mediaOrigin: row.media_origin ?? null,
			createdAt: row.created_at,
			updatedAt: row.updated_at,
		};
	}
}

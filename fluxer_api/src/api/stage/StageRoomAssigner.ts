// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';
import type {CreatedRoom, ILiveKitService} from '@app/api/infrastructure/ILiveKitService';
import {guildVoiceRoomName, stageShardRoomName} from '@app/api/infrastructure/LiveKitService';
import {getCachedStageChannelsConfig} from '@app/api/stage/StageChannelsGate';
import type {StageRelayClient, StageRelayRoom, StageRelayState} from '@app/api/stage/StageRelayClient';
import {stageShardsReclaimedTotal} from '@app/api/stage/StageRelayMetrics';
import type {VoiceAccessContext, VoiceAvailabilityService} from '@app/api/voice/VoiceAvailabilityService';
import {selectVoiceRegionId} from '@app/api/voice/VoiceRegionSelection';
import type {StageChannelsConfig} from '@fluxer/schema/src/domains/admin/StageChannelsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import {AccessToken} from 'livekit-server-sdk';

const ORIGIN_FIELD = 'origin';
const NEXT_SHARD_FIELD = 'next';
const LOCK_TTL_SECONDS = 10;
const LOCK_RETRY_MS = 20;
const LOCK_ATTEMPTS = 250;
const ROOM_EMPTY_TIMEOUT_SECONDS = 300;
const ROOM_DEPARTURE_TIMEOUT_SECONDS = 20;
const ORIGIN_SPEAKER_HEADROOM = 50;
const RELAY_HEADROOM = 10;
const RELAY_TOKEN_TTL_SECONDS = 60 * 60 * 12;
const RELAY_TOKEN_CACHE_LIMIT = 20_000;
const STAGE_ROOM_CHANNELS_KEY = 'stage:rooms:channels';
const SHARD_OPEN_SPACING_MS = 2000;
const SHARD_RECLAIM_AFTER_MS = 2 * 60 * 1000;

export interface StageRoomServer {
	regionId: string;
	serverId: string;
	endpoint: string;
}

export interface StageRoom extends StageRoomServer {
	shard: number;
	room: string;
	count: number;
	requested?: number;
	capacity?: number;
	window?: number;
	recent?: number;
	openedAt?: number;
	emptySince?: number;
}

interface StageAssignment extends StageRoomServer {
	shard: number;
	room: string;
}

export interface StageAssignRequest {
	connectionId: string;
	region?: string;
	shard?: number;
	latitude?: string;
	longitude?: string;
}

export type StageAssignResult =
	| {connectionId: string; assignment: StageAssignment}
	| {connectionId: string; error: 'stage_full' | 'no_server'};

function shardField(shard: number): string {
	return shard === 0 ? ORIGIN_FIELD : `s${shard}`;
}

function parseRoom(raw: string | undefined): StageRoom | null {
	if (!raw) return null;
	try {
		const value = JSON.parse(raw) as Partial<StageRoom>;
		if (
			typeof value.regionId !== 'string' ||
			typeof value.serverId !== 'string' ||
			typeof value.endpoint !== 'string' ||
			typeof value.room !== 'string' ||
			typeof value.shard !== 'number' ||
			typeof value.count !== 'number'
		) {
			return null;
		}
		return value as StageRoom;
	} catch {
		return null;
	}
}

function originRoomCapacity(config: StageChannelsConfig): number {
	return (
		Math.max(config.origin_audience, config.shard_size) + config.max_speakers + ORIGIN_SPEAKER_HEADROOM + RELAY_HEADROOM
	);
}

function shardRoomCapacity(config: StageChannelsConfig): number {
	return config.shard_size + ORIGIN_SPEAKER_HEADROOM + RELAY_HEADROOM;
}

function sleep(ms: number): Promise<void> {
	return new Promise((resolve) => setTimeout(resolve, ms));
}

function stageShardsKey(channelId: ChannelID): string {
	return `stage:${channelId}:shards`;
}

function stageConnectionsKey(channelId: ChannelID): string {
	return `stage:${channelId}:conns`;
}

function connectionValue(shard: number, assignedAt: number): string {
	return `${shard}:${assignedAt}`;
}

function parseConnection(value: string): {shard: number; assignedAt: number} | null {
	const [shardText, assignedText] = value.split(':');
	const shard = Number.parseInt(shardText ?? '', 10);
	if (!Number.isFinite(shard) || shard < 0) return null;
	const assignedAt = Number.parseInt(assignedText ?? '0', 10);
	return {shard, assignedAt: Number.isFinite(assignedAt) ? assignedAt : 0};
}

function channelMember(guildId: GuildID, channelId: ChannelID): string {
	return `${guildId}:${channelId}`;
}

function parseStageRoomChannel(member: string): {guildId: string; channelId: string} | null {
	const [guildId, channelId] = member.split(':');
	return guildId && channelId && /^\d+$/u.test(guildId) && /^\d+$/u.test(channelId) ? {guildId, channelId} : null;
}

export class StageRoomAssigner {
	private readonly relayTokens = new Map<string, {token: string; refreshAt: number}>();

	constructor(
		private readonly kv: IKVProvider,
		private readonly liveKitService: ILiveKitService,
		private readonly voiceAvailabilityService: VoiceAvailabilityService,
		private readonly relayClient: StageRelayClient,
	) {}

	async listRooms(channelId: ChannelID): Promise<Array<StageRoom>> {
		const hash = await this.kv.hgetall(stageShardsKey(channelId));
		const rooms: Array<StageRoom> = [];
		for (const [field, raw] of Object.entries(hash)) {
			if (field === NEXT_SHARD_FIELD) continue;
			const room = parseRoom(raw);
			if (room) rooms.push(room);
		}
		return rooms.sort((a, b) => a.shard - b.shard);
	}

	async findRoomByName(channelId: ChannelID, roomName: string): Promise<StageRoom | null> {
		return (await this.listRooms(channelId)).find((room) => room.room === roomName) ?? null;
	}

	async hasShards(channelId: ChannelID): Promise<boolean> {
		return (await this.listRooms(channelId)).some((room) => room.shard > 0);
	}

	async assign(params: {
		guildId: GuildID;
		channelId: ChannelID;
		origin: StageRoomServer;
		context: VoiceAccessContext;
		requests: ReadonlyArray<StageAssignRequest>;
	}): Promise<{results: Array<StageAssignResult>; relaySyncNeeded: boolean}> {
		const config = getCachedStageChannelsConfig();
		const shardsAllowed = config.shards_enabled && (await this.relayClient.isHealthy());
		const outcome = await this.withLock(params.channelId, async () => {
			const shardsKey = stageShardsKey(params.channelId);
			const connsKey = stageConnectionsKey(params.channelId);
			const requestIds = params.requests.map((request) => request.connectionId);
			const [hash, existingShards] = await Promise.all([
				this.kv.hgetall(shardsKey),
				this.kv.hmget(connsKey, ...requestIds),
			]);
			const conns = new Map<string, number>();
			requestIds.forEach((connectionId, index) => {
				const parsed = parseConnection(existingShards[index] ?? '');
				if (parsed) conns.set(connectionId, parsed.shard);
			});
			const assignedAt = Date.now();
			const second = Math.floor(assignedAt / 1000);
			const rooms = new Map<number, StageRoom>();
			for (const [field, raw] of Object.entries(hash)) {
				if (field === NEXT_SHARD_FIELD) continue;
				const room = parseRoom(raw);
				if (room) rooms.set(room.shard, room);
			}
			let nextShard = Math.max(1, Number.parseInt(hash[NEXT_SHARD_FIELD] ?? '1', 10) || 1);
			const touched = new Set<number>();
			const originMoved = await this.placeOrigin(rooms, params, config, touched);
			const originCapacity = shardsAllowed
				? config.origin_audience
				: Math.max(config.origin_audience, config.shard_size);
			const newShards: Array<StageRoom> = [];
			const results: Array<StageAssignResult> = [];
			const connWrites: Array<[string, string]> = [];
			const capacityOf = (room: StageRoom) => {
				const wanted = room.shard === 0 ? originCapacity : config.shard_size;
				if (!room.capacity) return wanted;
				const reserved =
					room.shard === 0
						? config.max_speakers + ORIGIN_SPEAKER_HEADROOM + RELAY_HEADROOM
						: ORIGIN_SPEAKER_HEADROOM + RELAY_HEADROOM;
				return Math.min(wanted, Math.max(room.capacity - reserved, 0));
			};
			const recentOf = (room: StageRoom) => (room.window === second ? (room.recent ?? 0) : 0);
			const hasSpace = (room: StageRoom) => room.count < capacityOf(room);
			const isUp = (room: StageRoom) => room.shard === 0 || !this.isRoomDown(room);
			const underRate = (room: StageRoom) => !shardsAllowed || recentOf(room) < config.shard_join_rate;
			const take = (connectionId: string, room: StageRoom) => {
				room.count += 1;
				room.recent = recentOf(room) + 1;
				room.window = second;
				delete room.emptySince;
				touched.add(room.shard);
				connWrites.push([connectionId, connectionValue(room.shard, assignedAt)]);
				results.push({connectionId, assignment: toAssignment(room)});
			};
			for (const request of params.requests) {
				const existing = conns.get(request.connectionId);
				if (existing !== undefined) {
					const room = rooms.get(existing);
					if (room && isUp(room) && (room.shard === 0 || shardsAllowed)) {
						results.push({connectionId: request.connectionId, assignment: toAssignment(room)});
						continue;
					}
				}
				const preferred = request.shard !== undefined ? rooms.get(request.shard) : undefined;
				if (
					preferred &&
					(preferred.shard === 0 || shardsAllowed) &&
					isUp(preferred) &&
					hasSpace(preferred) &&
					underRate(preferred)
				) {
					take(request.connectionId, preferred);
					continue;
				}
				const originRoom = rooms.get(0);
				if (originRoom && hasSpace(originRoom) && underRate(originRoom)) {
					take(request.connectionId, originRoom);
					continue;
				}
				if (!shardsAllowed) {
					results.push({connectionId: request.connectionId, error: 'stage_full'});
					continue;
				}
				const regionId = this.pickRegion(params.context, request, `${params.guildId}:${params.channelId}`);
				const inRegion = [...rooms.values()]
					.filter((room) => room.shard > 0 && room.regionId === regionId && isUp(room) && hasSpace(room))
					.sort((a, b) => recentOf(a) - recentOf(b) || a.shard - b.shard);
				let target = inRegion.find(underRate);
				const openedRecently = inRegion.some(
					(room) => room.openedAt !== undefined && assignedAt - room.openedAt < SHARD_OPEN_SPACING_MS,
				);
				if (!target && !openedRecently) {
					const server = this.pickShardServer(regionId, params.context, [...rooms.values()]);
					if (server) {
						const shard = nextShard;
						const opened: StageRoom = {
							...server,
							shard,
							room: stageShardRoomName(params.guildId, params.channelId, shard),
							count: 0,
							requested: shardRoomCapacity(config),
							openedAt: assignedAt,
						};
						const created = await this.createRoom(opened, shardRoomCapacity(config));
						if (created) {
							opened.capacity = created.maxParticipants;
							nextShard += 1;
							rooms.set(shard, opened);
							newShards.push(opened);
							target = opened;
						}
					}
				}
				target ??= inRegion[0] ?? (originRoom && hasSpace(originRoom) ? originRoom : undefined);
				if (!target) {
					results.push({connectionId: request.connectionId, error: 'no_server'});
					continue;
				}
				take(request.connectionId, target);
			}
			const pipeline = this.kv.pipeline();
			for (const shard of touched) {
				const room = rooms.get(shard);
				if (room) pipeline.hset(shardsKey, shardField(room.shard), JSON.stringify(room));
			}
			pipeline.hset(shardsKey, NEXT_SHARD_FIELD, nextShard.toString());
			for (const [connectionId, value] of connWrites) pipeline.hset(connsKey, connectionId, value);
			pipeline.sadd(STAGE_ROOM_CHANNELS_KEY, channelMember(params.guildId, params.channelId));
			await pipeline.exec();
			return {
				results,
				shardsCreated: newShards.length > 0,
				relayStale: originMoved && [...rooms.values()].some((room) => room.shard > 0),
			};
		});
		return {results: outcome.results, relaySyncNeeded: outcome.shardsCreated || outcome.relayStale};
	}

	async followOrigin(params: {guildId: GuildID; channelId: ChannelID; origin: StageRoomServer}): Promise<void> {
		const [raw] = await this.kv.hmget(stageShardsKey(params.channelId), ORIGIN_FIELD);
		const stored = parseRoom(raw ?? undefined);
		if (!stored || (stored.serverId === params.origin.serverId && stored.regionId === params.origin.regionId)) return;
		const config = getCachedStageChannelsConfig();
		await this.withLock(params.channelId, async () => {
			const hash = await this.kv.hgetall(stageShardsKey(params.channelId));
			const found = new Map<number, StageRoom>();
			for (const [field, raw] of Object.entries(hash)) {
				if (field === NEXT_SHARD_FIELD) continue;
				const room = parseRoom(raw);
				if (room) found.set(room.shard, room);
			}
			if (!found.has(0)) return;
			const touched = new Set<number>();
			if (!(await this.placeOrigin(found, params, config, touched))) return;
			const origin = found.get(0);
			if (origin) await this.kv.hset(stageShardsKey(params.channelId), ORIGIN_FIELD, JSON.stringify(origin));
		});
	}

	private async placeOrigin(
		rooms: Map<number, StageRoom>,
		params: {guildId: GuildID; channelId: ChannelID; origin: StageRoomServer},
		config: StageChannelsConfig,
		touched: Set<number>,
	): Promise<boolean> {
		const stored = rooms.get(0);
		const requested = originRoomCapacity(config);
		const moved =
			stored !== undefined &&
			(stored.serverId !== params.origin.serverId || stored.regionId !== params.origin.regionId);
		if (stored && !moved && stored.requested === requested) return false;
		const origin: StageRoom = {
			...(stored ?? {}),
			...params.origin,
			shard: 0,
			room: guildVoiceRoomName(params.guildId, params.channelId),
			count: stored?.count ?? 0,
			requested,
		};
		const created = await this.createRoom(origin, requested);
		if (created) origin.capacity = created.maxParticipants;
		else if (moved) origin.capacity = undefined;
		else origin.capacity = stored?.capacity;
		rooms.set(0, origin);
		touched.add(0);
		return moved;
	}

	async release(channelId: ChannelID, connectionIds: ReadonlyArray<string>): Promise<void> {
		if (connectionIds.length === 0) return;
		await this.withLock(channelId, async () => {
			const shardsKey = stageShardsKey(channelId);
			const connsKey = stageConnectionsKey(channelId);
			const [hash, shards] = await Promise.all([this.kv.hgetall(shardsKey), this.kv.hmget(connsKey, ...connectionIds)]);
			const decrements = new Map<number, number>();
			const removed: Array<string> = [];
			for (const [position, connectionId] of connectionIds.entries()) {
				const value = shards[position];
				if (value == null) continue;
				removed.push(connectionId);
				const parsed = parseConnection(value);
				if (!parsed) continue;
				decrements.set(parsed.shard, (decrements.get(parsed.shard) ?? 0) + 1);
			}
			if (removed.length === 0) return;
			const pipeline = this.kv.pipeline();
			for (const [shard, amount] of decrements) {
				const field = shardField(shard);
				const room = parseRoom(hash[field]);
				if (!room) continue;
				room.count = Math.max(0, room.count - amount);
				pipeline.hset(shardsKey, field, JSON.stringify(room));
			}
			pipeline.hdel(connsKey, ...removed);
			await pipeline.exec();
		});
	}

	async closeAll(guildId: GuildID, channelId: ChannelID, since: number | null = null): Promise<boolean> {
		return this.withLock(channelId, async () => {
			if (since !== null) {
				const conns = await this.kv.hgetall(stageConnectionsKey(channelId));
				const placedSince = Object.values(conns).some((value) => (parseConnection(value)?.assignedAt ?? 0) >= since);
				if (placedSince) return false;
			}
			const rooms = await this.listRooms(channelId);
			await Promise.allSettled(
				rooms.map((room) =>
					this.liveKitService.deleteRoom({regionId: room.regionId, serverId: room.serverId, roomName: room.room}),
				),
			);
			await this.relayClient.closeStage(guildId, channelId);
			await this.kv.del(stageShardsKey(channelId), stageConnectionsKey(channelId));
			await this.kv.srem(STAGE_ROOM_CHANNELS_KEY, channelMember(guildId, channelId));
			return true;
		});
	}

	async listChannelsWithRooms(): Promise<Array<{guildId: string; channelId: string}>> {
		const members = await this.kv.smembers(STAGE_ROOM_CHANNELS_KEY);
		return members.flatMap((member) => {
			const parsed = parseStageRoomChannel(member);
			return parsed ? [parsed] : [];
		});
	}

	async reconcile(params: {
		guildId: GuildID;
		channelId: ChannelID;
		known: ReadonlySet<string>;
		assignedBefore: number;
	}): Promise<{released: number; remaining: number; reclaimed: number}> {
		const {guildId, channelId, known, assignedBefore} = params;
		return this.withLock(channelId, async () => {
			const shardsKey = stageShardsKey(channelId);
			const connsKey = stageConnectionsKey(channelId);
			const [hash, conns] = await Promise.all([this.kv.hgetall(shardsKey), this.kv.hgetall(connsKey)]);
			const counts = new Map<number, number>();
			const stale: Array<string> = [];
			for (const [connectionId, value] of Object.entries(conns)) {
				const parsed = parseConnection(value);
				if (!parsed || (!known.has(connectionId) && parsed.assignedAt < assignedBefore)) {
					stale.push(connectionId);
					continue;
				}
				counts.set(parsed.shard, (counts.get(parsed.shard) ?? 0) + 1);
			}
			const pipeline = this.kv.pipeline();
			const now = Date.now();
			let writes = 0;
			let reclaimed = 0;
			for (const [field, raw] of Object.entries(hash)) {
				if (field === NEXT_SHARD_FIELD) continue;
				const room = parseRoom(raw);
				if (!room) continue;
				const count = counts.get(room.shard) ?? 0;
				if (room.shard > 0 && count === 0 && room.emptySince !== undefined) {
					if (now - room.emptySince >= SHARD_RECLAIM_AFTER_MS) {
						pipeline.hdel(shardsKey, field);
						writes += 1;
						reclaimed += 1;
						continue;
					}
				}
				const emptySince = room.shard > 0 && count === 0 ? (room.emptySince ?? now) : undefined;
				if (room.count === count && room.emptySince === emptySince) continue;
				room.count = count;
				if (emptySince === undefined) delete room.emptySince;
				else room.emptySince = emptySince;
				pipeline.hset(shardsKey, field, JSON.stringify(room));
				writes += 1;
			}
			if (stale.length > 0) {
				pipeline.hdel(connsKey, ...stale);
				writes += 1;
			}
			if (writes > 0) await pipeline.exec();
			if (reclaimed > 0) stageShardsReclaimedTotal.inc('', reclaimed);
			const remaining = Object.keys(conns).length - stale.length;
			if (remaining === 0 && known.size === 0) {
				await this.kv.srem(STAGE_ROOM_CHANNELS_KEY, channelMember(guildId, channelId));
			}
			return {released: stale.length, remaining, reclaimed};
		});
	}

	async relayState(
		guildId: GuildID,
		channelId: ChannelID,
		rooms: ReadonlyArray<StageRoom>,
		speakerIds: ReadonlyArray<UserID>,
	): Promise<StageRelayState | null> {
		const origin = rooms.find((room) => room.shard === 0);
		if (!origin) return null;
		const originToken = await this.relayToken(origin, `relay_${guildId}_${channelId}`, {publish: false});
		if (!originToken) return null;
		const shards = rooms.filter((room) => room.shard > 0 && !this.isRoomDown(room));
		const speakers: StageRelayState['speakers'] = [];
		for (const userId of speakerIds) {
			const grants: Array<StageRelayRoom> = [];
			for (const shard of shards) {
				const token = await this.relayToken(shard, `m:${userId}`, {publish: true, userId});
				if (token) grants.push({room: shard.room, url: shard.endpoint, token});
			}
			speakers.push({user_id: userId.toString(), rooms: grants});
		}
		return {origin: {room: origin.room, url: origin.endpoint, token: originToken}, speakers};
	}

	private isRoomDown(room: StageRoom): boolean {
		const server = this.liveKitService.getServer(room.regionId, room.serverId);
		return server === null || this.voiceAvailabilityService.isServerDown(server);
	}

	private async relayToken(
		room: StageRoom,
		identity: string,
		options: {publish: boolean; userId?: UserID},
	): Promise<string | null> {
		const server = this.liveKitService.getServer(room.regionId, room.serverId);
		if (!server) return null;
		const cacheKey = `${room.regionId}|${room.serverId}|${server.apiKey}|${room.room}|${identity}`;
		const now = Date.now();
		const cached = this.relayTokens.get(cacheKey);
		if (cached && cached.refreshAt > now) return cached.token;
		const token = new AccessToken(server.apiKey, server.apiSecret, {
			identity,
			ttl: RELAY_TOKEN_TTL_SECONDS,
			metadata: JSON.stringify({stage_relay: 'true', room: room.room}),
			attributes: {
				'fluxer.stage_role': options.publish ? 'mirror' : 'relay',
				...(options.userId !== undefined ? {'fluxer.user_id': options.userId.toString()} : {}),
			},
		});
		token.addGrant({
			roomJoin: true,
			room: room.room,
			hidden: !options.publish,
			canSubscribe: !options.publish,
			canPublish: options.publish,
			canPublishData: false,
			canUpdateOwnMetadata: false,
		});
		const jwt = await token.toJwt();
		if (this.relayTokens.size >= RELAY_TOKEN_CACHE_LIMIT) {
			for (const [key, entry] of this.relayTokens) {
				if (entry.refreshAt <= now) this.relayTokens.delete(key);
			}
			if (this.relayTokens.size >= RELAY_TOKEN_CACHE_LIMIT) this.relayTokens.clear();
		}
		this.relayTokens.set(cacheKey, {token: jwt, refreshAt: now + (RELAY_TOKEN_TTL_SECONDS * 1000) / 2});
		return jwt;
	}

	private pickRegion(context: VoiceAccessContext, request: StageAssignRequest, selectionKey: string): string | null {
		const accessibleRegions = this.voiceAvailabilityService
			.getAvailableRegions(context)
			.filter((region) => region.isAccessible);
		const preferred =
			request.region && accessibleRegions.some((region) => region.id === request.region) ? request.region : null;
		return selectVoiceRegionId({
			preferredRegionId: preferred,
			mode: preferred ? 'explicit' : 'automatic',
			accessibleRegions,
			latitude: request.latitude,
			longitude: request.longitude,
			selectionKey,
		});
	}

	private pickShardServer(
		regionId: string | null,
		context: VoiceAccessContext,
		rooms: ReadonlyArray<StageRoom>,
	): StageRoomServer | null {
		if (!regionId) return null;
		const servers = this.voiceAvailabilityService
			.getAccessibleServersForRegion(regionId, context)
			.filter((server) => !this.voiceAvailabilityService.isServerDown(server));
		const roomsOn = (serverId: string) =>
			rooms.filter((room) => room.regionId === regionId && room.serverId === serverId).length;
		const spread = [...servers].sort((a, b) => roomsOn(a.serverId) - roomsOn(b.serverId))[0];
		if (spread) {
			return {regionId, serverId: spread.serverId, endpoint: spread.endpoint};
		}
		const accessibleRegions = this.voiceAvailabilityService
			.getAvailableRegions(context)
			.filter((region) => region.isAccessible);
		const selection = this.voiceAvailabilityService.selectServerOrFallback(regionId, context, accessibleRegions);
		if (!selection) return null;
		return {regionId: selection.regionId, serverId: selection.server.serverId, endpoint: selection.server.endpoint};
	}

	private async createRoom(room: StageRoom, maxParticipants: number): Promise<CreatedRoom | null> {
		return this.liveKitService.createRoom({
			regionId: room.regionId,
			serverId: room.serverId,
			roomName: room.room,
			maxParticipants,
			emptyTimeoutSeconds: ROOM_EMPTY_TIMEOUT_SECONDS,
			departureTimeoutSeconds: ROOM_DEPARTURE_TIMEOUT_SECONDS,
		});
	}

	private async withLock<T>(channelId: ChannelID, run: () => Promise<T>): Promise<T> {
		const key = `stage:${channelId}:assign_lock`;
		const token = crypto.randomUUID();
		for (let attempt = 0; attempt < LOCK_ATTEMPTS; attempt += 1) {
			if (await this.kv.acquireLock(key, token, LOCK_TTL_SECONDS)) {
				try {
					return await run();
				} finally {
					await this.kv.releaseLock(key, token).catch(() => false);
				}
			}
			await sleep(LOCK_RETRY_MS);
		}
		throw new Error(`Timed out waiting for the stage room lock of channel ${channelId}`);
	}
}

function toAssignment(room: StageRoom): StageAssignment {
	return {
		regionId: room.regionId,
		serverId: room.serverId,
		endpoint: room.endpoint,
		shard: room.shard,
		room: room.room,
	};
}

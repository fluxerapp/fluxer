// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import {voiceRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export interface FluxerVoiceAffinityTarget {
	regionId: string;
	serverId: string;
	endpoint: string;
}

export interface FluxerVoiceAffinity extends FluxerVoiceAffinityTarget {
	updatedAt: string;
}

const KEY_PREFIX = 'voice:room:fv';
const MINT_KEY_PREFIX = 'voice:fv:minted';
const VERSION_KEY_PREFIX = 'voice:fv:version';
const SUBSCRIBE_VERSION_KEY_PREFIX = 'voice:fv:subscribe-version';
const MODE_KEY_PREFIX = 'voice:fv:mode';
const MODE_MESH = 'mesh';
const MODE_HOSTED = 'hosted';
const SEEDED_VERSION_FLOOR = 1e12;
const SEED_ATTEMPTS = 4;
const AFFINITY_TTL_SECONDS = 24 * 60 * 60;
const MINT_TTL_SECONDS = 630;
const MINT_TTL_MS = MINT_TTL_SECONDS * 1000;
const CONNECT_GRACE_MS = 30_000;
const CLAIM_ATTEMPTS = 2;

function fluxerVoiceAffinityKey(guildId: GuildID | undefined, channelId: ChannelID): string {
	if (guildId === undefined) {
		return `${KEY_PREFIX}:dm:${channelId}`;
	}
	return `${KEY_PREFIX}:guild:${guildId}:${channelId}`;
}

function fluxerVoiceMintKey(roomName: string): string {
	return `${MINT_KEY_PREFIX}:${roomName}`;
}

function serialize(affinity: FluxerVoiceAffinity): string {
	return JSON.stringify({
		regionId: affinity.regionId,
		serverId: affinity.serverId,
		endpoint: affinity.endpoint,
		updatedAt: affinity.updatedAt,
	});
}

function parse(raw: string): FluxerVoiceAffinity | null {
	const parsed = parseJsonRecord(raw);
	const {regionId, serverId, endpoint, updatedAt} = parsed ?? {};
	if (
		typeof regionId !== 'string' ||
		typeof serverId !== 'string' ||
		typeof endpoint !== 'string' ||
		typeof updatedAt !== 'string' ||
		regionId === '' ||
		serverId === '' ||
		endpoint === ''
	) {
		return null;
	}
	return {regionId, serverId, endpoint, updatedAt};
}

export class FluxerVoiceRoomStore {
	constructor(
		private readonly kvClient: IKVProvider,
		private readonly now: () => number = () => Date.now(),
	) {}

	async claim(
		guildId: GuildID | undefined,
		channelId: ChannelID,
		target: FluxerVoiceAffinityTarget,
	): Promise<FluxerVoiceAffinity | null> {
		const key = fluxerVoiceAffinityKey(guildId, channelId);
		const value: FluxerVoiceAffinity = {...target, updatedAt: new Date().toISOString()};
		for (let attempt = 0; attempt < CLAIM_ATTEMPTS; attempt += 1) {
			if (await this.kvClient.setnx(key, serialize(value), AFFINITY_TTL_SECONDS)) {
				return value;
			}
			const raw = await this.kvClient.get(key);
			if (raw === null) continue;
			const winner = parse(raw);
			if (winner !== null) return winner;
			await this.kvClient.releaseLock(key, raw);
		}
		return null;
	}

	async refresh(guildId: GuildID | undefined, channelId: ChannelID): Promise<void> {
		await Promise.all([
			this.kvClient.expire(fluxerVoiceAffinityKey(guildId, channelId), AFFINITY_TTL_SECONDS),
			this.kvClient.expire(`${MODE_KEY_PREFIX}:${voiceRoomName(guildId, channelId)}`, AFFINITY_TTL_SECONDS),
		]);
	}

	async get(guildId: GuildID | undefined, channelId: ChannelID): Promise<FluxerVoiceAffinity | null> {
		const raw = await this.kvClient.get(fluxerVoiceAffinityKey(guildId, channelId));
		return raw === null ? null : parse(raw);
	}

	async replace(
		guildId: GuildID | undefined,
		channelId: ChannelID,
		expected: FluxerVoiceAffinity,
		target: FluxerVoiceAffinityTarget,
	): Promise<boolean> {
		const value: FluxerVoiceAffinity = {...target, updatedAt: new Date(this.now()).toISOString()};
		return this.kvClient.compareAndSwap(
			fluxerVoiceAffinityKey(guildId, channelId),
			serialize(expected),
			serialize(value),
			AFFINITY_TTL_SECONDS,
		);
	}

	async release(guildId: GuildID | undefined, channelId: ChannelID, stale: FluxerVoiceAffinity): Promise<void> {
		await this.kvClient.releaseLock(fluxerVoiceAffinityKey(guildId, channelId), serialize(stale));
	}

	async delete(guildId: GuildID | undefined, channelId: ChannelID): Promise<void> {
		await this.kvClient.del(fluxerVoiceAffinityKey(guildId, channelId));
		await this.kvClient.del(fluxerVoiceMintKey(voiceRoomName(guildId, channelId)));
	}

	async recordGrant(guildId: GuildID | undefined, channelId: ChannelID, serverId: string): Promise<void> {
		const key = fluxerVoiceMintKey(voiceRoomName(guildId, channelId));
		const mint = async (): Promise<void> => {
			await this.kvClient.hset(key, serverId, String(this.now() + MINT_TTL_MS));
			await this.kvClient.expire(key, MINT_TTL_SECONDS);
		};
		await Promise.all([mint(), this.refresh(guildId, channelId)]);
	}

	async recordMode(guildId: GuildID | undefined, channelId: ChannelID, mesh: boolean): Promise<void> {
		await this.kvClient.setex(
			`${MODE_KEY_PREFIX}:${voiceRoomName(guildId, channelId)}`,
			AFFINITY_TTL_SECONDS,
			mesh ? MODE_MESH : MODE_HOSTED,
		);
	}

	async isMesh(guildId: GuildID | undefined, channelId: ChannelID): Promise<boolean> {
		return (await this.kvClient.get(`${MODE_KEY_PREFIX}:${voiceRoomName(guildId, channelId)}`)) === MODE_MESH;
	}

	async wasMinted(roomName: string, serverId: string): Promise<boolean> {
		return this.mintedWithin(roomName, serverId, MINT_TTL_MS);
	}

	async isConnecting(roomName: string, serverId: string): Promise<boolean> {
		return this.mintedWithin(roomName, serverId, CONNECT_GRACE_MS);
	}

	private async mintedWithin(roomName: string, serverId: string, windowMs: number): Promise<boolean> {
		const expiresAt = Number((await this.kvClient.hgetall(fluxerVoiceMintKey(roomName)))[serverId]);
		return Number.isFinite(expiresAt) && expiresAt - MINT_TTL_MS + windowMs > this.now();
	}

	async nextControlVersion(roomName: string, userId: string): Promise<number> {
		return this.nextVersion(`${VERSION_KEY_PREFIX}:${roomName}:${userId}`);
	}

	async nextSubscribeVersion(roomName: string, userId: string): Promise<number> {
		return this.nextVersion(`${SUBSCRIBE_VERSION_KEY_PREFIX}:${roomName}:${userId}`);
	}

	private async nextVersion(key: string): Promise<number> {
		for (let attempt = 0; attempt < SEED_ATTEMPTS; attempt += 1) {
			await this.kvClient.setnx(key, String(this.now()), AFFINITY_TTL_SECONDS);
			const version = await this.kvClient.incr(key);
			if (version >= SEEDED_VERSION_FLOOR) {
				await this.kvClient.expire(key, AFFINITY_TTL_SECONDS);
				return version;
			}
			await this.kvClient.releaseLock(key, String(version));
		}
		throw new Error(`fluxer_voice control version ${key} could not be seeded`);
	}
}

export type IFluxerVoiceRoomStore = Pick<
	FluxerVoiceRoomStore,
	| 'claim'
	| 'refresh'
	| 'get'
	| 'release'
	| 'replace'
	| 'delete'
	| 'recordGrant'
	| 'recordMode'
	| 'isMesh'
	| 'wasMinted'
	| 'isConnecting'
	| 'nextControlVersion'
	| 'nextSubscribeVersion'
>;

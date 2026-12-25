// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID, UserID} from '@app/api/BrandedTypes';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const USER_ROOMS_PREFIX = 'voice:fv:user_rooms';
const GUILD_ROOMS_PREFIX = 'voice:fv:guild_rooms';
const INDEX_TTL_SECONDS = 24 * 60 * 60;

export interface VoiceQosRoomRef {
	regionId: string;
	serverId: string;
	room: string;
}

function voiceQosUserRoomsKey(userId: UserID | string): string {
	return `${USER_ROOMS_PREFIX}:${userId.toString()}`;
}

function voiceQosGuildRoomsKey(guildId: GuildID | string): string {
	return `${GUILD_ROOMS_PREFIX}:${guildId.toString()}`;
}

function roomMember(ref: VoiceQosRoomRef): string {
	return JSON.stringify([ref.regionId, ref.serverId, ref.room]);
}

function connectionMember(ref: VoiceQosRoomRef, identity: string): string {
	return JSON.stringify([ref.regionId, ref.serverId, ref.room, identity]);
}

function parseRoomRef(member: string): VoiceQosRoomRef | null {
	let parsed: unknown;
	try {
		parsed = JSON.parse(member);
	} catch {
		return null;
	}
	if (!Array.isArray(parsed) || parsed.length < 3 || !parsed.slice(0, 3).every((part) => typeof part === 'string')) {
		return null;
	}
	const [regionId, serverId, room] = parsed as [string, string, string];
	return {regionId, serverId, room};
}

function uniqueRooms(members: ReadonlyArray<string>): Array<VoiceQosRoomRef> {
	const rooms = new Map<string, VoiceQosRoomRef>();
	for (const member of members) {
		const ref = parseRoomRef(member);
		if (ref !== null) rooms.set(roomMember(ref), ref);
	}
	return [...rooms.values()];
}

export class VoiceQosRoomIndex {
	constructor(private readonly kvClient: IKVProvider) {}

	async joined(ref: VoiceQosRoomRef, userId: UserID, identity: string, guildId: GuildID | undefined): Promise<void> {
		const userKey = voiceQosUserRoomsKey(userId);
		await this.kvClient.sadd(userKey, connectionMember(ref, identity));
		await this.kvClient.expire(userKey, INDEX_TTL_SECONDS);
		if (guildId === undefined) return;
		const guildKey = voiceQosGuildRoomsKey(guildId);
		await this.kvClient.sadd(guildKey, roomMember(ref));
		await this.kvClient.expire(guildKey, INDEX_TTL_SECONDS);
	}

	async left(ref: VoiceQosRoomRef, userId: UserID, identity: string): Promise<boolean> {
		const key = voiceQosUserRoomsKey(userId);
		await this.kvClient.srem(key, connectionMember(ref, identity));
		const room = roomMember(ref);
		return (await this.kvClient.smembers(key)).some((member) => {
			const other = parseRoomRef(member);
			return other !== null && roomMember(other) === room;
		});
	}

	async finished(ref: VoiceQosRoomRef, guildId: GuildID | undefined): Promise<void> {
		if (guildId === undefined) return;
		await this.kvClient.srem(voiceQosGuildRoomsKey(guildId), roomMember(ref));
	}

	async roomsOfUser(userId: UserID | string): Promise<Array<VoiceQosRoomRef>> {
		return uniqueRooms(await this.kvClient.smembers(voiceQosUserRoomsKey(userId)));
	}

	async roomsOfGuild(guildId: GuildID | string): Promise<Array<VoiceQosRoomRef>> {
		return uniqueRooms(await this.kvClient.smembers(voiceQosGuildRoomsKey(guildId)));
	}
}

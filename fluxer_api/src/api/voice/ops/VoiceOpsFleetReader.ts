// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RoomListing} from '@app/api/infrastructure/ILiveKitService';
import {isDMRoom, parseRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import type {VoiceOpsDirectory} from '@app/api/voice/ops/VoiceOpsDirectory';
import {voiceOpsGuildMovedKey, voiceOpsMovedInKey, voiceOpsRoomMovedKey} from '@app/api/voice/ops/VoiceOpsExecutor';
import {type VoiceOpsNodeClient, voiceOpsHoldsRoom} from '@app/api/voice/ops/VoiceOpsNodeClient';
import type {VoiceOpsPlanFleet} from '@app/api/voice/ops/VoiceOpsPlanner';
import {type VoiceOpsNodeView, voiceOpsMajorityBuild} from '@app/api/voice/ops/VoiceOpsScoring';
import type {VoiceOpsFleetParticipant, VoiceOpsFleetRoom} from '@app/api/voice/ops/VoiceOpsSelector';
import {
	isVoiceRoomSpanned,
	type StoredVoiceRoomTopology,
	type VoiceRoomTopologyStore,
	voiceRoomMoveLockKey,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {VoiceQosControlClient} from '@app/api/voice/qos/VoiceQosControlClient';
import type {MigRoomInventory} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const ROOM_SEEN_PREFIX = 'voice:ops:room_seen';
const ROOM_SEEN_TTL_SECONDS = 24 * 60 * 60;
const MOVED_IN_WINDOW_MS = 15 * 60 * 1000;
const INVENTORY_PAGE = 200;
const INVENTORY_PAGES_MAX = 100;
const SESSION_PAGES_MAX = 100;
const NODE_CONCURRENCY = 4;

interface NodeRoom {
	serverId: string;
	regionId: string;
	inventory: MigRoomInventory | null;
	sessions: number;
}

function homeHostOf(hosts: ReadonlyArray<NodeRoom>): NodeRoom {
	return [...hosts].sort(
		(left, right) =>
			Number(right.inventory?.role === 'home') - Number(left.inventory?.role === 'home') ||
			right.sessions - left.sessions,
	)[0]!;
}

function voiceOpsRoomSeenKey(room: string): string {
	return `${ROOM_SEEN_PREFIX}:${room}`;
}

export interface VoiceOpsFleetSnapshot extends VoiceOpsPlanFleet {
	nodes: Array<VoiceOpsNodeView>;
	rooms: Array<VoiceOpsFleetRoom>;
}

export class VoiceOpsFleetReader {
	private enforcing = new Set<string>();

	constructor(
		private readonly directory: Pick<
			VoiceOpsDirectory,
			'views' | 'refreshStates' | 'refreshSummaries' | 'setRecentMovesIn'
		>,
		private readonly nodes: Pick<VoiceOpsNodeClient, 'inventory' | 'supports' | 'status'>,
		private readonly listRooms: (node: {regionId: string; serverId: string}) => Promise<RoomListing | null>,
		private readonly qos: Pick<VoiceQosControlClient, 'sessions'> | null,
		private readonly topology: Pick<VoiceRoomTopologyStore, 'read'>,
		private readonly kvClient: Pick<IKVProvider, 'mget' | 'setnx' | 'zrangebyscore'>,
		private readonly now: () => number = Date.now,
	) {}

	async read(): Promise<VoiceOpsFleetSnapshot> {
		this.enforcing = new Set();
		await this.directory.refreshStates();
		await this.directory.refreshSummaries();
		await this.refreshMovesIn();
		const nodes = this.directory.views();
		const perNode = await mapWithConcurrency(
			nodes.filter((node) => node.up),
			NODE_CONCURRENCY,
			async (node) => ({node, rooms: await this.nodeRooms(node), participants: await this.nodeParticipants(node)}),
		);
		const byRoom = new Map<string, Array<NodeRoom>>();
		const participants = new Map<string, Array<VoiceOpsFleetParticipant>>();
		const reached = new Set<string>();
		const answered = new Set<string>();
		for (const {node, rooms: listed, participants: owned} of perNode) {
			if (listed !== null) reached.add(node.serverId);
			if (listed?.complete === true) answered.add(node.serverId);
			for (const room of listed?.rooms ?? []) byRoom.set(room.name, [...(byRoom.get(room.name) ?? []), room.entry]);
			for (const [room, list] of owned) {
				participants.set(room, [...(participants.get(room) ?? []), ...list.map((p) => ({...p, owner: node.serverId}))]);
			}
		}
		const names = [...byRoom.keys()].sort();
		const rooms = await this.assemble(names, byRoom, participants, answered);
		const guilds = [...new Set(rooms.map((room) => room.guildId).filter((guild): guild is string => guild !== null))];
		const guildMoved = guilds.length === 0 ? [] : await this.kvClient.mget(...guilds.map(voiceOpsGuildMovedKey));
		return {
			nodes: nodes.map((node) => (node.up && !reached.has(node.serverId) ? {...node, up: false} : node)),
			rooms,
			guildMovedAtMs: new Map(
				guilds.flatMap((guild, index): Array<[string, number]> => {
					const at = Number(guildMoved[index]);
					return Number.isFinite(at) && at > 0 ? [[guild, at]] : [];
				}),
			),
			fleetBuild: voiceOpsMajorityBuild(nodes.map((node) => node.build)),
			nowMs: this.now(),
		};
	}

	private async refreshMovesIn(): Promise<void> {
		const nodes = this.directory.views();
		const counts = new Map<string, number>();
		const since = this.now() - MOVED_IN_WINDOW_MS;
		for (const node of nodes) {
			const moved = await this.kvClient.zrangebyscore(voiceOpsMovedInKey(node.serverId), since, '+inf');
			if (moved.length > 0) counts.set(node.serverId, moved.length);
		}
		this.directory.setRecentMovesIn(counts);
	}

	private async nodeRooms(
		node: VoiceOpsNodeView,
	): Promise<{rooms: Array<{name: string; entry: NodeRoom}>; complete: boolean} | null> {
		const ref = {regionId: node.regionId, serverId: node.serverId};
		if (node.migrateCapable && (await this.nodes.supports(ref))) {
			const rooms: Array<{name: string; entry: NodeRoom}> = [];
			let cursor: string | undefined;
			let complete = false;
			for (let page = 0; page < INVENTORY_PAGES_MAX && !complete; page += 1) {
				const result = await this.nodes.inventory(ref, {limit: INVENTORY_PAGE, ...(cursor !== undefined && {cursor})});
				if (result.status !== 'ok') return null;
				for (const inventory of result.value.rooms) {
					const sessions = (inventory.sessions.seamless ?? 0) + (inventory.sessions.legacy ?? 0);
					rooms.push({name: inventory.room, entry: {...ref, inventory, sessions}});
				}
				cursor = result.value.next_cursor;
				complete = cursor === undefined;
			}
			return {rooms, complete};
		}
		const listed = await this.listRooms(ref);
		if (listed === null) return null;
		return {
			rooms: listed.rooms
				.filter((room) => room.numParticipants > 0)
				.map((room) => ({name: room.name, entry: {...ref, inventory: null, sessions: room.numParticipants}})),
			complete: listed.unlisted === 0,
		};
	}

	private async nodeParticipants(
		node: VoiceOpsNodeView,
	): Promise<Map<string, Array<Omit<VoiceOpsFleetParticipant, 'owner'>>>> {
		const byRoom = new Map<string, Array<Omit<VoiceOpsFleetParticipant, 'owner'>>>();
		if (this.qos === null) return byRoom;
		const ref = {regionId: node.regionId, serverId: node.serverId};
		let cursor: string | undefined;
		for (let page = 0; page < SESSION_PAGES_MAX; page += 1) {
			const result = await this.qos.sessions(ref, {include_dm: true, ...(cursor !== undefined && {cursor})});
			if (result.status !== 'ok') break;
			for (const session of result.value.sessions) {
				if (session.role === 'preparing') continue;
				if (
					session.sources.some(
						(source) => source.level !== 'inform' || source.strikes.pauses + source.strikes.revokes > 0,
					)
				) {
					this.enforcing.add(session.room);
				}
				const mic = session.sources.find((source) => source.source === 'mic');
				const entry = {
					userId: session.user_id,
					conn: session.connection_id,
					class: session.class,
					camera: session.sources.some((source) => source.source === 'camera'),
					screen: session.sources.some((source) => source.source === 'screen'),
					legacy: null,
					talkBps: mic?.observed?.bps ?? 0,
				};
				byRoom.set(session.room, [...(byRoom.get(session.room) ?? []), entry]);
			}
			if (result.value.next_cursor === undefined) break;
			cursor = result.value.next_cursor;
		}
		return byRoom;
	}

	private async assemble(
		names: Array<string>,
		byRoom: Map<string, Array<NodeRoom>>,
		participants: Map<string, Array<VoiceOpsFleetParticipant>>,
		answered: ReadonlySet<string>,
	): Promise<Array<VoiceOpsFleetRoom>> {
		if (names.length === 0) return [];
		const nowMs = this.now();
		const [seen, moved, locks] = await Promise.all([
			this.kvClient.mget(...names.map(voiceOpsRoomSeenKey)),
			this.kvClient.mget(...names.map(voiceOpsRoomMovedKey)),
			this.kvClient.mget(...names.map(voiceRoomMoveLockKey)),
		]);
		const rooms: Array<VoiceOpsFleetRoom> = [];
		for (const [index, name] of names.entries()) {
			const context = parseRoomName(name);
			if (context === null) continue;
			const hosts = byRoom.get(name)!;
			const recorded = await this.topology.read(name);
			const topology =
				recorded !== null &&
				answered.has(recorded.record.home) &&
				!hosts.some((host) => host.serverId === recorded.record.home)
					? null
					: recorded;
			const spanned = topology !== null && isVoiceRoomSpanned(topology.record);
			const homeHost = topology === null ? homeHostOf(hosts) : null;
			const home = topology?.record.home ?? homeHost!.serverId;
			const homeRegion = topology?.record.home_region ?? homeHost!.regionId;
			const firstSeen = Number(seen[index]);
			if (!Number.isFinite(firstSeen) || firstSeen <= 0) {
				await this.kvClient.setnx(voiceOpsRoomSeenKey(name), String(nowMs), ROOM_SEEN_TTL_SECONDS);
			}
			const [movedFrom, movedAt] = (moved[index] ?? '').split('|');
			const inventories = hosts.map((host) => host.inventory).filter((entry) => entry !== null);
			const seamless = inventories.reduce((sum, entry) => sum + (entry.sessions.seamless ?? 0), 0);
			const legacy =
				inventories.reduce((sum, entry) => sum + (entry.sessions.legacy ?? 0), 0) +
				hosts.filter((host) => host.inventory === null).reduce((sum, host) => sum + host.sessions, 0);
			const classes = inventories.flatMap((entry) =>
				Object.entries(entry.classes)
					.filter(([, count]) => count > 0)
					.map(([cls]) => Number(cls)),
			);
			const roomParticipants = await this.placed(
				name,
				topology !== null && answered.has(topology.record.home) ? topology : null,
				home,
				new Set(hosts.map((host) => host.serverId)),
				participants.get(name) ?? [],
			);
			rooms.push({
				room: name,
				guildId: isDMRoom(context) ? null : context.guildId.toString(),
				channelId: context.channelId.toString(),
				dm: isDMRoom(context),
				home,
				homeRegion,
				nodes: [...new Set([home, ...hosts.map((host) => host.serverId)])],
				spanned,
				split: !spanned && hosts.filter((host) => host.sessions > 0).length > 1,
				sessions: seamless + legacy,
				seamless,
				legacy,
				egressBps: inventories.reduce((sum, entry) => sum + entry.egress_bps, 0),
				ingressBps: inventories.reduce((sum, entry) => sum + entry.ingress_bps, 0),
				maxClass: Math.max(0, ...classes, ...roomParticipants.map((participant) => participant.class)),
				screens: inventories.reduce((sum, entry) => sum + (entry.publishers.screen ?? 0), 0),
				cameras: inventories.reduce((sum, entry) => sum + (entry.publishers.camera ?? 0), 0),
				qosActive: this.enforcing.has(name),
				ageMs: Number.isFinite(firstSeen) && firstSeen > 0 ? nowMs - firstSeen : 0,
				movedAtMs: movedAt === undefined || movedAt === '' ? null : Number(movedAt),
				movedFrom: movedFrom === undefined || movedFrom === '' ? null : movedFrom,
				locked: locks[index] !== null && locks[index] !== undefined,
				participants: roomParticipants,
			});
		}
		return rooms;
	}

	private async placed(
		room: string,
		topology: StoredVoiceRoomTopology | null,
		home: string,
		hosts: ReadonlySet<string>,
		listed: ReadonlyArray<VoiceOpsFleetParticipant>,
	): Promise<Array<VoiceOpsFleetParticipant>> {
		const owners =
			topology !== null && isVoiceRoomSpanned(topology.record) ? await this.spanOwners(room, topology) : null;
		if (owners !== null) {
			return owners.map((entry) => {
				const seen =
					listed.find((participant) => participant.conn === entry.conn && participant.owner === entry.owner) ??
					listed.find((participant) => participant.conn === entry.conn);
				return seen === undefined
					? {
							userId: entry.user_id,
							conn: entry.conn,
							owner: entry.owner,
							class: 0,
							camera: false,
							screen: false,
							legacy: null,
							talkBps: 0,
						}
					: {...seen, owner: entry.owner};
			});
		}
		const placed = new Map<string, VoiceOpsFleetParticipant>();
		for (const participant of listed) {
			if (!hosts.has(participant.owner)) continue;
			const known = placed.get(participant.conn);
			if (known === undefined || (known.owner !== home && participant.owner === home)) {
				placed.set(participant.conn, participant);
			}
		}
		return [...placed.values()];
	}

	private async spanOwners(
		room: string,
		topology: StoredVoiceRoomTopology,
	): Promise<Array<{user_id: string; conn: string; owner: string}> | null> {
		const status = await this.nodes.status(
			{regionId: topology.record.home_region, serverId: topology.record.home},
			{room},
		);
		if (status.status !== 'ok' || !voiceOpsHoldsRoom(status.value.room)) return null;
		return status.value.room.owners.length === 0 ? null : status.value.room.owners;
	}
}

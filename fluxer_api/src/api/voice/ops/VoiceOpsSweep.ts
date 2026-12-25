// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID, createGuildID, createUserID, type GuildID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ILiveKitService, RoomListing} from '@app/api/infrastructure/ILiveKitService';
import {
	isDMRoom,
	parseParticipantMetadataWithRaw,
	parseRoomName,
	voiceRoomName,
} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import {participantTokenNonce} from '@app/api/voice/FluxerVoiceRemovalOutbox';
import type {FluxerVoiceStageTreeStore} from '@app/api/voice/FluxerVoiceStageTreeStore';
import type {VoiceOpsConnGrants} from '@app/api/voice/ops/VoiceOpsConnGrants';
import {voiceOpsSweepClosedTotal} from '@app/api/voice/ops/VoiceOpsMetrics';
import {type VoiceOpsNodeClient, voiceOpsHoldsRoom} from '@app/api/voice/ops/VoiceOpsNodeClient';
import {type VoiceOpsTopologyRepair, voiceOpsRepairCounts} from '@app/api/voice/ops/VoiceOpsTopologyRepair';
import {
	isVoiceRoomSpanned,
	isVoiceRoomTopologyMember,
	type VoiceRoomMoveLock,
	type VoiceRoomTopology,
	VoiceRoomTopologyConflict,
	type VoiceRoomTopologyStore,
	voiceRoomTopologyNodes,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {MigOwnerEntry} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const VOICE_OPS_SWEEP_SETTLE_MS = 30_000;
const VOICE_OPS_SWEEP_GATEWAY_MS = 2 * 60 * 1000;
const SIGHTINGS_KEY = 'voice:ops:sweep:sightings';
const SIGHTINGS_TTL_SECONDS = 10 * 60;
const REMOVALS_PER_SWEEP = 25;
const STALE_ROOMS_KEY = 'voice:ops:sweep:stale_rooms';
const STALE_ROOMS_TTL_SECONDS = 10 * 60;
const IDENTITY_PATTERN = /^user_\d+_(.+)$/;

interface NodeRef {
	regionId: string;
	serverId: string;
}

interface NodeRooms {
	byRoom: Map<string, Array<NodeRef>>;
	complete: boolean;
}

type TopologyListings = Map<string, ReadonlySet<string> | null>;

interface GatewayState {
	connectionId: string;
	userId: string;
}

interface SweepSightings {
	epochs: Record<string, {epoch: number; at: number}>;
	gateway: Record<string, number>;
}

export interface VoiceOpsSweepResult {
	rooms: number;
	settling: number;
	locked: number;
	strayRemoved: number;
	foreignHeld: number;
	gatewayCleared: number;
	repaired: number;
	gathered: number;
	splitsHealed: number;
}

export interface VoiceOpsSweepDeps {
	topology: Pick<
		VoiceRoomTopologyStore,
		'topologyRooms' | 'read' | 'forgetRoom' | 'refresh' | 'affinityServer' | 'align'
	>;
	locks: Pick<VoiceRoomMoveLock, 'holder'>;
	stageTrees: Pick<FluxerVoiceStageTreeStore, 'rooms' | 'read'>;
	nodes: Pick<VoiceOpsNodeClient, 'status'>;
	repair: Pick<VoiceOpsTopologyRepair, 'repair' | 'promoteHome' | 'endEmptySpan'>;
	up: (serverId: string) => boolean;
	closesMovedToRejoin: (serverId: string) => boolean;
	endpointOf: (serverId: string) => string;
	grants: Pick<VoiceOpsConnGrants, 'noteOwner'>;
	liveKit: Pick<ILiveKitService, 'listParticipants' | 'removeParticipant' | 'listServers'>;
	listRooms: (node: {regionId: string; serverId: string}) => Promise<RoomListing | null>;
	gateway: Pick<
		IGatewayService,
		'getVoiceStatesForChannel' | 'disconnectVoiceUserIfInChannel' | 'listFluxerVoiceConnections'
	>;
	kvClient: Pick<IKVProvider, 'get' | 'setex' | 'smembers' | 'srem'>;
	activeJobs: () => Promise<ReadonlySet<string>>;
	gather: (room: string, cause: string) => Promise<{jobId: string} | null>;
	now: () => number;
}

function parseSightings(raw: string | null): SweepSightings {
	if (raw === null) return {epochs: {}, gateway: {}};
	try {
		const parsed = JSON.parse(raw) as Partial<SweepSightings>;
		return {epochs: parsed.epochs ?? {}, gateway: parsed.gateway ?? {}};
	} catch {
		return {epochs: {}, gateway: {}};
	}
}

function connectionOf(metadata: string): string | null {
	return parseParticipantMetadataWithRaw(metadata)?.context.connectionId ?? null;
}

function participantConnection(participant: {identity: string; metadata: string}): string | null {
	return connectionOf(participant.metadata) ?? IDENTITY_PATTERN.exec(participant.identity)?.[1] ?? null;
}

function roomOf(guildId: string | null, channelId: string): string | null {
	try {
		return voiceRoomName(
			guildId === null ? undefined : createGuildID(BigInt(guildId)),
			createChannelID(BigInt(channelId)),
		);
	} catch {
		return null;
	}
}

function topologyHeld(
	record: VoiceRoomTopology,
	listings: TopologyListings,
	owners: ReadonlyMap<string, MigOwnerEntry>,
): ((conn: string) => boolean) | null {
	if ([...listings.values()].some((conns) => conns === null)) return null;
	return (conn) => {
		const owner = owners.get(conn);
		if (owner === undefined) return [...listings.values()].some((conns) => conns!.has(conn));
		return isVoiceRoomTopologyMember(record, owner.owner) && listings.get(owner.owner)?.has(conn) === true;
	};
}

export async function queueVoiceOpsStaleRoom(kv: Pick<IKVProvider, 'sadd' | 'expire'>, room: string): Promise<void> {
	await kv.sadd(STALE_ROOMS_KEY, room);
	await kv.expire(STALE_ROOMS_KEY, STALE_ROOMS_TTL_SECONDS);
}

export class VoiceOpsSweep {
	constructor(private readonly deps: VoiceOpsSweepDeps) {}

	async run(): Promise<VoiceOpsSweepResult> {
		const {topology, kvClient, now} = this.deps;
		const previous = parseSightings(await kvClient.get(SIGHTINGS_KEY));
		const next: SweepSightings = {epochs: {}, gateway: {}};
		const result: VoiceOpsSweepResult = {
			rooms: 0,
			settling: 0,
			locked: 0,
			strayRemoved: 0,
			foreignHeld: 0,
			gatewayCleared: 0,
			repaired: 0,
			gathered: 0,
			splitsHealed: 0,
		};
		const nodeRooms = await this.nodeRooms();
		const activeJobs = await this.deps.activeJobs();
		const topologyRooms = (await topology.topologyRooms()).sort();
		result.gatewayCleared += await this.sweepGatewayRooms(new Set(topologyRooms), nodeRooms, previous, next);
		result.splitsHealed = await this.healSplits(new Set(topologyRooms), nodeRooms);
		for (const room of topologyRooms) {
			const stored = await topology.read(room);
			if (stored === null) {
				await topology.forgetRoom(room);
				continue;
			}
			result.rooms += 1;
			const {record} = stored;
			const seen = previous.epochs[room];
			const at = seen !== undefined && seen.epoch === record.topology_epoch ? seen.at : now();
			next.epochs[room] = {epoch: record.topology_epoch, at};
			if (now() - at < VOICE_OPS_SWEEP_SETTLE_MS) {
				result.settling += 1;
				continue;
			}
			if ((await this.deps.locks.holder(room)) !== null) {
				result.locked += 1;
				continue;
			}
			const status = await this.deps.nodes.status({regionId: record.home_region, serverId: record.home}, {room});
			const lost = new Set(
				voiceRoomTopologyNodes(record)
					.filter((node) => !this.deps.up(node.serverId))
					.map((node) => node.serverId),
			);
			const released = status.status === 'ok' && !voiceOpsHoldsRoom(status.value.room);
			if (released) lost.add(record.home);
			if (lost.size > 0) {
				const outcome = await this.deps.repair.repair(room, lost, stored, null, released ? 'released' : 'down');
				if (voiceOpsRepairCounts(outcome)) result.repaired += 1;
				continue;
			}
			if (status.status !== 'ok' || status.value.room === undefined) continue;
			if (status.value.room.role !== 'home') {
				await this.deps.repair.promoteHome(room, record, 'settle');
				continue;
			}
			if (isVoiceRoomSpanned(record) && status.value.room.owners.length === 0) {
				if (voiceOpsRepairCounts(await this.deps.repair.endEmptySpan(room, stored))) result.repaired += 1;
				continue;
			}
			await topology.refresh(room, record);
			const gatherCause = this.gatherCause(record, activeJobs);
			if (gatherCause !== null && (await this.deps.gather(room, gatherCause)) !== null) result.gathered += 1;
			const owners = new Map(status.value.room.owners.map((entry) => [entry.conn, entry]));
			for (const entry of owners.values()) await this.deps.grants.noteOwner(entry.conn, entry.owner);
			const strays = (nodeRooms.byRoom.get(room) ?? []).filter(
				(node) => !isVoiceRoomTopologyMember(record, node.serverId),
			);
			for (const node of strays) {
				if (result.strayRemoved >= REMOVALS_PER_SWEEP) break;
				result.strayRemoved += await this.removeStray(room, node);
			}
			const listed = await this.topologyListings(room, record);
			result.foreignHeld += this.countForeign(listed, owners);
			const held = topologyHeld(record, listed, owners);
			result.gatewayCleared += await this.reverseCheck(room, held, previous, next, result.gatewayCleared);
		}
		await kvClient.setex(SIGHTINGS_KEY, SIGHTINGS_TTL_SECONDS, JSON.stringify(next));
		return result;
	}

	private gatherCause(record: VoiceRoomTopology, activeJobs: ReadonlySet<string>): string | null {
		if (record.satellites.length === 0) return null;
		if (record.span_until !== undefined) return record.span_until <= this.deps.now() ? 'span_expiry' : null;
		if (record.job_id !== undefined && activeJobs.has(record.job_id)) return null;
		return `orphan_span:${record.job_id ?? 'none'}`;
	}

	private async nodeRooms(): Promise<NodeRooms> {
		const byRoom = new Map<string, Array<NodeRef>>();
		let complete = true;
		for (const server of this.deps.liveKit.listServers()) {
			if (!this.deps.up(server.serverId)) continue;
			const listing = await this.deps.listRooms(server);
			if (listing === null || listing.unlisted > 0) complete = false;
			for (const {name} of listing?.rooms ?? []) byRoom.set(name, [...(byRoom.get(name) ?? []), server]);
		}
		return {byRoom, complete};
	}

	private async sweepGatewayRooms(
		topologyRooms: ReadonlySet<string>,
		nodeRooms: NodeRooms,
		previous: SweepSightings,
		next: SweepSightings,
	): Promise<number> {
		const queued = new Set(await this.deps.kvClient.smembers(STALE_ROOMS_KEY));
		const listed = await this.gatewayRooms();
		const rooms = [...new Set([...[...queued].sort(), ...[...listed.keys()].sort()])].filter(
			(room) => !topologyRooms.has(room),
		);
		let cleared = 0;
		for (const room of rooms) {
			const context = parseRoomName(room);
			if (context === null) {
				if (queued.has(room)) await this.deps.kvClient.srem(STALE_ROOMS_KEY, room);
				continue;
			}
			const guildId = isDMRoom(context) ? undefined : context.guildId;
			const states = queued.has(room) ? await this.channelStates(guildId, context.channelId) : (listed.get(room) ?? []);
			if (states === null) continue;
			const held = nodeRooms.complete ? await this.heldConnections(room, nodeRooms.byRoom.get(room) ?? []) : null;
			if (held === null) {
				for (const state of states) {
					const key = `${room}\u0000${state.connectionId}`;
					next.gateway[key] = previous.gateway[key] ?? this.deps.now();
				}
				continue;
			}
			const unheld = states.filter((state) => !held.has(state.connectionId));
			const removed = await this.clearUnheld(room, guildId, context.channelId, unheld, previous, next, cleared);
			cleared += removed;
			if (queued.has(room) && removed === unheld.length) await this.deps.kvClient.srem(STALE_ROOMS_KEY, room);
		}
		return cleared;
	}

	private async gatewayRooms(): Promise<Map<string, Array<GatewayState>>> {
		const byRoom = new Map<string, Array<GatewayState>>();
		let listed: Awaited<ReturnType<IGatewayService['listFluxerVoiceConnections']>>;
		try {
			listed = await this.deps.gateway.listFluxerVoiceConnections();
		} catch {
			return byRoom;
		}
		for (const connection of listed.connections) {
			const room = roomOf(connection.guildId, connection.channelId);
			if (room === null) continue;
			byRoom.set(room, [
				...(byRoom.get(room) ?? []),
				{connectionId: connection.connectionId, userId: connection.userId},
			]);
		}
		return byRoom;
	}

	private async channelStates(
		guildId: GuildID | undefined,
		channelId: Parameters<typeof voiceRoomName>[1],
	): Promise<Array<GatewayState> | null> {
		try {
			return (await this.deps.gateway.getVoiceStatesForChannel({guildId, channelId})).voiceStates;
		} catch {
			return null;
		}
	}

	private async heldConnections(room: string, hosts: ReadonlyArray<NodeRef>): Promise<Set<string> | null> {
		const context = parseRoomName(room);
		if (context === null) return null;
		const held = new Set<string>();
		for (const node of hosts) {
			const listed = await this.deps.liveKit.listParticipants({
				guildId: isDMRoom(context) ? undefined : context.guildId,
				channelId: context.channelId,
				regionId: node.regionId,
				serverId: node.serverId,
				backend: 'fluxer_voice',
			});
			if (listed.status !== 'ok') return null;
			for (const participant of listed.participants) {
				const conn = participantConnection(participant);
				if (conn !== null) held.add(conn);
			}
		}
		return held;
	}

	private async removeStray(room: string, node: NodeRef): Promise<number> {
		const listed = await this.participantsOn(room, node);
		if (listed === null) return 0;
		return this.closeToRejoin(room, node, listed, 'stray_node', REMOVALS_PER_SWEEP);
	}

	private async participantsOn(
		room: string,
		node: NodeRef,
	): Promise<Array<{identity: string; metadata: string}> | null> {
		const context = parseRoomName(room);
		if (context === null) return null;
		const listed = await this.deps.liveKit.listParticipants({
			guildId: isDMRoom(context) ? undefined : context.guildId,
			channelId: context.channelId,
			regionId: node.regionId,
			serverId: node.serverId,
			backend: 'fluxer_voice',
		});
		return listed.status === 'ok' ? listed.participants : null;
	}

	private async closeToRejoin(
		room: string,
		node: NodeRef,
		participants: ReadonlyArray<{identity: string; metadata: string}>,
		kind: 'stray_node' | 'split',
		budget: number,
	): Promise<number> {
		const moved = this.deps.closesMovedToRejoin(node.serverId);
		if (!moved && kind === 'split') return 0;
		let closed = 0;
		for (const participant of participants.slice(0, budget)) {
			const tokenNonce = participantTokenNonce(participant.metadata);
			await this.deps.liveKit.removeParticipant(
				{
					...node,
					roomName: room,
					identity: participant.identity,
					...(tokenNonce !== undefined && {tokenNonce}),
				},
				moved ? 'moved' : undefined,
			);
			voiceOpsSweepClosedTotal.inc(`kind="${kind}"`);
			closed += 1;
		}
		return closed;
	}

	private async healSplits(topologyRooms: ReadonlySet<string>, nodeRooms: NodeRooms): Promise<number> {
		if (!nodeRooms.complete) return 0;
		let closed = 0;
		const split = [...nodeRooms.byRoom]
			.filter(([room, hosts]) => hosts.length > 1 && !topologyRooms.has(room))
			.sort(([left], [right]) => (left < right ? -1 : 1));
		if (split.length === 0) return 0;
		const stageRooms = new Set(await this.deps.stageTrees.rooms());
		for (const [room, hosts] of split) {
			if (closed >= REMOVALS_PER_SWEEP) break;
			if (stageRooms.has(room) || (await this.deps.stageTrees.read(room)) !== null) continue;
			if ((await this.deps.locks.holder(room)) !== null) continue;
			const affinity = await this.deps.topology.affinityServer(room);
			if (affinity === null) continue;
			const listed = await Promise.all(
				hosts.map(async (node) => ({node, participants: await this.participantsOn(room, node)})),
			);
			if (listed.some((entry) => entry.participants === null)) continue;
			const occupied = listed
				.filter((entry) => entry.participants!.length > 0)
				.sort(
					(left, right) =>
						right.participants!.length - left.participants!.length ||
						Number(right.node.serverId === affinity) - Number(left.node.serverId === affinity) ||
						(left.node.serverId < right.node.serverId ? -1 : 1),
				);
			if (occupied.length < 2) continue;
			const keep = occupied[0]!;
			if (keep.node.serverId !== affinity) {
				try {
					await this.deps.topology.align(room, {...keep.node, endpoint: this.deps.endpointOf(keep.node.serverId)});
				} catch (error) {
					if (error instanceof VoiceRoomTopologyConflict) continue;
					throw error;
				}
			}
			Logger.warn(
				{
					room,
					kept: keep.node.serverId,
					closed: occupied.filter((entry) => entry !== keep).map((e) => e.node.serverId),
				},
				'fluxer_voice call split across voice servers, the smaller parts rejoin the kept one',
			);
			for (const entry of occupied) {
				if (entry === keep) continue;
				closed += await this.closeToRejoin(room, entry.node, entry.participants!, 'split', REMOVALS_PER_SWEEP - closed);
			}
		}
		return closed;
	}

	private async topologyListings(room: string, record: VoiceRoomTopology): Promise<TopologyListings> {
		const context = parseRoomName(room);
		const listings: TopologyListings = new Map();
		for (const node of voiceRoomTopologyNodes(record)) {
			const listed =
				context === null
					? null
					: await this.deps.liveKit.listParticipants({
							guildId: isDMRoom(context) ? undefined : context.guildId,
							channelId: context.channelId,
							regionId: node.regionId,
							serverId: node.serverId,
							backend: 'fluxer_voice',
						});
			listings.set(
				node.serverId,
				listed?.status === 'ok'
					? new Set(listed.participants.flatMap((participant) => participantConnection(participant) ?? []))
					: null,
			);
		}
		return listings;
	}

	private countForeign(listings: TopologyListings, owners: ReadonlyMap<string, MigOwnerEntry>): number {
		let foreign = 0;
		for (const [serverId, conns] of listings) {
			for (const conn of conns ?? []) {
				const owner = owners.get(conn);
				if (owner !== undefined && owner.owner !== serverId) foreign += 1;
			}
		}
		if (foreign > 0) voiceOpsSweepClosedTotal.inc('kind="foreign_held"', foreign);
		return foreign;
	}

	private async reverseCheck(
		room: string,
		held: ((conn: string) => boolean) | null,
		previous: SweepSightings,
		next: SweepSightings,
		alreadyCleared: number,
	): Promise<number> {
		const context = parseRoomName(room);
		if (context === null) return 0;
		const guildId = isDMRoom(context) ? undefined : context.guildId;
		const {voiceStates} = await this.deps.gateway.getVoiceStatesForChannel({guildId, channelId: context.channelId});
		if (held === null) {
			for (const state of voiceStates) {
				const key = `${room}\u0000${state.connectionId}`;
				const seen = previous.gateway[key];
				if (seen !== undefined) next.gateway[key] = seen;
			}
			return 0;
		}
		const unheld = voiceStates.filter((state) => !held(state.connectionId));
		return this.clearUnheld(room, guildId, context.channelId, unheld, previous, next, alreadyCleared);
	}

	private async clearUnheld(
		room: string,
		guildId: GuildID | undefined,
		channelId: Parameters<typeof voiceRoomName>[1],
		unheld: ReadonlyArray<GatewayState>,
		previous: SweepSightings,
		next: SweepSightings,
		alreadyCleared: number,
	): Promise<number> {
		let cleared = 0;
		for (const state of unheld) {
			const key = `${room}\u0000${state.connectionId}`;
			const firstSeen = previous.gateway[key] ?? this.deps.now();
			if (this.deps.now() - firstSeen < VOICE_OPS_SWEEP_GATEWAY_MS || alreadyCleared + cleared >= REMOVALS_PER_SWEEP) {
				next.gateway[key] = firstSeen;
				continue;
			}
			await this.deps.gateway.disconnectVoiceUserIfInChannel({
				guildId,
				channelId,
				userId: createUserID(BigInt(state.userId)),
				connectionId: state.connectionId,
			});
			voiceOpsSweepClosedTotal.inc('kind="gateway_state"');
			cleared += 1;
		}
		return cleared;
	}
}

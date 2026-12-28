// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import type {FluxerVoiceAffinity, FluxerVoiceAffinityTarget} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import type {FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import type {IVoiceRoomStore} from '@app/api/infrastructure/IVoiceRoomStore';
import {voiceRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {calculateDistance} from '@app/api/utils/GeoUtils';
import {compareText} from '@app/api/utils/StringComparison';
import {countFluxerVoiceRoomNearCeiling, type FluxerVoiceRoomCeiling} from '@app/api/voice/FluxerVoiceMetrics';
import type {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import {voiceOpsNodeView} from '@app/api/voice/ops/VoiceOpsDirectory';
import {VOICE_OPS_NO_FOLLOW} from '@app/api/voice/ops/VoiceOpsFollow';
import {
	VOICE_OPS_UNMANAGED_NODE,
	type VoiceOpsNodeRefLike,
	type VoiceOpsPlacementHooks,
} from '@app/api/voice/ops/VoiceOpsHooks';
import {voiceOpsPlacementDecisionsTotal} from '@app/api/voice/ops/VoiceOpsMetrics';
import {
	defaultVoiceOpsWeights,
	rankVoiceNodesForNewRoom,
	type VoiceOpsNodeView,
	voiceOpsMatchesPin,
	voiceOpsUtilisationAfter,
} from '@app/api/voice/ops/VoiceOpsScoring';
import type {VoiceAccessContext, VoiceAvailabilityService} from '@app/api/voice/VoiceAvailabilityService';
import type {VoiceRegionAvailability, VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {findClosestPseudoRegionServers, selectVoiceRegionId} from '@app/api/voice/VoiceRegionSelection';
import type {FluxerVoiceMediaTransport} from '@app/api/voice/VoiceServerEndpoints';
import {
	VOICE_MIGRATE_LINK_PROTO_MAJOR,
	VOICE_OPS_SESSIONS_CEILING_PERCENT,
} from '@fluxer/constants/src/VoiceOpsConstants';

export interface FluxerVoicePlacementRequest {
	guildId?: GuildID;
	channelId: ChannelID;
	regionPreference: string | null;
	context: VoiceAccessContext;
	latitude?: string;
	longitude?: string;
	connectionId?: string;
	rejoin?: boolean;
	roomConnections?: number;
	meshRoom?: () => Promise<boolean>;
}

export interface FluxerVoicePlacementResult {
	server: VoiceServerRecord;
	regionId: string;
	nodeFull: boolean;
	roomHardMax: number | null;
	mediaTransport: FluxerVoiceMediaTransport | null;
}

export interface FluxerVoicePlan {
	available(): Promise<boolean>;
	roomHardMax(): Promise<number | null>;
	daveMembersCeiling(): Promise<number | null>;
	place(): Promise<FluxerVoicePlacementResult | null>;
}

type PlacementAvailability = Pick<
	VoiceAvailabilityService,
	| 'getFluxerVoiceRegions'
	| 'getAccessibleFluxerVoiceServersForRegion'
	| 'isServerDown'
	| 'confirmServerUp'
	| 'getServerConnectionCount'
	| 'listUpFluxerVoiceServers'
>;

type PlacementRoomStore = Pick<IVoiceRoomStore, 'fluxerVoice' | 'deleteRoomServer'>;

type PlacementNodeLoad = Pick<
	FluxerVoiceNodeLoad,
	| 'isAtSoftLimit'
	| 'isSessionsFull'
	| 'roomConnectionsHardMax'
	| 'roomConnectionsSoftMax'
	| 'daveMembersCeiling'
	| 'mediaTransport'
	| 'linkPins'
	| 'migrate'
	| 'capabilityList'
	| 'adjustedReport'
	| 'sessionsBudget'
	| 'reserve'
	| 'pendingSessions'
	| 'sample'
>;

export type FluxerVoiceRoomClassResolver = (request: FluxerVoicePlacementRequest) => Promise<number>;

const PRIORITY_ROOM_CLASS_MIN = 3;
const NEAR_CEILING_PERCENT = VOICE_OPS_SESSIONS_CEILING_PERCENT;
const PLACEMENTS_PER_RESAMPLE = 4;
const RELOCATE_LOOKUP_DEADLINE_MS = 500;

type PlacementRooms = Pick<FluxerVoiceService, 'listParticipants' | 'ping'>;

interface PlacementView {
	regions: Array<VoiceRegionAvailability>;
	servers: Array<VoiceServerRecord>;
}

interface PlacementTarget {
	server: VoiceServerRecord;
	kept: boolean;
	priority: boolean;
	view: PlacementView;
}

type PlacementSource = 'owner' | 'affinity' | 'relocated' | 'survivor' | 'scored';

interface ResolvedPlan {
	target: PlacementTarget | null;
	stored: FluxerVoiceAffinity | null;
	source: PlacementSource;
	members: Array<VoiceServerRecord>;
}

type ResolvedTarget = Omit<ResolvedPlan, 'members'>;

interface PlacementCandidate {
	server: VoiceServerRecord;
	node: VoiceOpsNodeView;
}

interface RoomHost {
	server: VoiceServerRecord;
	participants: number;
}

interface RoomHosts {
	hosts: Array<RoomHost>;
	complete: boolean;
}

type Relocation = {kind: 'claimed'; affinity: FluxerVoiceAffinity | null} | {kind: 'absent'} | {kind: 'unknown'};

function sameServer(
	left: Pick<VoiceServerRecord, 'regionId' | 'serverId'>,
	right: Pick<VoiceServerRecord, 'regionId' | 'serverId'>,
): boolean {
	return left.regionId === right.regionId && left.serverId === right.serverId;
}

function selectionKey(guildId: GuildID | undefined, channelId: ChannelID): string {
	return `${guildId?.toString() ?? 'dm'}:${channelId.toString()}`;
}

function placementOutcome(target: PlacementTarget | null, placed: FluxerVoicePlacementResult | null): string {
	if (target === null) return 'unavailable';
	if (placed === null) return 'claim_lost';
	return target.kept ? 'kept' : 'placed';
}

function affinityTarget(server: VoiceServerRecord): FluxerVoiceAffinityTarget {
	return {regionId: server.regionId, serverId: server.serverId, endpoint: server.endpoint};
}

export class FluxerVoicePlacement {
	private readonly relocations = new Map<string, Promise<Relocation>>();

	constructor(
		private readonly availability: PlacementAvailability,
		private readonly nodeLoad: PlacementNodeLoad,
		private readonly roomStore: PlacementRoomStore,
		private readonly rooms: PlacementRooms,
		private readonly roomClass: FluxerVoiceRoomClassResolver | null = null,
		private readonly ops: VoiceOpsPlacementHooks | null = null,
	) {}

	plan(request: FluxerVoicePlacementRequest, roomRunning: boolean): FluxerVoicePlan {
		let resolved: Promise<ResolvedPlan> | undefined;
		const resolve = (): Promise<ResolvedPlan> => {
			resolved ??= this.resolve(request, roomRunning);
			return resolved;
		};
		return {
			available: async () => (await resolve()).target !== null,
			roomHardMax: async () => this.roomHardMax(await resolve()),
			daveMembersCeiling: async () => this.daveMembersCeiling(await resolve()),
			place: async () => {
				const {target, stored, source} = await resolve();
				const placed = await this.place(request, target, stored);
				voiceOpsPlacementDecisionsTotal.inc(`source="${source}",outcome="${placementOutcome(target, placed)}"`);
				return placed;
			},
		};
	}

	private async resolve(request: FluxerVoicePlacementRequest, roomRunning: boolean): Promise<ResolvedPlan> {
		return this.withSpan(request, await this.resolveTarget(request, roomRunning));
	}

	private async withSpan(request: FluxerVoicePlacementRequest, resolved: ResolvedTarget): Promise<ResolvedPlan> {
		const {target, stored, source} = resolved;
		if (target === null) return {...resolved, members: []};
		const home = (stored === null ? null : this.affinityServer(stored, target.view)) ?? target.server;
		if (this.ops === null || !this.spanCapable(home, target.view) || (await request.meshRoom?.()) === true) {
			this.countNearCeiling(request, home, [home], false);
			return {...resolved, members: [home]};
		}
		const room = voiceRoomName(request.guildId, request.channelId);
		const satellites = (await this.ops.satellites(room))
			.map((satellite) => this.affinityServer(satellite, target.view))
			.filter((server): server is VoiceServerRecord => server !== null && !sameServer(server, home));
		const members = [home, ...satellites];
		const spills = source !== 'owner' && source !== 'survivor' && target.kept && sameServer(target.server, home);
		const ceiling = this.countNearCeiling(request, home, members, spills);
		if (!spills || ceiling === null) return {...resolved, members};
		const candidates = this.spanCandidates(target.view, home);
		if (candidates.length === 0) {
			countFluxerVoiceRoomNearCeiling(ceiling, 'home');
			return {...resolved, members};
		}
		const picked = await this.ops.spill({
			room,
			userId: request.context.requestingUserId.toString(),
			home: {regionId: home.regionId, serverId: home.serverId},
			candidates: candidates.map((server) => ({regionId: server.regionId, serverId: server.serverId})),
		});
		const satellite = picked === null ? undefined : candidates.find((server) => sameServer(server, picked));
		countFluxerVoiceRoomNearCeiling(ceiling, satellite === undefined ? 'home' : 'spilled');
		if (satellite === undefined) return {...resolved, members};
		return {
			...resolved,
			target: {server: satellite, kept: true, priority: false, view: target.view},
			members: members.some((member) => sameServer(member, satellite)) ? members : [...members, satellite],
		};
	}

	private countNearCeiling(
		request: FluxerVoicePlacementRequest,
		home: VoiceServerRecord,
		members: ReadonlyArray<VoiceServerRecord>,
		spills: boolean,
	): Exclude<FluxerVoiceRoomCeiling, 'dave_ceiling'> | null {
		if (request.roomConnections === undefined) return null;
		const joined = request.roomConnections + 1;
		const dave = this.daveCeilingOf(members);
		if (dave !== null && joined * 100 > dave * NEAR_CEILING_PERCENT)
			countFluxerVoiceRoomNearCeiling('dave_ceiling', 'home');
		const ceiling = this.homeCeiling(home, joined);
		if (ceiling !== null && !spills) countFluxerVoiceRoomNearCeiling(ceiling, 'home');
		return ceiling;
	}

	private homeCeiling(home: VoiceServerRecord, joined: number): Exclude<FluxerVoiceRoomCeiling, 'dave_ceiling'> | null {
		const softMax = this.nodeLoad.roomConnectionsSoftMax(home);
		if (softMax !== null && joined > softMax) return 'room_hard_max';
		return this.nodeLoad.isAtSoftLimit(home) ? 'node_budget' : null;
	}

	private spanCapable(server: VoiceServerRecord, view: PlacementView): boolean {
		const node = this.nodeView(server, view);
		return node.migrateCapable && node.linkMajor === VOICE_MIGRATE_LINK_PROTO_MAJOR && node.linkReady;
	}

	private spanCandidates(view: PlacementView, home: VoiceServerRecord): Array<VoiceServerRecord> {
		return this.candidates(view)
			.filter(
				({server, node}) =>
					server.regionId === home.regionId &&
					!sameServer(server, home) &&
					node.migrateCapable &&
					node.linkMajor === VOICE_MIGRATE_LINK_PROTO_MAJOR &&
					node.linkReady,
			)
			.map(({server, node}) => ({server, utilisation: voiceOpsUtilisationAfter(node, null, undefined)}))
			.sort(
				(left, right) =>
					(left.utilisation ?? Number.POSITIVE_INFINITY) - (right.utilisation ?? Number.POSITIVE_INFINITY) ||
					compareText(left.server.serverId, right.server.serverId),
			)
			.map(({server}) => server);
	}

	private roomHardMax({target, members}: ResolvedPlan): number | null {
		if (target === null || members.length === 0) return null;
		const [home, ...satellites] = members;
		const homeMax = this.nodeLoad.roomConnectionsHardMax(home!);
		if (homeMax === null) return null;
		return satellites.reduce((sum, satellite) => sum + (this.nodeLoad.roomConnectionsHardMax(satellite) ?? 0), homeMax);
	}

	private daveMembersCeiling({target, members}: ResolvedPlan): number | null {
		return target === null ? null : this.daveCeilingOf(members);
	}

	private daveCeilingOf(members: ReadonlyArray<VoiceServerRecord>): number | null {
		const known = members
			.map((member) => this.nodeLoad.daveMembersCeiling(member))
			.filter((ceiling): ceiling is number => ceiling !== null);
		return known.length === 0 ? null : Math.min(...known);
	}

	private async resolveTarget(request: FluxerVoicePlacementRequest, roomRunning: boolean): Promise<ResolvedTarget> {
		const {guildId, channelId} = request;
		const roomName = voiceRoomName(guildId, channelId);
		await this.ops?.prepare();
		const found = await this.roomStore.fluxerVoice.get(guildId, channelId);
		const stored = found !== null && !roomRunning && (await this.releaseEnded(request, roomName, found)) ? null : found;
		if (stored === null && roomRunning) {
			const relocated = await this.relocate(request, roomName);
			if (relocated.kind !== 'claimed') await this.ops?.staleRoom(roomName);
			if (relocated.kind === 'claimed') {
				return {
					target: relocated.affinity === null ? null : await this.target(request, relocated.affinity),
					stored: relocated.affinity,
					source: 'relocated',
				};
			}
			if (relocated.kind === 'unknown') {
				const survivor = await this.survivorTarget(request, roomName);
				return {target: survivor, stored: null, source: survivor === null ? 'relocated' : 'survivor'};
			}
			const priority = await this.isPriorityRoom(request);
			return {target: await this.target(request, null, priority), stored: null, source: 'scored'};
		}
		const live =
			stored !== null && (roomRunning || (await this.roomStore.fluxerVoice.wasMinted(roomName, stored.serverId)));
		const affinity = live ? stored : null;
		if (affinity !== null && confirmsAffinity(request)) {
			await this.confirmAffinityUp(request, affinity);
		}
		const owner = affinity === null ? null : await this.ownerTarget(request, roomName, affinity);
		if (owner !== null) return {target: owner, stored, source: 'owner'};
		const kept = affinity !== null && this.affinityServer(affinity, this.view(request.context)) !== null;
		if (affinity !== null && !kept) {
			const survivor = await this.survivorTarget(request, roomName);
			if (survivor !== null) return {target: survivor, stored, source: 'survivor'};
		}
		const priority = !kept && (await this.isPriorityRoom(request));
		return {target: await this.target(request, affinity, priority), stored, source: kept ? 'affinity' : 'scored'};
	}

	private async releaseEnded(
		request: FluxerVoicePlacementRequest,
		roomName: string,
		affinity: FluxerVoiceAffinity,
	): Promise<boolean> {
		const store = this.roomStore.fluxerVoice;
		if (!(await store.wasMinted(roomName, affinity.serverId))) return false;
		if (await store.isConnecting(roomName, affinity.serverId)) return false;
		const server = this.affinityServer(affinity, this.view(request.context));
		if (server === null || (await this.participantsOn(server, roomName)) !== 0) return false;
		await store.release(request.guildId, request.channelId, affinity);
		return true;
	}

	private async confirmAffinityUp(request: FluxerVoicePlacementRequest, affinity: FluxerVoiceAffinity): Promise<void> {
		const server = this.affinityServer(affinity, this.view(request.context));
		if (server !== null) await this.availability.confirmServerUp(server);
	}

	private async ownerTarget(
		request: FluxerVoicePlacementRequest,
		roomName: string,
		affinity: FluxerVoiceAffinity,
	): Promise<PlacementTarget | null> {
		if (this.ops === null) return null;
		const owner = await this.ops.ownerFor(
			roomName,
			request.context.requestingUserId.toString(),
			request.connectionId ?? null,
		);
		if (owner === null || sameServer(owner, affinityRecord(affinity))) return null;
		const view = this.view(request.context);
		const server = this.affinityServer(owner, view);
		return server === null ? null : {server, kept: true, priority: false, view};
	}

	private async survivorTarget(
		request: FluxerVoicePlacementRequest,
		roomName: string,
	): Promise<PlacementTarget | null> {
		if (this.ops === null) return null;
		const view = this.view(request.context);
		for (const survivor of await this.ops.survivors(roomName)) {
			const server = this.affinityServer(survivor, view);
			if (server !== null) return {server, kept: true, priority: false, view};
		}
		return null;
	}

	private async isPriorityRoom(request: FluxerVoicePlacementRequest): Promise<boolean> {
		if (this.roomClass === null) return false;
		try {
			return (await this.roomClass(request)) >= PRIORITY_ROOM_CLASS_MIN;
		} catch {
			return false;
		}
	}

	private relocate(request: FluxerVoicePlacementRequest, roomName: string): Promise<Relocation> {
		const pending = this.relocations.get(roomName);
		if (pending !== undefined) return pending;
		const started = this.relocateOnce(request, roomName).finally(() => {
			if (this.relocations.get(roomName) === started) this.relocations.delete(roomName);
		});
		this.relocations.set(roomName, started);
		return started;
	}

	private async relocateOnce(request: FluxerVoicePlacementRequest, roomName: string): Promise<Relocation> {
		const home = await this.ops?.home(roomName);
		if (home != null) {
			const server = this.availability.listUpFluxerVoiceServers().find((candidate) => sameServer(home, candidate));
			if (server === undefined) return {kind: 'unknown'};
			return this.claimOn(request, server);
		}
		const {hosts, complete} = await this.hostsOf(roomName);
		const host = hosts[0];
		if (host !== undefined) return this.claimOn(request, host.server);
		return complete ? {kind: 'absent'} : {kind: 'unknown'};
	}

	private async claimOn(request: FluxerVoicePlacementRequest, server: VoiceServerRecord): Promise<Relocation> {
		const affinity = await this.roomStore.fluxerVoice.claim(request.guildId, request.channelId, affinityTarget(server));
		return {kind: 'claimed', affinity};
	}

	private async hostsOf(roomName: string): Promise<RoomHosts> {
		const reported: Array<RoomHost> = [];
		const servers = this.availability.listUpFluxerVoiceServers();
		let answered = 0;
		const lookups = Promise.all(
			servers.map(async (server) => {
				const participants = await this.participantsOn(server, roomName);
				if (participants === null) return;
				answered += 1;
				if (participants > 0) reported.push({server, participants});
			}),
		);
		let timer: ReturnType<typeof setTimeout> | undefined;
		const deadline = new Promise<void>((resolve) => {
			timer = setTimeout(resolve, RELOCATE_LOOKUP_DEADLINE_MS);
		});
		try {
			await Promise.race([lookups, deadline]);
		} finally {
			clearTimeout(timer);
		}
		const hosts = [...reported].sort(
			(left, right) =>
				right.participants - left.participants || compareText(left.server.serverId, right.server.serverId),
		);
		return {hosts, complete: answered === servers.length};
	}

	private async participantsOn(server: VoiceServerRecord, roomName: string): Promise<number | null> {
		try {
			const listed = await this.rooms.listParticipants(
				{regionId: server.regionId, serverId: server.serverId, roomName},
				{timeoutMs: RELOCATE_LOOKUP_DEADLINE_MS, retry: false},
			);
			return listed.status === 'ok' ? listed.participants.length : null;
		} catch {
			return null;
		}
	}

	private async target(
		request: FluxerVoicePlacementRequest,
		affinity: FluxerVoiceAffinity | null,
		priority = false,
	): Promise<PlacementTarget | null> {
		const view = this.view(request.context);
		if (affinity !== null) {
			const kept = this.affinityServer(affinity, view);
			if (kept) return {server: kept, kept: true, priority: false, view};
			if (this.availability.listUpFluxerVoiceServers().some((server) => sameServer(affinity, server))) return null;
		}
		const chosen = await this.choose(request, view, priority);
		return chosen ? {server: chosen, kept: false, priority, view} : null;
	}

	private async place(
		request: FluxerVoicePlacementRequest,
		target: PlacementTarget | null,
		stored: FluxerVoiceAffinity | null,
	): Promise<FluxerVoicePlacementResult | null> {
		if (target === null) return null;
		if (target.kept) return this.admit(target.server, false);
		const {guildId, channelId} = request;
		if (stored !== null) await this.roomStore.fluxerVoice.release(guildId, channelId, stored);
		const winner = await this.roomStore.fluxerVoice.claim(guildId, channelId, affinityTarget(target.server));
		const placed = winner ? this.affinityServer(winner, target.view) : null;
		if (!placed) return null;
		await this.roomStore.deleteRoomServer(guildId, channelId);
		return this.admit(placed, target.priority && sameServer(placed, target.server));
	}

	private admit(server: VoiceServerRecord, priority: boolean): FluxerVoicePlacementResult {
		const result = this.result(server);
		if (result.nodeFull) {
			void this.nodeLoad.sample(this.rooms, server);
			return result;
		}
		const placements = this.nodeLoad.reserve(server, priority);
		if (placements % PLACEMENTS_PER_RESAMPLE === 0) void this.nodeLoad.sample(this.rooms, server);
		return result;
	}

	private view(context: VoiceAccessContext): PlacementView {
		const regions = this.availability.getFluxerVoiceRegions(context);
		const servers = regions
			.filter((region) => region.isAccessible)
			.flatMap((region) => this.availability.getAccessibleFluxerVoiceServersForRegion(region.id, context));
		return {regions, servers};
	}

	private affinityServer(
		affinity: Pick<VoiceServerRecord, 'regionId' | 'serverId'>,
		view: PlacementView,
	): VoiceServerRecord | null {
		const server = view.servers.find((candidate) => sameServer(affinity, candidate));
		if (server === undefined || this.availability.isServerDown(server)) return null;
		return this.ops === null || this.ops.keepsRooms(server.serverId) ? server : null;
	}

	private candidates(view: PlacementView): Array<PlacementCandidate> {
		return view.servers
			.filter(
				(server) =>
					!server.draining &&
					(this.ops === null || this.ops.eligible(server.serverId)) &&
					!this.availability.isServerDown(server),
			)
			.map((server) => ({server, node: this.nodeView(server, view)}))
			.filter(({node}) => !node.softLimited);
	}

	private async choose(
		request: FluxerVoicePlacementRequest,
		view: PlacementView,
		priority: boolean,
	): Promise<VoiceServerRecord | null> {
		const key = selectionKey(request.guildId, request.channelId);
		const room = voiceRoomName(request.guildId, request.channelId);
		const pins = this.ops?.pins(room) ?? {require: [], prefer: []};
		const follow =
			this.ops === null
				? VOICE_OPS_NO_FOLLOW
				: await this.ops.follow(room, request.context.requestingUserId.toString());
		const candidates = this.candidates(view);
		const required = candidates.filter(({node}) => pins.require.every((pin) => voiceOpsMatchesPin(node, pin)));
		if (required.length === 0) return null;
		const avoided = new Set(follow.avoid);
		const followed = required.filter(({server}) => !avoided.has(server.serverId));
		const pool = followed.length > 0 ? followed : required;
		const regional = this.regionalCandidates(
			request,
			view,
			pool.map(({server}) => server),
			key,
		);
		if (regional.length === 0) return null;
		const steered = this.ops === null ? regional : this.ops.steer(regional, key);
		const nodes = pool.filter(({server}) => steered.some((kept) => sameServer(kept, server))).map(({node}) => node);
		const ranked = rankVoiceNodesForNewRoom(nodes, {
			room,
			guildId: request.guildId?.toString() ?? null,
			maxClass: priority ? PRIORITY_ROOM_CLASS_MIN : 0,
			regionId: null,
			allowCrossRegion: true,
			requirePins: pins.require,
			preferPins: [...pins.prefer, ...follow.targets],
			avoidNodes: [],
			weights: this.ops?.weights() ?? defaultVoiceOpsWeights(),
			selectionKey: key,
		});
		const best = ranked[0];
		if (best === undefined || !best.eligible) return null;
		return steered.find((server) => sameServer(server, best)) ?? null;
	}

	private nodeView(server: VoiceServerRecord, view: PlacementView): VoiceOpsNodeView {
		const count = this.availability.getServerConnectionCount(server);
		const state = this.ops?.nodeState(server.serverId) ?? VOICE_OPS_UNMANAGED_NODE;
		const node = voiceOpsNodeView(server, this.nodeLoad, {
			down: this.availability.isServerDown(server),
			state: {adminState: state.adminState, labels: [...state.labels]},
			region: view.regions.find((region) => region.id === server.regionId) ?? null,
			qos: null,
			canary: false,
			importing: false,
			recentMovesIn: state.recentMovesIn,
			connections: count,
		});
		if (voiceOpsUtilisationAfter(node, null, undefined) !== null) return node;
		const fleetBudget = this.fleetSessionsBudget(view);
		if (node.sessions !== null) return {...node, sessionsMax: node.sessionsMax ?? fleetBudget};
		const sessionsMax = node.sessionsMax ?? fleetBudget;
		if (count === null || sessionsMax === null) return node;
		return {...node, sessions: count + this.nodeLoad.pendingSessions(server), sessionsMax};
	}

	private fleetSessionsBudget(view: PlacementView): number | null {
		const known = view.servers
			.map((server) => this.nodeLoad.sessionsBudget(server))
			.filter((budget): budget is number => budget !== null);
		return known.length === 0 ? null : Math.round(known.reduce((sum, budget) => sum + budget, 0) / known.length);
	}

	private regionalCandidates(
		request: FluxerVoicePlacementRequest,
		view: PlacementView,
		candidates: Array<VoiceServerRecord>,
		key: string,
	): Array<VoiceServerRecord> {
		if (candidates.length === 0) return [];
		const candidateRegions = view.regions.filter((region) =>
			candidates.some((server) => server.regionId === region.id),
		);
		const preferred = view.regions.find((region) => region.id === request.regionPreference);
		if (preferred) {
			const target = candidateRegions.some((region) => region.id === preferred.id)
				? preferred.id
				: nearestRegionId(preferred, candidateRegions);
			return candidates.filter((server) => server.regionId === target);
		}
		const closest = findClosestPseudoRegionServers({
			accessibleServers: candidates,
			latitude: request.latitude,
			longitude: request.longitude,
		});
		if (closest.length > 0) return closest;
		const regionId = selectVoiceRegionId({
			preferredRegionId: candidateRegions.find((region) => region.isDefault)?.id ?? null,
			mode: 'automatic',
			accessibleRegions: candidateRegions,
			latitude: request.latitude,
			longitude: request.longitude,
			selectionKey: key,
		});
		return candidates.filter((server) => server.regionId === regionId);
	}

	private result(server: VoiceServerRecord): FluxerVoicePlacementResult {
		return {
			server,
			regionId: server.regionId,
			nodeFull: this.nodeLoad.isSessionsFull(server),
			roomHardMax: this.nodeLoad.roomConnectionsHardMax(server),
			mediaTransport: this.nodeLoad.mediaTransport(server),
		};
	}
}

function confirmsAffinity(request: FluxerVoicePlacementRequest): boolean {
	return request.rejoin === true || Boolean(request.connectionId);
}

function affinityRecord(affinity: FluxerVoiceAffinity): VoiceOpsNodeRefLike {
	return {regionId: affinity.regionId, serverId: affinity.serverId};
}

function nearestRegionId(origin: VoiceRegionAvailability, regions: Array<VoiceRegionAvailability>): string | null {
	const ranked = regions
		.map((region) => ({
			id: region.id,
			distance: calculateDistance(origin.latitude, origin.longitude, region.latitude, region.longitude),
		}))
		.sort((left, right) => left.distance - right.distance || compareText(left.id, right.id));
	return ranked[0]?.id ?? null;
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID, createGuildID, type GuildID} from '@app/api/BrandedTypes';
import type {GatewayVoiceStateEntry, IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ILiveKitService} from '@app/api/infrastructure/ILiveKitService';
import {REXCTL_TEST_ROOM_PREFIX} from '@app/api/infrastructure/LiveKitWebhookService';
import {
	isDMRoom,
	isStageRelayMetadata,
	parseParticipantMetadataWithRaw,
	parseRoomName,
} from '@app/api/infrastructure/VoiceRoomContext';
import type {StageRoomAssigner} from '@app/api/stage/StageRoomAssigner';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {participantTokenNonce} from '@app/api/voice/FluxerVoiceRemovalOutbox';
import {type VoiceParticipantBackend, voiceParticipantMetricLabels} from '@app/api/voice/VoiceParticipantEventService';
import {
	voiceParticipantSweepCandidatesTotal,
	voiceParticipantsDisconnectedTotal,
} from '@app/api/voice/VoiceParticipantMetrics';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import type {LoggerInterface} from '@fluxer/logger/src/LoggerInterface';
import {ms} from 'itty-time';

const VOICE_PARTICIPANT_SETTLE_MS = ms('2 minutes');
const MAX_VOICE_PARTICIPANT_REMOVALS_PER_SWEEP = 25;
const SERVER_CONCURRENCY = 2;
const ROOM_CONCURRENCY = 8;
const IDENTITY_PATTERN = /^user_(\d+)_(.+)$/;
const STAGE_ASSIGNMENT_SETTLE_MS = ms('30 seconds');

interface VoiceParticipantSighting {
	joinedAt: number;
	firstSeenAt: number;
}

export type VoiceParticipantSightings = Record<string, VoiceParticipantSighting>;

export interface VoiceParticipantSweepDeps {
	liveKitService: Pick<
		ILiveKitService,
		'listServers' | 'listLiveKitServers' | 'listRooms' | 'listParticipants' | 'getParticipant' | 'removeParticipant'
	>;
	gatewayService: Pick<IGatewayService, 'getVoiceStatesForChannel'>;
	stageRooms?: Pick<StageRoomAssigner, 'listChannelsWithRooms' | 'reconcile'> | null;
	logger: LoggerInterface;
	now: () => number;
	dryRun: boolean;
}

interface ChannelVoiceStates {
	fetchedAt: number;
	voiceStates: Array<GatewayVoiceStateEntry> | null;
}

type ChannelStatesCache = Map<string, Promise<ChannelVoiceStates>>;

interface VoiceParticipantSweepResult {
	sightings: VoiceParticipantSightings;
	rooms: number;
	skippedRooms: number;
	candidates: number;
	removed: number;
	deferred: number;
	stageReleased: number;
}

type RoomContext = NonNullable<ReturnType<typeof parseRoomName>>;

interface SweepServer {
	regionId: string;
	serverId: string;
	backend: VoiceParticipantBackend;
}

interface SweepRoom extends SweepServer {
	roomName: string;
	context: RoomContext;
}

interface DueParticipant {
	key: string;
	room: SweepRoom;
	identity: string;
	gatewayKey: string | null;
	joinedAt: number;
	firstSeenAt: number;
}

export async function sweepVoiceParticipants(
	deps: VoiceParticipantSweepDeps,
	previous: VoiceParticipantSightings,
): Promise<VoiceParticipantSweepResult> {
	const rooms = await listSweepRooms(deps);
	const sightings: VoiceParticipantSightings = {};
	const due: Array<DueParticipant> = [];
	const states: ChannelStatesCache = new Map();
	let skippedRooms = 0;
	await mapWithConcurrency(rooms, ROOM_CONCURRENCY, async (room) => {
		const checked = await checkRoom(deps, room, previous, sightings, due, states);
		if (!checked) skippedRooms += 1;
	});
	const stageReleased = await reconcileStageRooms(deps, states);
	const candidates = Object.keys(sightings).length;
	voiceParticipantSweepCandidatesTotal.inc('', candidates);
	due.sort((a, b) => a.firstSeenAt - b.firstSeenAt);
	const removable = due.slice(0, MAX_VOICE_PARTICIPANT_REMOVALS_PER_SWEEP);
	let removed = 0;
	const fresh: ChannelStatesCache = new Map();
	for (const participant of removable) {
		const outcome = await removeIfStillMissing(deps, participant, fresh);
		if (outcome !== 'unknown') {
			delete sightings[participant.key];
		}
		if (outcome === 'removed') {
			removed += 1;
		}
	}
	return {
		sightings,
		rooms: rooms.length,
		skippedRooms,
		candidates,
		removed,
		deferred: due.length - removable.length,
		stageReleased,
	};
}

async function reconcileStageRooms(deps: VoiceParticipantSweepDeps, states: ChannelStatesCache): Promise<number> {
	const stageRooms = deps.stageRooms;
	if (!stageRooms) return 0;
	let channels: Array<{guildId: string; channelId: string}>;
	try {
		channels = await stageRooms.listChannelsWithRooms();
	} catch (error) {
		deps.logger.warn({error}, 'Voice participant sweep could not list stage rooms');
		return 0;
	}
	let released = 0;
	await mapWithConcurrency(channels, ROOM_CONCURRENCY, async (found) => {
		const guildId = createGuildID(BigInt(found.guildId));
		const channelId = createChannelID(BigInt(found.channelId));
		const current = await channelStates(deps, states, guildId, channelId);
		if (current.voiceStates === null) return;
		try {
			const outcome = await stageRooms.reconcile({
				guildId,
				channelId,
				known: new Set(current.voiceStates.map((voiceState) => voiceState.connectionId)),
				assignedBefore: current.fetchedAt - STAGE_ASSIGNMENT_SETTLE_MS,
			});
			released += outcome.released;
		} catch (error) {
			deps.logger.warn({error, channelId: found.channelId}, 'Voice participant sweep could not reconcile stage rooms');
		}
	});
	if (released > 0) {
		deps.logger.info({released}, 'Voice participant sweep freed stage room places nobody holds');
	}
	return released;
}

function channelStates(
	deps: VoiceParticipantSweepDeps,
	cache: ChannelStatesCache,
	guildId: GuildID | undefined,
	channelId: RoomContext['channelId'],
): Promise<ChannelVoiceStates> {
	const key = `${guildId ?? 'dm'}:${channelId}`;
	const cached = cache.get(key);
	if (cached) return cached;
	const fetchedAt = deps.now();
	const pending = deps.gatewayService.getVoiceStatesForChannel({guildId, channelId}).then(
		({voiceStates}) => ({fetchedAt, voiceStates}),
		(error: unknown) => {
			if (error instanceof UnknownGuildError || error instanceof UnknownChannelError) {
				return {fetchedAt, voiceStates: []};
			}
			deps.logger.warn(
				{error, channelId: channelId.toString()},
				'Voice participant sweep could not read gateway voice states',
			);
			return {fetchedAt, voiceStates: null};
		},
	);
	cache.set(key, pending);
	return pending;
}

async function listSweepRooms(deps: VoiceParticipantSweepDeps): Promise<Array<SweepRoom>> {
	const perServer = await mapWithConcurrency(listSweepServers(deps), SERVER_CONCURRENCY, async (server) => {
		const {regionId, serverId} = server;
		const result = await deps.liveKitService.listRooms({regionId, serverId});
		if (result.status === 'error') {
			deps.logger.warn(
				{regionId, serverId, errorCode: result.errorCode},
				'Voice participant sweep could not list rooms',
			);
			return [];
		}
		const rooms: Array<SweepRoom> = [];
		for (const room of result.rooms) {
			const context = parseRoomName(room.name);
			if (room.numParticipants === 0 || room.name.startsWith(REXCTL_TEST_ROOM_PREFIX) || context === null) {
				continue;
			}
			rooms.push({...server, roomName: room.name, context});
		}
		return rooms;
	});
	return perServer.flat();
}

function listSweepServers(deps: VoiceParticipantSweepDeps): Array<SweepServer> {
	const liveKit = new Set(deps.liveKitService.listLiveKitServers().map(serverKey));
	return deps.liveKitService.listServers().map((server) => ({
		regionId: server.regionId,
		serverId: server.serverId,
		backend: liveKit.has(serverKey(server)) ? 'livekit' : 'fluxer_voice',
	}));
}

function serverKey(server: {regionId: string; serverId: string}): string {
	return `${server.regionId}|${server.serverId}`;
}

async function checkRoom(
	deps: VoiceParticipantSweepDeps,
	room: SweepRoom,
	previous: VoiceParticipantSightings,
	sightings: VoiceParticipantSightings,
	due: Array<DueParticipant>,
	states: ChannelStatesCache,
): Promise<boolean> {
	const listed = await deps.liveKitService.listParticipants({
		guildId: isDMRoom(room.context) ? undefined : room.context.guildId,
		channelId: room.context.channelId,
		regionId: room.regionId,
		serverId: room.serverId,
		roomName: room.roomName,
	});
	if (listed.status === 'error' || listed.participants.length === 0) {
		return listed.status === 'ok';
	}
	const known = await gatewayParticipantKeys(deps, room, states);
	if (known === null) {
		return false;
	}
	const now = deps.now();
	for (const participant of listed.participants) {
		if (isStageRelayMetadata(participant.metadata)) {
			continue;
		}
		const gatewayKey = participantGatewayKey(room, participant.identity, participant.metadata);
		if (gatewayKey !== null && known.has(gatewayKey)) {
			continue;
		}
		const key = `${room.regionId}|${room.serverId}|${room.roomName}|${participant.identity}`;
		const seen = previous[key];
		const sighting =
			seen !== undefined && seen.joinedAt === participant.joinedAt
				? seen
				: {joinedAt: participant.joinedAt, firstSeenAt: now};
		sightings[key] = sighting;
		if (now - sighting.firstSeenAt >= VOICE_PARTICIPANT_SETTLE_MS) {
			due.push({key, room, identity: participant.identity, gatewayKey, ...sighting});
		}
	}
	return true;
}

async function gatewayParticipantKeys(
	deps: VoiceParticipantSweepDeps,
	room: SweepRoom,
	cache: ChannelStatesCache,
): Promise<Set<string> | null> {
	const {voiceStates} = await channelStates(
		deps,
		cache,
		isDMRoom(room.context) ? undefined : room.context.guildId,
		room.context.channelId,
	);
	if (voiceStates === null) return null;
	return new Set(voiceStates.map((voiceState) => gatewayKeyFor(room, voiceState.userId, voiceState.connectionId)));
}

function gatewayKeyFor(room: SweepRoom, userId: string | bigint, connectionId: string): string {
	return isDMRoom(room.context) ? `${userId}` : `${userId}|${connectionId}`;
}

function participantGatewayKey(room: SweepRoom, identity: string, metadata: string): string | null {
	const parsed = metadata ? parseParticipantMetadataWithRaw(metadata) : null;
	if (parsed) {
		return gatewayKeyFor(room, parsed.context.userId, parsed.context.connectionId);
	}
	const match = IDENTITY_PATTERN.exec(identity);
	return match ? gatewayKeyFor(room, match[1], match[2]) : null;
}

async function removeIfStillMissing(
	deps: VoiceParticipantSweepDeps,
	participant: DueParticipant,
	cache: ChannelStatesCache,
): Promise<'removed' | 'present' | 'unknown'> {
	const {room} = participant;
	const known = await gatewayParticipantKeys(deps, room, cache);
	if (known === null) {
		return 'unknown';
	}
	if (participant.gatewayKey !== null && known.has(participant.gatewayKey)) {
		return 'present';
	}
	const ref = {
		regionId: room.regionId,
		serverId: room.serverId,
		roomName: room.roomName,
		identity: participant.identity,
	};
	const current = await deps.liveKitService.getParticipant(ref);
	if (current.status === 'error') {
		return 'unknown';
	}
	if (current.participant === null || current.participant.joinedAt !== participant.joinedAt) {
		return 'present';
	}
	const tokenNonce = room.backend === 'fluxer_voice' ? participantTokenNonce(current.participant.metadata) : undefined;
	const logContext = {
		regionId: room.regionId,
		serverId: room.serverId,
		roomName: room.roomName,
		participantIdentity: participant.identity,
		joinedAt: participant.joinedAt,
		missingForMs: deps.now() - participant.firstSeenAt,
	};
	if (deps.dryRun && room.backend === 'livekit') {
		deps.logger.info(logContext, 'Voice participant sweep would disconnect a participant with no voice state');
		return 'unknown';
	}
	await deps.liveKitService.removeParticipant(tokenNonce === undefined ? ref : {...ref, tokenNonce});
	voiceParticipantsDisconnectedTotal.inc(voiceParticipantMetricLabels(room.backend, 'reason="sweep"'));
	deps.logger.info(logContext, 'Voice participant sweep disconnected a participant with no voice state');
	return 'removed';
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import type {IFluxerVoiceRoomStore} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import type {FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ILiveKitService} from '@app/api/infrastructure/ILiveKitService';
import {
	isDMRoom,
	parseParticipantMetadataWithRaw,
	parseRoomName,
	voiceParticipantIdentity,
} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import {parseUntrustedJson} from '@app/api/utils/LosslessJsonParser';
import {type FluxerVoiceRemovalOutbox, participantTokenNonce} from '@app/api/voice/FluxerVoiceRemovalOutbox';
import type {FluxerVoiceStageEvents} from '@app/api/voice/FluxerVoiceStageEvents';
import type {VoiceOpsEventGate, VoiceOpsEventVerdict} from '@app/api/voice/ops/VoiceOpsEventGate';
import {recordVoiceOpsSessionEnded} from '@app/api/voice/ops/VoiceOpsHooks';
import {VoiceQosValidUntilSchedule} from '@app/api/voice/qos/VoiceQosPush';
import {VoiceQosRoomIndex, type VoiceQosRoomRef} from '@app/api/voice/qos/VoiceQosRoomIndex';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {
	type VoiceParticipantEventRules,
	VoiceParticipantEventService,
	type VoiceParticipantSource,
} from '@app/api/voice/VoiceParticipantEventService';
import {fluxerVoiceEventsUnplacedTotal} from '@app/api/voice/VoiceParticipantMetrics';
import type {VoiceTopology} from '@app/api/voice/VoiceTopology';
import {FluxerVoiceEventBody} from '@fluxer/schema/src/domains/voice/FluxerVoiceEventSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import {ms} from 'itty-time';

const DEDUPE_KEY_PREFIX = 'voice:fv:event';
const DEDUPE_TTL_SECONDS = 600;
const PROCESSING_TTL_SECONDS = 30;
const PROCESSING = 'processing';
const DONE = 'done';
const JOINED_MAX_AGE_MS = ms('25 seconds');
const BEARER_PATTERN = /^Bearer\s+(\S+)$/i;

interface FluxerVoiceEventResponse {
	status: number;
	body: string | null;
}

type SourcePlacement = 'placed' | 'elsewhere' | 'unplaced';

interface RoomTarget {
	guildId: GuildID | undefined;
	channelId: ChannelID;
}

function sameServer(a: VoiceParticipantSource, b: VoiceParticipantSource): boolean {
	return a.regionId === b.regionId && a.serverId === b.serverId;
}

export class FluxerVoiceEventService {
	private readonly participantEvents: VoiceParticipantEventService;
	private readonly roomIndex: VoiceQosRoomIndex;
	private readonly validUntil: VoiceQosValidUntilSchedule;

	constructor(
		private readonly topology: Pick<VoiceTopology, 'getFluxerVoiceServer'>,
		private readonly fluxerVoice: Pick<FluxerVoiceService, 'verifyEventToken'>,
		private readonly kvClient: IKVProvider,
		private readonly roomStore: IFluxerVoiceRoomStore,
		private readonly liveKitService: Pick<
			ILiveKitService,
			'removeParticipant' | 'setParticipantPermission' | 'listParticipants'
		>,
		private readonly removalOutbox: Pick<FluxerVoiceRemovalOutbox, 'clear' | 'clearRoom'>,
		gatewayService: IGatewayService,
		private readonly now: () => number = () => Date.now(),
		private readonly opsGate: Pick<VoiceOpsEventGate, 'judge'> | null = null,
		private readonly stageEvents: Pick<FluxerVoiceStageEvents, 'inTree' | 'route'> | null = null,
	) {
		this.participantEvents = new VoiceParticipantEventService(gatewayService);
		this.roomIndex = new VoiceQosRoomIndex(kvClient);
		this.validUntil = new VoiceQosValidUntilSchedule(kvClient, now);
	}

	async handleWebhookRequest(params: {
		body: string;
		authHeader: string | undefined;
	}): Promise<FluxerVoiceEventResponse> {
		const {body, authHeader} = params;
		const event = parseEventBody(body);
		if (event === null) {
			return {status: 400, body: 'Invalid event'};
		}
		const server = this.topology.getFluxerVoiceServer(event.server.region_id, event.server.server_id);
		const token = authHeader === undefined ? undefined : BEARER_PATTERN.exec(authHeader)?.[1];
		if (server === null || token === undefined) {
			return {status: 401, body: 'Unauthorized'};
		}
		const verified = this.fluxerVoice.verifyEventToken(token, body, server);
		if (!verified.ok) {
			Logger.debug(
				{regionId: server.regionId, serverId: server.serverId, error: verified.error},
				'Rejected fluxer_voice event token',
			);
			return {status: 401, body: 'Unauthorized'};
		}
		const dedupeKey = `${DEDUPE_KEY_PREFIX}:${server.regionId}:${server.serverId}:${event.id}`;
		if (!(await this.kvClient.setnx(dedupeKey, PROCESSING, PROCESSING_TTL_SECONDS))) {
			if ((await this.kvClient.get(dedupeKey)) !== DONE) {
				return {status: 409, body: 'Event in progress'};
			}
			Logger.debug({eventId: event.id, serverId: server.serverId}, 'Ignoring duplicate fluxer_voice event');
			return {status: 200, body: null};
		}
		try {
			await this.processEvent(event, server);
		} catch (error) {
			await this.kvClient.del(dedupeKey);
			Logger.error({error, eventId: event.id, serverId: server.serverId}, 'Error processing fluxer_voice event');
			return {status: 500, body: 'Event failed'};
		}
		await this.kvClient.setex(dedupeKey, DEDUPE_TTL_SECONDS, DONE);
		return {status: 200, body: null};
	}

	private async processEvent(event: FluxerVoiceEventBody, server: VoiceServerRecord): Promise<void> {
		const source = {regionId: server.regionId, serverId: server.serverId};
		const context = parseRoomName(event.room);
		if (context === null) {
			Logger.warn({roomName: event.room, serverId: server.serverId}, 'fluxer_voice event for an unknown room name');
			return;
		}
		const target: RoomTarget = {
			guildId: isDMRoom(context) ? undefined : context.guildId,
			channelId: context.channelId,
		};
		const roomRef: VoiceQosRoomRef = {...source, room: event.room};
		const verdict = await this.judge(event, server);
		if (verdict.kind === 'ignore') {
			Logger.debug(
				{roomName: event.room, serverId: server.serverId, event: event.event, reason: verdict.reason},
				'Ignoring fluxer_voice event the room topology does not allow',
			);
			return;
		}
		if (event.event === 'participant_left') await recordVoiceOpsSessionEnded(server.serverId, event.reason ?? null);
		const spanned = verdict.kind === 'accept';
		if (event.event === 'room_finished') {
			await this.indexQos(() => this.roomIndex.finished(roomRef, target.guildId));
			await this.removalOutbox.clearRoom(event.room, source);
			await this.participantEvents.handleRoomFinished(event.room, this.rules(target, source));
			return;
		}
		const {participant} = event;
		const participantUserId = parseParticipantMetadataWithRaw(participant.metadata)?.context.userId;
		if (event.event === 'participant_left' && participantUserId !== undefined) {
			await this.indexQos(async () => {
				if (await this.roomIndex.left(roomRef, participantUserId, participant.identity)) return;
				await this.validUntil.cancel(source, {room: event.room, userId: participantUserId.toString()});
			});
		}
		if (event.event === 'participant_left') {
			await this.removalOutbox.clear(
				event.room,
				participant.identity,
				source,
				participantTokenNonce(participant.metadata),
			);
		}
		if (event.event === 'participant_joined' && this.now() - event.at_ms > JOINED_MAX_AGE_MS) {
			Logger.debug(
				{roomName: event.room, participantIdentity: participant.identity, atMs: event.at_ms},
				'Dropping stale fluxer_voice participant_joined',
			);
			return;
		}
		if (!matchesRoom(participant, target, source)) {
			Logger.warn(
				{roomName: event.room, participantIdentity: participant.identity, serverId: server.serverId},
				'Dropping fluxer_voice event whose participant does not belong to the room',
			);
			return;
		}
		const inTree = this.stageEvents !== null && (await this.stageEvents.inTree(event.room, participant, source));
		const placement =
			spanned || inTree ? await this.placedByTopology(target) : await this.placementOf(event, target, server);
		if (placement !== 'placed') {
			if (event.event === 'participant_joined') {
				await this.removeMisplacedJoin(event.room, participant, server, placement);
			}
			return;
		}
		const stageKind = event.event === 'participant_joined' ? 'join' : 'leave';
		if (await this.stageEvents?.route(stageKind, event.room, participant, source)) return;
		const shared = {
			event: event.event,
			room: event.room,
			identity: participant.identity,
			metadata: participant.metadata,
			permission: {canSubscribe: true},
		};
		const rules = this.rules(target, source, spanned || inTree);
		if (event.event === 'participant_joined') {
			await this.participantEvents.handleParticipantJoined(shared, rules);
			if (participantUserId !== undefined) {
				await this.indexQos(() =>
					this.roomIndex.joined(roomRef, participantUserId, participant.identity, target.guildId),
				);
			}
		} else {
			await this.participantEvents.handleParticipantLeft(shared, rules);
		}
	}

	private async indexQos(update: () => Promise<void>): Promise<void> {
		try {
			await update();
		} catch (error) {
			Logger.warn({error}, 'fluxer_voice qos room index update failed');
		}
	}

	private async judge(event: FluxerVoiceEventBody, server: VoiceServerRecord): Promise<VoiceOpsEventVerdict> {
		if (this.opsGate === null) return {kind: 'legacy'};
		const metadata = event.event === 'room_finished' ? null : event.participant.metadata;
		const connectionId =
			metadata === null ? null : (parseParticipantMetadataWithRaw(metadata)?.context.connectionId ?? null);
		return this.opsGate.judge(
			{
				event: event.event,
				room: event.room,
				connectionId,
				topologyEpoch: event.topology_epoch,
				ownerEpoch: event.owner_epoch,
				tokenNonce: metadata === null ? undefined : participantTokenNonce(metadata),
			},
			server.serverId,
		);
	}

	private async placedByTopology(target: RoomTarget): Promise<SourcePlacement> {
		await this.roomStore.refresh(target.guildId, target.channelId);
		return 'placed';
	}

	private async isAffinityServer(target: RoomTarget, source: VoiceParticipantSource): Promise<boolean> {
		const affinity = await this.roomStore.get(target.guildId, target.channelId);
		return affinity !== null && sameServer(affinity, source);
	}

	private async placementOf(
		event: Exclude<FluxerVoiceEventBody, {event: 'room_finished'}>,
		target: RoomTarget,
		server: VoiceServerRecord,
	): Promise<SourcePlacement> {
		const {guildId, channelId} = target;
		const source = {regionId: server.regionId, serverId: server.serverId};
		const affinity = await this.roomStore.get(guildId, channelId);
		if (affinity !== null) {
			if (!sameServer(affinity, source)) {
				Logger.debug(
					{roomName: event.room, sourceServer: server.serverId, affinityServer: affinity.serverId},
					'Ignoring fluxer_voice event from a server the room is not placed on',
				);
				return 'elsewhere';
			}
			await this.roomStore.refresh(guildId, channelId);
			return 'placed';
		}
		if (
			event.event !== 'participant_joined' ||
			parseParticipantMetadataWithRaw(event.participant.metadata) === null ||
			!(await this.roomStore.wasMinted(event.room, server.serverId))
		) {
			fluxerVoiceEventsUnplacedTotal.inc();
			Logger.warn(
				{roomName: event.room, regionId: server.regionId, serverId: server.serverId, event: event.event},
				'Dropping fluxer_voice event for a room never placed on this server',
			);
			return 'unplaced';
		}
		const claimed = await this.roomStore.claim(guildId, channelId, {...source, endpoint: server.endpoint});
		return claimed !== null && sameServer(claimed, source) ? 'placed' : 'elsewhere';
	}

	private async removeMisplacedJoin(
		roomName: string,
		participant: {identity: string; metadata: string},
		server: VoiceServerRecord,
		placement: Exclude<SourcePlacement, 'placed'>,
	): Promise<void> {
		const {identity} = participant;
		const tokenNonce = participantTokenNonce(participant.metadata);
		Logger.warn(
			{roomName, participantIdentity: identity, regionId: server.regionId, serverId: server.serverId, placement},
			'Removing a fluxer_voice participant that joined a server the room is not placed on',
		);
		await this.liveKitService.removeParticipant(
			{
				regionId: server.regionId,
				serverId: server.serverId,
				roomName,
				identity,
				...(tokenNonce !== undefined && {tokenNonce}),
			},
			placement === 'elsewhere' ? 'moved' : 'removed',
		);
	}

	private rules(target: RoomTarget, source: VoiceParticipantSource, member = false): VoiceParticipantEventRules {
		return {
			backend: 'fluxer_voice',
			resolveSource: () => source,
			isFromPinnedServer: async (_guildId, _channelId, eventSource) =>
				eventSource !== undefined &&
				sameServer(eventSource, source) &&
				(member || (await this.isAffinityServer(target, source))),
			deleteRoomServer: async () => {
				const affinity = await this.roomStore.get(target.guildId, target.channelId);
				if (affinity !== null && sameServer(affinity, source)) {
					await this.roomStore.release(target.guildId, target.channelId, affinity);
				}
			},
			locateParticipant: async ({roomName, identity, metadata}) => {
				if (roomName === null) return [];
				const tokenNonce = participantTokenNonce(metadata);
				return [{...source, roomName, identity, ...(tokenNonce !== undefined && {tokenNonce})}];
			},
			removeParticipant: (ref, cause) => this.liveKitService.removeParticipant(ref, cause),
			setParticipantPermission: (params) => this.liveKitService.setParticipantPermission(params),
			listParticipants: (params) => this.liveKitService.listParticipants(params),
		};
	}
}

function parseEventBody(body: string): FluxerVoiceEventBody | null {
	let json: unknown;
	try {
		json = parseUntrustedJson(body);
	} catch {
		return null;
	}
	const parsed = FluxerVoiceEventBody.safeParse(json);
	return parsed.success ? parsed.data : null;
}

function matchesRoom(
	participant: {identity: string; metadata: string},
	target: RoomTarget,
	source: VoiceParticipantSource,
): boolean {
	const parsed = participant.metadata ? parseParticipantMetadataWithRaw(participant.metadata) : null;
	if (parsed === null) {
		return true;
	}
	const {context, raw} = parsed;
	const guildId = context.type === 'guild' ? context.guildId : undefined;
	return (
		context.channelId === target.channelId &&
		guildId === target.guildId &&
		participant.identity === voiceParticipantIdentity(context.userId, context.connectionId) &&
		raw.region_id === source.regionId &&
		raw.server_id === source.serverId
	);
}

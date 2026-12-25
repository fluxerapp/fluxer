// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ILiveKitService, LiveKitParticipantRef} from '@app/api/infrastructure/ILiveKitService';
import type {IVoiceRoomStore} from '@app/api/infrastructure/IVoiceRoomStore';
import {SERVER_MUTE_ATTRIBUTE} from '@app/api/infrastructure/LiveKitService';
import {
	isDMRoom,
	isStageRelayMetadata,
	parseParticipantMetadataWithRaw,
	parseRoomName,
	stageRoleOf,
	stageRoomOf,
} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import type {StageWebhookBatcher} from '@app/api/stage/StageWebhookBatcher';
import {
	type VoiceParticipantEventRules,
	VoiceParticipantEventService,
	type VoiceParticipantSource,
} from '@app/api/voice/VoiceParticipantEventService';
import type {VoiceTopology} from '@app/api/voice/VoiceTopology';
import {STAGE_ROLE_PARTICIPANT_ATTRIBUTE, StageParticipantRoles} from '@fluxer/constants/src/StageConstants';
import type {ParticipantInfo, WebhookEvent} from 'livekit-server-sdk';
import {TrackSource, WebhookReceiver} from 'livekit-server-sdk';

const WEBHOOK_CLOCK_TOLERANCE_SECONDS = 60;

export const REXCTL_TEST_ROOM_PREFIX = 'rexctl-test-';

export class LiveKitWebhookService {
	private receivers: Map<string, WebhookReceiver>;
	private serversByKey: Map<string, Array<VoiceParticipantSource>>;
	private participantEvents: VoiceParticipantEventService;

	constructor(
		private voiceRoomStore: IVoiceRoomStore,
		gatewayService: IGatewayService,
		private liveKitService: ILiveKitService,
		private voiceTopology: VoiceTopology,
		private stageBatcher: StageWebhookBatcher | null = null,
		private onStageSpeakerChange: ((guildId: GuildID, channelId: ChannelID) => void) | null = null,
	) {
		this.receivers = new Map();
		this.serversByKey = new Map();
		this.participantEvents = new VoiceParticipantEventService(gatewayService);
		this.rebuildReceivers();
		this.voiceTopology.registerSubscriber(() => this.rebuildReceivers());
	}

	async verifyAndParse(
		body: string,
		authHeader: string | undefined,
	): Promise<{
		event: WebhookEvent;
		apiKey: string;
	}> {
		if (!authHeader) {
			throw new Error('Missing authorization header');
		}
		let lastError: Error | null = null;
		for (const [apiKey, receiver] of this.receivers.entries()) {
			try {
				const event = await receiver.receive(body, authHeader, false, WEBHOOK_CLOCK_TOLERANCE_SECONDS);
				return {event: event as WebhookEvent, apiKey};
			} catch (error) {
				lastError = error as Error;
			}
		}
		throw lastError || new Error('No webhook receivers configured');
	}

	async handleWebhookRequest(params: {body: string; authHeader: string | undefined}): Promise<{
		status: number;
		body: string | null;
	}> {
		const {body, authHeader} = params;
		Logger.debug(
			{
				bodySize: body.length,
				hasAuthHeader: Boolean(authHeader),
			},
			'Received LiveKit webhook request',
		);
		try {
			const data = await this.verifyAndParse(body, authHeader);
			const eventName = data.event.event;
			Logger.debug(
				{
					apiKey: data.apiKey,
					event: eventName,
					roomName: data.event.room?.name ?? null,
					participantIdentity: data.event.participant?.identity ?? null,
					trackType: data.event.track?.type ?? null,
				},
				'Parsed LiveKit webhook event',
			);
			if (data.event.numDropped != null && data.event.numDropped > 0) {
				Logger.warn(
					{
						numDropped: data.event.numDropped,
						roomName: data.event.room?.name ?? null,
						eventType: data.event.event,
					},
					'LiveKit webhook reports dropped events',
				);
			}
			await this.processEvent(data);
			return {status: 200, body: null};
		} catch (error) {
			Logger.debug({error}, 'Error processing LiveKit webhook');
			return {status: 400, body: 'Invalid webhook'};
		}
	}

	private rebuildReceivers(): void {
		const newReceivers = new Map<string, WebhookReceiver>();
		const newServersByKey = new Map<string, Array<VoiceParticipantSource>>();
		const regions = this.voiceTopology.getAllRegions();
		for (const region of regions) {
			const servers = this.voiceTopology.getServersForRegion(region.id);
			for (const server of servers) {
				newReceivers.set(server.apiKey, new WebhookReceiver(server.apiKey, server.apiSecret));
				const sharing = newServersByKey.get(server.apiKey) ?? [];
				sharing.push({regionId: region.id, serverId: server.serverId});
				newServersByKey.set(server.apiKey, sharing);
			}
		}
		this.receivers = newReceivers;
		this.serversByKey = newServersByKey;
		Logger.debug(
			{
				regionCount: regions.length,
				serverCount: newReceivers.size,
			},
			'Rebuilt LiveKit webhook receivers',
		);
	}

	private resolveSource(
		apiKey: string,
		raw: {region_id?: string; server_id?: string} | undefined,
	): VoiceParticipantSource | undefined {
		const servers = this.serversByKey.get(apiKey) ?? [];
		if (servers.length === 1) {
			return servers[0];
		}
		if (!raw?.region_id || !raw.server_id) {
			return undefined;
		}
		return servers.find((server) => server.regionId === raw.region_id && server.serverId === raw.server_id);
	}

	private async isFromPinnedServer(
		guildId: GuildID | undefined,
		channelId: ChannelID,
		source: VoiceParticipantSource | undefined,
	): Promise<boolean> {
		if (!source) {
			return false;
		}
		const pinned = await this.voiceRoomStore.getPinnedRoomServer(guildId, channelId);
		if (pinned && (pinned.regionId !== source.regionId || pinned.serverId !== source.serverId)) {
			Logger.debug(
				{
					guildId: guildId?.toString(),
					channelId: channelId.toString(),
					sourceServer: source.serverId,
					pinnedServer: pinned.serverId,
				},
				'Ignoring LiveKit webhook from a server the room is not pinned to',
			);
			return false;
		}
		return true;
	}

	private participantRules(apiKey: string): VoiceParticipantEventRules {
		return {
			backend: 'livekit',
			resolveSource: (raw) => this.resolveSource(apiKey, raw),
			isFromPinnedServer: (guildId, channelId, source) => this.isFromPinnedServer(guildId, channelId, source),
			deleteRoomServer: (guildId, channelId) => this.voiceRoomStore.deleteRoomServer(guildId, channelId),
			locateParticipant: (params) => this.locateJoinedParticipant({apiKey, ...params}),
			removeParticipant: (ref) => this.liveKitService.removeParticipant(ref),
			setParticipantPermission: (params) => this.liveKitService.setParticipantPermission(params),
			listParticipants: (params) => this.liveKitService.listParticipants(params),
			onConfirmed: (context, raw) => {
				if (stageRoleOf(raw) === StageParticipantRoles.SPEAKER && context.type === 'guild') {
					this.onStageSpeakerChange?.(context.guildId, context.channelId);
				}
			},
		};
	}

	private async handleRoomFinished(event: WebhookEvent, apiKey: string): Promise<void> {
		if (event.event !== 'room_finished' || !event.room) {
			return;
		}
		const context = parseRoomName(event.room.name);
		if (context && !isDMRoom(context) && context.shard > 0) {
			return;
		}
		await this.participantEvents.handleRoomFinished(event.room.name, this.participantRules(apiKey));
	}

	private async handleParticipantJoined(event: WebhookEvent, apiKey: string): Promise<void> {
		if (event.event !== 'participant_joined' || !event.participant) {
			return;
		}
		const {participant} = event;
		const roomName = event.room?.name ?? null;
		const metadata = participant.metadata ?? '';
		if (isStageRelayMetadata(metadata)) {
			return;
		}
		const parsed = metadata ? parseParticipantMetadataWithRaw(metadata) : null;
		if (parsed && this.routeStageParticipant('join', participant, parsed, roomName, apiKey)) {
			return;
		}
		await this.participantEvents.handleParticipantJoined(
			{
				event: event.event,
				room: roomName,
				identity: participant.identity,
				metadata,
				permission: participant.permission,
			},
			this.participantRules(apiKey),
		);
	}

	private async handleParticipantLeft(event: WebhookEvent, apiKey: string): Promise<void> {
		if (event.event !== 'participant_left' && event.event !== 'participant_connection_aborted') {
			return;
		}
		const {participant} = event;
		if (participant?.metadata) {
			if (isStageRelayMetadata(participant.metadata)) {
				return;
			}
			const parsed = parseParticipantMetadataWithRaw(participant.metadata);
			if (parsed) {
				if (this.routeStageParticipant('leave', participant, parsed, event.room?.name ?? null, apiKey)) {
					return;
				}
				const {context, raw} = parsed;
				if (context.type === 'guild' && stageRoleOf(raw) !== undefined) {
					this.onStageSpeakerChange?.(context.guildId, context.channelId);
					if (stageRoleOf(raw) === StageParticipantRoles.AUDIENCE) {
						this.stageBatcher?.releaseRoom(context.channelId, context.connectionId);
					}
				}
			}
		}
		await this.participantEvents.handleParticipantLeft(
			{
				event: event.event,
				room: event.room?.name ?? null,
				identity: participant?.identity ?? '',
				metadata: participant?.metadata ?? '',
				permission: participant?.permission,
			},
			this.participantRules(apiKey),
		);
	}

	private async locateJoinedParticipant(params: {
		apiKey: string;
		roomName: string | null;
		identity: string;
		metadata: string;
	}): Promise<Array<LiveKitParticipantRef>> {
		const {apiKey, roomName, identity, metadata} = params;
		const servers = this.serversByKey.get(apiKey) ?? [];
		if (roomName === null || servers.length === 0) {
			Logger.warn(
				{participantIdentity: identity, roomName, serverCount: servers.length},
				'Cannot determine where to disconnect LiveKit participant',
			);
			return [];
		}
		const refs = servers.map((server) => ({
			regionId: server.regionId,
			serverId: server.serverId,
			roomName,
			identity,
		}));
		if (refs.length === 1) {
			return refs;
		}
		const located: Array<LiveKitParticipantRef> = [];
		for (const ref of refs) {
			const result = await this.liveKitService.getParticipant(ref);
			if (result.status === 'ok' && result.participant?.metadata === metadata) {
				located.push(ref);
			}
		}
		return located;
	}

	private async handleTrackPublished(event: WebhookEvent, apiKey: string): Promise<void> {
		if (event.event !== 'track_published') {
			return;
		}
		const {participant, track} = event;
		if (!participant?.metadata || track?.source !== TrackSource.MICROPHONE || !track.sid) {
			return;
		}
		if (participant.attributes[SERVER_MUTE_ATTRIBUTE] !== 'true') {
			return;
		}
		if (participant.attributes?.[STAGE_ROLE_PARTICIPANT_ATTRIBUTE] === StageParticipantRoles.AUDIENCE) {
			return;
		}
		const parsed = parseParticipantMetadataWithRaw(participant.metadata);
		if (!parsed) {
			Logger.warn({metadata: participant.metadata}, 'Failed to parse participant metadata');
			return;
		}
		const {context, raw} = parsed;
		const source = this.resolveSource(apiKey, raw);
		const guildId = context.type === 'guild' ? context.guildId : undefined;
		if (!source || !(await this.isFromPinnedServer(guildId, context.channelId, source))) {
			return;
		}
		Logger.debug(
			{participantIdentity: participant.identity, trackSid: track.sid},
			'Muting microphone published while server muted',
		);
		await this.liveKitService.muteMicrophoneTrack({
			guildId,
			channelId: context.channelId,
			userId: context.userId,
			connectionId: context.connectionId,
			regionId: source.regionId,
			serverId: source.serverId,
			trackSid: track.sid,
		});
	}

	private routeStageParticipant(
		kind: 'join' | 'leave',
		participant: ParticipantInfo,
		parsed: NonNullable<ReturnType<typeof parseParticipantMetadataWithRaw>>,
		roomName: string | null,
		apiKey: string,
	): boolean {
		const {context, raw} = parsed;
		const role = participant.attributes?.[STAGE_ROLE_PARTICIPANT_ATTRIBUTE] ?? stageRoleOf(raw);
		if (role !== StageParticipantRoles.AUDIENCE || context.type !== 'guild' || this.stageBatcher === null) {
			return false;
		}
		const source = this.resolveSource(apiKey, raw);
		const entry = {
			guildId: context.guildId,
			channelId: context.channelId,
			userId: context.userId,
			connectionId: context.connectionId,
			room: roomName ?? stageRoomOf(raw) ?? '',
			regionId: source?.regionId ?? null,
			serverId: source?.serverId ?? null,
		};
		if (kind === 'join') {
			this.stageBatcher.enqueueJoin(entry);
		} else {
			this.stageBatcher.enqueueLeave(entry);
		}
		return true;
	}

	async processEvent(data: {event: WebhookEvent; apiKey: string}): Promise<void> {
		const {event, apiKey} = data;
		Logger.debug({event: event.event, apiKey}, 'Dispatching LiveKit webhook event');
		if (event.room?.name.startsWith(REXCTL_TEST_ROOM_PREFIX)) {
			return;
		}
		switch (event.event) {
			case 'participant_joined':
				await this.handleParticipantJoined(event, apiKey);
				break;
			case 'participant_left':
			case 'participant_connection_aborted':
				await this.handleParticipantLeft(event, apiKey);
				break;
			case 'room_finished':
				await this.handleRoomFinished(event, apiKey);
				break;
			case 'track_published':
				await this.handleTrackPublished(event, apiKey);
				break;
			default:
				Logger.debug({event: event.event}, 'Ignoring LiveKit webhook event');
		}
		Logger.debug({event: event.event, apiKey}, 'Finished LiveKit webhook event');
	}
}

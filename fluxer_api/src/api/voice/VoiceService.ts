// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {resolveExperimentTargeting} from '@app/api/experiment/ExperimentTargeting';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {ListParticipantsParams, ListParticipantsResult} from '@app/api/infrastructure/ILiveKitService';
import {
	guildVoiceRoomName,
	type LiveKitService,
	voiceParticipantIdentity,
} from '@app/api/infrastructure/LiveKitService';
import type {PinnedRoomServer, VoiceRoomStore} from '@app/api/infrastructure/VoiceRoomStore';
import type {InstanceConfigRepository} from '@app/api/instance/InstanceConfigRepository';
import {Logger} from '@app/api/Logger';
import type {User} from '@app/api/models/User';
import {guildHasStageChannels} from '@app/api/stage/StageChannelsGate';
import type {StageRoomAssigner} from '@app/api/stage/StageRoomAssigner';
import {assertTierAllows, canReachOthers, NO_TIER_CONTEXT} from '@app/api/user/AccountTier';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import type {VoiceAccessContext, VoiceAvailabilityService} from '@app/api/voice/VoiceAvailabilityService';
import type {VoiceRegionAvailability, VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {
	resolveVoiceRegionPreference,
	selectClosestPseudoRegionServer,
	selectVoiceRegionId,
} from '@app/api/voice/VoiceRegionSelection';
import {generateConnectionId} from '@app/api/words/Words';
import {TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {ChannelTypes, isGuildVoiceLikeChannelType} from '@fluxer/constants/src/ChannelConstants';
import {StageParticipantRoles} from '@fluxer/constants/src/StageConstants';
import {InvalidChannelTypeForCallError} from '@fluxer/errors/src/domains/channel/InvalidChannelTypeForCallError';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {UnknownGuildMemberError} from '@fluxer/errors/src/domains/guild/UnknownGuildMemberError';
import {StageChannelsUnavailableError} from '@fluxer/errors/src/domains/stage/StageChannelsUnavailableError';
import {StageUnavailableError} from '@fluxer/errors/src/domains/stage/StageUnavailableError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import {FluxerError} from '@fluxer/errors/src/FluxerError';
import {resolveVoiceP2pAssignment} from '@fluxer/schema/src/domains/admin/VoiceP2pSchemas';

interface GetVoiceTokenParams {
	guildId?: GuildID;
	channelId: ChannelID;
	userId: UserID;
	connectionId?: string;
	region?: string;
	latitude?: string;
	longitude?: string;
	canSpeak?: boolean;
	canStream?: boolean;
	canVideo?: boolean;
	tokenNonce?: string;
	p2p?: boolean;
	p2pInitiator?: boolean;
	p2pParticipantCount?: number;
	countryCode?: string;
	stageRole?: typeof StageParticipantRoles.SPEAKER;
}

interface VoiceTokenGrant {
	token: string;
	endpoint: string;
	connectionId: string;
	tokenNonce: string;
	regionId: string;
	serverId: string;
	room?: string;
}

interface VoiceP2pGrant {
	p2p: true;
	connectionId: string;
	iceServers: Array<{urls: Array<string>}>;
	maxParticipants: number;
}

interface VoiceP2pDecline {
	p2p: false;
	declineReason: 'channel_full';
}

type VoiceP2pDecision = {kind: 'granted'; maxParticipants: number} | {kind: 'declined'} | {kind: 'channel_full'};

interface VoicePermissions {
	canSpeak: boolean;
	canStream: boolean;
	canVideo: boolean;
}

export interface StageListenerTokenRequest {
	userId: UserID;
	connectionId: string;
	sessionId: string;
	region?: string | null;
	shard?: string | null;
	latitude?: string;
	longitude?: string;
	countryCode?: string;
	nonce: string;
	deaf: boolean;
}

export interface StageListenerRemoval {
	userId: UserID;
	connectionId: string;
	room: string | null;
	regionId: string | null;
	serverId: string | null;
}

type StageListenerTokenError =
	| 'stage_full'
	| 'no_server'
	| 'token_failed'
	| 'not_stage'
	| 'unclaimed'
	| 'verification_required';

const STAGE_REMOVE_CONCURRENCY = 16;
const ACCOUNT_VERIFICATION_REQUIRED_CODE = 'ACCOUNT_VERIFICATION_REQUIRED';

function isChannelRoom(guildId: GuildID, channelId: ChannelID, room: string): boolean {
	const origin = guildVoiceRoomName(guildId, channelId);
	if (room === origin) return true;
	return room.startsWith(`${origin}_s`) && /^\d{1,6}$/u.test(room.slice(origin.length + 2));
}

function tierDenial(error: unknown): StageListenerTokenError {
	return error instanceof FluxerError && error.code === ACCOUNT_VERIFICATION_REQUIRED_CODE
		? 'verification_required'
		: 'unclaimed';
}

export type StageListenerTokenResult =
	| {
			connection_id: string;
			token: string;
			endpoint: string;
			room: string;
			shard: string;
			region_id: string;
			server_id: string;
	  }
	| {connection_id: string; error: StageListenerTokenError};

function assertVoiceChannelKind(channelType: number, guildId: GuildID | undefined): void {
	if (guildId === undefined) {
		if (channelType !== ChannelTypes.DM && channelType !== ChannelTypes.GROUP_DM) {
			throw new InvalidChannelTypeForCallError();
		}
		return;
	}
	if (!isGuildVoiceLikeChannelType(channelType)) {
		throw new InvalidChannelTypeForCallError();
	}
}

export class VoiceService {
	onStageSpeakerToken: ((guildId: GuildID, channelId: ChannelID) => void) | null = null;
	private readonly roomListings = new Map<
		string,
		{running: Promise<ListParticipantsResult>; queued: Promise<ListParticipantsResult> | null}
	>();

	constructor(
		private liveKitService: LiveKitService,
		private guildRepository: GuildRepository,
		private userRepository: UserRepository,
		private channelRepository: ChannelRepository,
		private voiceRoomStore: VoiceRoomStore,
		private voiceAvailabilityService: VoiceAvailabilityService,
		private instanceConfigRepository: InstanceConfigRepository,
		private stageRoomAssigner: StageRoomAssigner | null = null,
	) {}

	async getVoiceToken(params: GetVoiceTokenParams): Promise<VoiceTokenGrant | VoiceP2pGrant | VoiceP2pDecline> {
		const {guildId, channelId, userId, connectionId: providedConnectionId} = params;
		let connectionId = providedConnectionId;
		const user = await this.userRepository.findUnique(userId);
		if (!user) {
			throw new UnknownUserError();
		}
		const channel = await this.channelRepository.channelData.findUnique(channelId);
		if (!channel) {
			throw new UnknownChannelError();
		}
		assertVoiceChannelKind(channel.type, guildId);
		const stage = channel.type === ChannelTypes.GUILD_STAGE_VOICE;
		if (!canReachOthers(user)) {
			await this.assertVoiceReach(user, channel.type, guildId);
		}
		let mute = false;
		let deaf = false;
		let guildFeatures: Set<string> | undefined;
		const voicePermissions: VoicePermissions = {
			canSpeak: params.canSpeak ?? true,
			canStream: params.canStream ?? true,
			canVideo: params.canVideo ?? true,
		};
		if (guildId !== undefined) {
			const member = await this.guildRepository.getMember(guildId, userId);
			if (!member) {
				throw new UnknownGuildMemberError();
			}
			mute = member.isMute;
			deaf = member.isDeaf;
			const guild = await this.guildRepository.findUnique(guildId);
			if (guild) {
				guildFeatures = guild.features;
			}
		}
		if (stage && !guildHasStageChannels(guildFeatures)) {
			throw new StageChannelsUnavailableError();
		}
		if (stage && params.stageRole !== StageParticipantRoles.SPEAKER) {
			throw new StageUnavailableError();
		}
		const p2pDecision: VoiceP2pDecision =
			params.p2p && !stage ? await this.decideVoiceP2p(user, params) : {kind: 'declined'};
		if (p2pDecision.kind === 'channel_full') {
			return {p2p: false, declineReason: 'channel_full'};
		}
		if (p2pDecision.kind === 'granted') {
			const stunUrls = Config.voice.p2pStunUrls;
			return {
				p2p: true,
				connectionId: providedConnectionId || generateConnectionId(),
				iceServers: stunUrls?.length ? [{urls: stunUrls}] : [],
				maxParticipants: p2pDecision.maxParticipants,
			};
		}
		const {regionId, serverId} = await this.resolveChannelServer({
			guildId,
			channelId,
			userId,
			guildFeatures,
			preferredRegionId: params.region ?? channel.rtcRegion ?? null,
			latitude: params.latitude,
			longitude: params.longitude,
		});
		connectionId = providedConnectionId || generateConnectionId();
		Logger.debug(
			{
				guildId: guildId?.toString(),
				channelId: channelId.toString(),
				userId: userId.toString(),
				providedConnectionId,
				generatedConnectionId: connectionId,
				wasGenerated: !providedConnectionId,
			},
			'Voice token connection ID selection',
		);
		const tokenNonce = params.tokenNonce ?? crypto.randomUUID();
		const {token, endpoint} = await this.liveKitService.createToken({
			userId,
			guildId,
			channelId,
			connectionId,
			tokenNonce,
			regionId,
			serverId,
			mute,
			deaf,
			canSpeak: voicePermissions.canSpeak,
			canStream: voicePermissions.canStream,
			canVideo: voicePermissions.canVideo,
			...(stage ? {stageRole: StageParticipantRoles.SPEAKER} : {}),
		});
		if (stage && guildId !== undefined) {
			await this.stageRoomAssigner
				?.followOrigin({guildId, channelId, origin: {regionId, serverId, endpoint}})
				.catch((error) => {
					Logger.warn({error, guildId, channelId, regionId, serverId}, 'Failed to move the stage origin room');
				});
			this.onStageSpeakerToken?.(guildId, channelId);
		}
		if (mute || deaf) {
			this.liveKitService
				.updateParticipant({
					userId,
					guildId,
					channelId,
					connectionId,
					regionId,
					serverId,
					mute,
					deaf,
				})
				.catch((error) => {
					Logger.error(
						{
							userId,
							guildId,
							channelId,
							connectionId,
							regionId,
							serverId,
							mute,
							deaf,
							error,
						},
						'Failed to update LiveKit participant after token creation',
					);
				});
		}
		return {
			token,
			endpoint,
			connectionId,
			tokenNonce,
			regionId,
			serverId,
			...(stage && guildId !== undefined ? {room: guildVoiceRoomName(guildId, channelId)} : {}),
		};
	}

	async resolveChannelServer(params: {
		guildId?: GuildID;
		channelId: ChannelID;
		userId: UserID;
		guildFeatures?: Set<string>;
		preferredRegionId: string | null;
		latitude?: string;
		longitude?: string;
	}): Promise<{regionId: string; serverId: string; endpoint: string}> {
		const {guildId, channelId, userId, guildFeatures} = params;
		const selectionKey = this.createVoiceRoutingSelectionKey(guildId, channelId);
		let regionId: string | null = null;
		let serverId: string | null = null;
		const context: VoiceAccessContext = {
			requestingUserId: userId,
			guildId,
			guildFeatures,
		};
		const accessibleRegions = this.voiceAvailabilityService
			.getAvailableRegions(context)
			.filter((region) => region.isAccessible);
		const defaultRegionId = this.liveKitService.getDefaultRegionId();
		const preferredRegionId = params.preferredRegionId;
		const regionPreference = resolveVoiceRegionPreference({
			preferredRegionId,
			accessibleRegions,
			defaultRegionId,
		});
		const accessibleServers = this.getAccessibleServersForRegions(accessibleRegions, context);
		let serverEndpoint: string | null = null;
		const pinnedServer = await this.voiceRoomStore.getPinnedRoomServer(guildId, channelId);
		const resolvedPinnedServer = await this.resolvePinnedServer({
			pinnedServer,
			guildId,
			channelId,
			context,
			accessibleRegions,
			preferredRegionId: regionPreference.regionId,
			mode: regionPreference.mode,
		});
		if (resolvedPinnedServer) {
			regionId = resolvedPinnedServer.regionId;
			serverId = resolvedPinnedServer.serverId;
			serverEndpoint = resolvedPinnedServer.endpoint;
		}
		if (!serverId) {
			const pseudoRegionServer = selectClosestPseudoRegionServer({
				mode: regionPreference.mode,
				accessibleServers,
				connectionCounts: this.voiceAvailabilityService.getServerConnectionCounts(),
				latitude: params.latitude,
				longitude: params.longitude,
				selectionKey,
			});
			if (pseudoRegionServer) {
				regionId = pseudoRegionServer.regionId;
				serverId = pseudoRegionServer.serverId;
				serverEndpoint = pseudoRegionServer.endpoint;
			} else {
				regionId = selectVoiceRegionId({
					preferredRegionId: regionPreference.regionId,
					mode: regionPreference.mode,
					accessibleRegions,
					latitude: params.latitude,
					longitude: params.longitude,
					selectionKey,
				});
				if (!regionId) {
					throw new FeatureTemporarilyDisabledError();
				}
				const serverSelection = this.voiceAvailabilityService.selectServerOrFallback(
					regionId,
					context,
					accessibleRegions,
				);
				if (!serverSelection) {
					throw new FeatureTemporarilyDisabledError();
				}
				regionId = serverSelection.regionId;
				serverId = serverSelection.server.serverId;
				serverEndpoint = serverSelection.server.endpoint;
			}
			await this.voiceRoomStore.pinRoomServer(guildId, channelId, regionId, serverId, serverEndpoint);
		}
		if (!serverId || !regionId || !serverEndpoint) {
			throw new FeatureTemporarilyDisabledError();
		}
		const serverRecord = this.liveKitService.getServer(regionId, serverId);
		if (!serverRecord) {
			throw new FeatureTemporarilyDisabledError();
		}
		return {regionId, serverId, endpoint: serverEndpoint};
	}

	async getStageListenerTokens(params: {
		guildId: GuildID;
		channelId: ChannelID;
		requests: ReadonlyArray<StageListenerTokenRequest>;
	}): Promise<Array<StageListenerTokenResult>> {
		const {guildId, channelId, requests} = params;
		const fail = (error: StageListenerTokenError) =>
			requests.map((request) => ({connection_id: request.connectionId, error}));
		const channel = await this.channelRepository.channelData.findUnique(channelId);
		if (!channel || channel.type !== ChannelTypes.GUILD_STAGE_VOICE || channel.guildId !== guildId) {
			return fail('not_stage');
		}
		if (!this.stageRoomAssigner) {
			return fail('no_server');
		}
		const guild = await this.guildRepository.findUnique(guildId);
		const guildFeatures = guild?.features;
		if (!guildHasStageChannels(guildFeatures)) {
			return fail('not_stage');
		}
		const users = new Map(
			(await this.userRepository.listUsers(requests.map((request) => request.userId))).map((user) => [user.id, user]),
		);
		const denied = new Map<string, StageListenerTokenError>();
		for (const request of requests) {
			const user = users.get(request.userId);
			if (!user) {
				denied.set(request.connectionId, 'token_failed');
				continue;
			}
			if (canReachOthers(user)) continue;
			try {
				await this.assertVoiceReach(user, channel.type, guildId);
			} catch (error) {
				denied.set(request.connectionId, tierDenial(error));
			}
		}
		const admitted = requests.filter((request) => !denied.has(request.connectionId));
		const first = admitted[0];
		if (!first) {
			return requests.map((request) => ({
				connection_id: request.connectionId,
				error: denied.get(request.connectionId) ?? 'token_failed',
			}));
		}
		let origin: {regionId: string; serverId: string; endpoint: string};
		try {
			origin = await this.resolveChannelServer({
				guildId,
				channelId,
				userId: first.userId,
				guildFeatures,
				preferredRegionId: channel.rtcRegion ?? null,
				latitude: first.latitude,
				longitude: first.longitude,
			});
		} catch {
			return fail('no_server');
		}
		const {results: assignments, relaySyncNeeded} = await this.stageRoomAssigner.assign({
			guildId,
			channelId,
			origin,
			context: {requestingUserId: first.userId, guildId, guildFeatures},
			requests: admitted.map((request) => ({
				connectionId: request.connectionId,
				region: request.region ?? undefined,
				shard: request.shard != null ? Number.parseInt(request.shard, 10) : undefined,
				latitude: request.latitude,
				longitude: request.longitude,
			})),
		});
		if (relaySyncNeeded) this.onStageSpeakerToken?.(guildId, channelId);
		const byConnection = new Map(assignments.map((result) => [result.connectionId, result]));
		const results: Array<StageListenerTokenResult> = [];
		const unused: Array<string> = [];
		for (const request of requests) {
			const deniedReason = denied.get(request.connectionId);
			if (deniedReason) {
				results.push({connection_id: request.connectionId, error: deniedReason});
				continue;
			}
			const assigned = byConnection.get(request.connectionId);
			if (!assigned || 'error' in assigned) {
				results.push({connection_id: request.connectionId, error: assigned?.error ?? 'no_server'});
				continue;
			}
			const {assignment} = assigned;
			try {
				const {token, endpoint} = await this.liveKitService.createToken({
					userId: request.userId,
					guildId,
					channelId,
					connectionId: request.connectionId,
					tokenNonce: request.nonce,
					regionId: assignment.regionId,
					serverId: assignment.serverId,
					deaf: request.deaf,
					canSpeak: false,
					canStream: false,
					canVideo: false,
					stageRole: StageParticipantRoles.AUDIENCE,
					roomName: assignment.room,
				});
				results.push({
					connection_id: request.connectionId,
					token,
					endpoint,
					room: assignment.room,
					shard: assignment.shard.toString(),
					region_id: assignment.regionId,
					server_id: assignment.serverId,
				});
			} catch (error) {
				Logger.warn({error, guildId, channelId, connectionId: request.connectionId}, 'Stage listener token failed');
				results.push({connection_id: request.connectionId, error: 'token_failed'});
				unused.push(request.connectionId);
			}
		}
		if (unused.length > 0) {
			await this.stageRoomAssigner.release(channelId, unused).catch((error) => {
				Logger.warn({error, guildId, channelId, count: unused.length}, 'Failed to free unused stage room places');
			});
		}
		return results;
	}

	async removeStageListeners(params: {
		guildId: GuildID;
		channelId: ChannelID;
		listeners: ReadonlyArray<StageListenerRemoval>;
	}): Promise<void> {
		const {guildId, channelId, listeners} = params;
		const connected = listeners.flatMap((listener) => {
			if (listener.regionId === null || listener.serverId === null) return [];
			const room = listener.room ?? guildVoiceRoomName(guildId, channelId);
			if (!isChannelRoom(guildId, channelId, room)) return [];
			return [
				{
					regionId: listener.regionId,
					serverId: listener.serverId,
					roomName: room,
					identity: voiceParticipantIdentity(listener.userId, listener.connectionId),
				},
			];
		});
		await mapWithConcurrency(connected, STAGE_REMOVE_CONCURRENCY, (ref) => this.liveKitService.removeParticipant(ref));
		await this.stageRoomAssigner?.release(
			channelId,
			listeners.map((listener) => listener.connectionId),
		);
	}

	private async decideVoiceP2p(user: User, params: GetVoiceTokenParams): Promise<VoiceP2pDecision> {
		const config = await this.instanceConfigRepository.getVoiceP2pConfig();
		if (!config.enabled) {
			return {kind: 'declined'};
		}
		if (params.p2pParticipantCount !== undefined && params.p2pParticipantCount > config.max_participants) {
			return {kind: 'channel_full'};
		}
		const granted: VoiceP2pDecision = {kind: 'granted', maxParticipants: config.max_participants};
		if (!params.p2pInitiator) {
			return granted;
		}
		const targeting = await resolveExperimentTargeting(user, params.countryCode ?? null, [config]);
		return resolveVoiceP2pAssignment(config, user.id.toString(), targeting).enabled ? granted : {kind: 'declined'};
	}

	private createVoiceRoutingSelectionKey(guildId: GuildID | undefined, channelId: ChannelID): string {
		const guildKey = guildId?.toString() ?? 'dm';
		return `${guildKey}:${channelId.toString()}`;
	}

	private async resolvePinnedServer({
		pinnedServer,
		guildId,
		channelId,
		context,
		accessibleRegions,
		preferredRegionId,
		mode,
	}: {
		pinnedServer: PinnedRoomServer | null;
		guildId?: GuildID;
		channelId: ChannelID;
		context: VoiceAccessContext;
		accessibleRegions: Array<VoiceRegionAvailability>;
		preferredRegionId: string | null;
		mode: 'explicit' | 'automatic';
	}): Promise<{
		regionId: string;
		serverId: string;
		endpoint: string;
	} | null> {
		if (!pinnedServer) {
			return null;
		}
		if (mode === 'explicit' && preferredRegionId && pinnedServer.regionId !== preferredRegionId) {
			await this.voiceRoomStore.deleteRoomServer(guildId, channelId);
			return null;
		}
		const serverRecord = this.liveKitService.getServer(pinnedServer.regionId, pinnedServer.serverId);
		if (
			serverRecord &&
			accessibleRegions.some((region) => region.id === pinnedServer.regionId) &&
			this.voiceAvailabilityService.isServerAccessible(serverRecord, context) &&
			!this.voiceAvailabilityService.isServerDown(serverRecord)
		) {
			return {
				regionId: pinnedServer.regionId,
				serverId: pinnedServer.serverId,
				endpoint: serverRecord.endpoint,
			};
		}
		await this.voiceRoomStore.deleteRoomServer(guildId, channelId);
		return null;
	}

	private getAccessibleServersForRegions(
		accessibleRegions: Array<VoiceRegionAvailability>,
		context: VoiceAccessContext,
	): Array<VoiceServerRecord> {
		const servers: Array<VoiceServerRecord> = [];
		for (const region of accessibleRegions) {
			servers.push(...this.voiceAvailabilityService.getAccessibleServersForRegion(region.id, context));
		}
		return this.voiceAvailabilityService.preferPlaceableServers(servers);
	}

	async updateParticipant(params: {
		guildId?: GuildID;
		channelId: ChannelID;
		userId: UserID;
		mute: boolean;
		deaf: boolean;
		canSpeak?: boolean;
		canStream?: boolean;
		canVideo?: boolean;
		hidden?: boolean;
		canPublishData?: boolean;
	}): Promise<void> {
		const {guildId, channelId, userId, mute, deaf, canSpeak, canStream, canVideo, hidden, canPublishData} = params;
		const pinnedServer = await this.voiceRoomStore.getPinnedRoomServer(guildId, channelId);
		if (!pinnedServer) {
			return;
		}
		const result = await this.listRoomOnce({
			guildId,
			channelId,
			regionId: pinnedServer.regionId,
			serverId: pinnedServer.serverId,
		});
		if (result.status === 'error') {
			Logger.error(
				{errorCode: result.errorCode, guildId, channelId},
				'Failed to list participants for self mute/deaf update',
			);
			if (result.serverMissing) return;
			throw new Error(`Failed to list voice participants: ${result.errorCode}`);
		}
		let failures = 0;
		for (const participant of result.participants) {
			const parts = participant.identity.split('_');
			if (parts.length >= 2 && parts[0] === 'user') {
				const participantUserIdStr = parts[1];
				if (participantUserIdStr === userId.toString()) {
					const connectionId = parts.slice(2).join('_');
					try {
						await this.liveKitService.updateParticipant({
							userId,
							guildId,
							channelId,
							connectionId,
							regionId: pinnedServer.regionId,
							serverId: pinnedServer.serverId,
							mute,
							deaf,
							canSpeak,
							canStream,
							canVideo,
							hidden,
							canPublishData,
						});
					} catch (error) {
						Logger.error(
							{
								identity: participant.identity,
								userId,
								guildId,
								channelId,
								connectionId,
								regionId: pinnedServer.regionId,
								serverId: pinnedServer.serverId,
								mute,
								deaf,
								error,
							},
							'Failed to update participant',
						);
						failures += 1;
					}
				}
			}
		}
		if (failures > 0) {
			throw new Error(`Failed to update ${failures} voice participant connection(s)`);
		}
	}

	private listRoomOnce(params: ListParticipantsParams): Promise<ListParticipantsResult> {
		const key = [
			params.regionId,
			params.serverId,
			params.guildId?.toString() ?? 'dm',
			params.channelId.toString(),
		].join(':');
		const slot = this.roomListings.get(key);
		if (!slot) {
			return this.startRoomListing(key, params);
		}
		if (!slot.queued) {
			const next = () => this.startRoomListing(key, params);
			slot.queued = slot.running.then(next, next);
		}
		return slot.queued;
	}

	private startRoomListing(key: string, params: ListParticipantsParams): Promise<ListParticipantsResult> {
		const running = this.liveKitService.listParticipants(params);
		this.roomListings.set(key, {running, queued: null});
		const release = () => {
			if (this.roomListings.get(key)?.running === running) {
				this.roomListings.delete(key);
			}
		};
		running.then(release, release);
		return running;
	}

	async updateConnectionPermissions(params: {
		guildId?: GuildID;
		channelId: ChannelID;
		userId: UserID;
		connectionId: string;
		deaf: boolean;
		canSpeak: boolean;
		canStream: boolean;
		canVideo: boolean;
		hidden?: boolean;
		canPublishData?: boolean;
		mute?: boolean;
		room?: string | null;
		regionId?: string | null;
		serverId?: string | null;
	}): Promise<void> {
		const {guildId, channelId, room, regionId, serverId, ...update} = params;
		if (room != null && (guildId === undefined || !isChannelRoom(guildId, channelId, room))) {
			return;
		}
		let target: {regionId: string; serverId: string} | null =
			regionId != null && serverId != null ? {regionId, serverId} : null;
		if (target === null) {
			target = await this.voiceRoomStore.getPinnedRoomServer(guildId, channelId);
		}
		if (!target) {
			return;
		}
		await this.liveKitService.updateParticipant({
			...update,
			guildId,
			channelId,
			regionId: target.regionId,
			serverId: target.serverId,
			...(room != null ? {roomName: room} : {}),
		});
	}

	async disconnectParticipant(params: {
		guildId?: GuildID;
		channelId: ChannelID;
		userId: UserID;
		connectionId: string;
	}): Promise<void> {
		const {guildId, channelId, userId, connectionId} = params;
		const pinnedServer = await this.voiceRoomStore.getPinnedRoomServer(guildId, channelId);
		if (!pinnedServer) {
			await Promise.allSettled(
				this.liveKitService.listServers().map((server) =>
					this.liveKitService.disconnectParticipant({
						userId,
						guildId,
						channelId,
						connectionId,
						regionId: server.regionId,
						serverId: server.serverId,
					}),
				),
			);
			return;
		}
		await this.liveKitService.disconnectParticipant({
			userId,
			guildId,
			channelId,
			connectionId,
			regionId: pinnedServer.regionId,
			serverId: pinnedServer.serverId,
		});
	}

	async assertVoiceReach(user: User, channelType: number, guildId: GuildID | null | undefined): Promise<void> {
		if (isGuildVoiceLikeChannelType(channelType)) {
			const guild = guildId ? await this.guildRepository.findUnique(guildId) : null;
			assertTierAllows(user, TierGatedActions.VOICE, {...NO_TIER_CONTEXT, isGuildOwner: guild?.ownerId === user.id});
			return;
		}
		if (channelType === ChannelTypes.DM) {
			assertTierAllows(user, TierGatedActions.CALL, NO_TIER_CONTEXT);
		} else if (channelType === ChannelTypes.GROUP_DM) {
			assertTierAllows(user, TierGatedActions.GROUP_CALL, NO_TIER_CONTEXT);
		}
	}
}

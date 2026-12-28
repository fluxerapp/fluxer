// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {parseStreamKey} from '@app/api/channel/StreamKeys';
import {
	channelToContentWarningView,
	computeEffectiveChannelNsfw,
	guildToContentWarningView,
} from '@app/api/channel/utils/EffectiveContentWarning';
import {resolveExperimentTargeting} from '@app/api/experiment/ExperimentTargeting';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {FluxerVoiceAffinity} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import {
	type FluxerVoiceDirectClaim,
	type FluxerVoiceService,
	isFluxerVoiceConnectionId,
	streamRoomName,
} from '@app/api/infrastructure/FluxerVoiceService';
import type {
	ILiveKitService,
	ListParticipantsParams,
	ListParticipantsResult,
	VoiceParticipantDisconnectReason,
} from '@app/api/infrastructure/ILiveKitService';
import {guildVoiceRoomName} from '@app/api/infrastructure/LiveKitService';
import {disconnectInBackground} from '@app/api/infrastructure/VoiceBackendRouter';
import {voiceParticipantIdentity, voiceRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import type {PinnedRoomServer, VoiceRoomServer, VoiceRoomStore} from '@app/api/infrastructure/VoiceRoomStore';
import type {InstanceConfigRepository} from '@app/api/instance/InstanceConfigRepository';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {resolveLimitSafe} from '@app/api/limits/LimitConfigUtils';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import type {Channel} from '@app/api/models/Channel';
import type {Guild} from '@app/api/models/Guild';
import type {User} from '@app/api/models/User';
import {guildHasStageChannels} from '@app/api/stage/StageChannelsGate';
import type {StageRoomAssigner} from '@app/api/stage/StageRoomAssigner';
import {assertTierAllows, canReachOthers, NO_TIER_CONTEXT} from '@app/api/user/AccountTier';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {canUserAccessNsfwContent} from '@app/api/utils/AgeUtils';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {
	countFluxerVoiceGrant,
	countFluxerVoiceNativeDesktopGrant,
	countFluxerVoiceP2pFallback,
	countFluxerVoiceRefusal,
	countOldGatewayRequest,
	type FluxerVoiceRefusal,
	type FluxerVoiceRoomKind,
	type OldGatewayOutcome,
} from '@app/api/voice/FluxerVoiceMetrics';
import type {
	FluxerVoicePlacement,
	FluxerVoicePlacementRequest,
	FluxerVoicePlacementResult,
	FluxerVoicePlan,
} from '@app/api/voice/FluxerVoicePlacement';
import {readPrioritySpeaker, type VoicePermissionReader} from '@app/api/voice/FluxerVoicePrioritySpeaker';
import type {FluxerVoiceStageEngine} from '@app/api/voice/FluxerVoiceStageEngine';
import type {VoiceOpsGrantInputs, VoiceOpsStageQos} from '@app/api/voice/ops/VoiceOpsConnGrants';
import {
	recordVoiceOpsGrant,
	recordVoiceOpsStreamServer,
	type VoiceOpsNodeRefLike,
	voiceOpsGrantServerOf,
	voiceOpsNativeDesktopOf,
	voiceOpsRuntime,
} from '@app/api/voice/ops/VoiceOpsHooks';
import type {VoiceQosJoinGrant, VoiceQosService} from '@app/api/voice/qos/VoiceQosService';
import type {VoiceAccessContext, VoiceAvailabilityService} from '@app/api/voice/VoiceAvailabilityService';
import {
	decideVoiceEngine,
	type FluxerVoiceBasis,
	stageEnrolmentBasis,
	type VoiceEngineDecision,
	type VoiceEngineDeclineReason,
	type VoiceEngineFacts,
} from '@app/api/voice/VoiceEngineDecision';
import type {VoiceRegionAvailability, VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {
	resolveVoiceRegionPreference,
	selectClosestPseudoRegionServer,
	selectVoiceRegionId,
} from '@app/api/voice/VoiceRegionSelection';
import type {FluxerVoiceMediaTransport} from '@app/api/voice/VoiceServerEndpoints';
import {generateConnectionId} from '@app/api/words/Words';
import {TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {
	ChannelTypes,
	isGuildVoiceLikeChannelType,
	isVoiceCapableChannelType,
} from '@fluxer/constants/src/ChannelConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {
	resolveStageChannelBitrate,
	type StageParticipantRole,
	StageParticipantRoles,
} from '@fluxer/constants/src/StageConstants';
import {InvalidChannelTypeForCallError} from '@fluxer/errors/src/domains/channel/InvalidChannelTypeForCallError';
import {InvalidStreamKeyFormatError} from '@fluxer/errors/src/domains/channel/InvalidStreamKeyFormatError';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {UnknownGuildMemberError} from '@fluxer/errors/src/domains/guild/UnknownGuildMemberError';
import {NsfwContentAgeRestrictedError} from '@fluxer/errors/src/domains/moderation/NsfwContentAgeRestrictedError';
import {StageChannelsUnavailableError} from '@fluxer/errors/src/domains/stage/StageChannelsUnavailableError';
import {StageUnavailableError} from '@fluxer/errors/src/domains/stage/StageUnavailableError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import {FluxerError} from '@fluxer/errors/src/FluxerError';
import {resolveVoiceMediaCaps, type VoiceMediaCaps} from '@fluxer/limits/src/VoiceMediaCaps';
import {
	type FluxerVoiceClientOs,
	type FluxerVoiceConfig,
	isDirectMeshOn,
	isDirectOn,
	isForcedGuild,
	isForcedUser,
	isNativeDesktopUser,
} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';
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
	p2pConsent?: boolean;
	countryCode?: string;
	stageRole?: typeof StageParticipantRoles.SPEAKER;
	engineFacts?: VoiceEngineFacts | null;
	clientOs?: FluxerVoiceClientOs;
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

interface FluxerVoiceGrant {
	fluxerVoice: true;
	token: string;
	endpoint: string;
	connectionId: string;
	tokenNonce: string;
	regionId: string;
	serverId: string;
	nativeDesktop?: true;
	mediaTransport?: FluxerVoiceMediaTransport;
}

interface FluxerVoiceDecline {
	fluxerVoice: false;
	declineReason: VoiceEngineDeclineReason | 'not_configured';
}

type VoiceTokenResult = VoiceTokenGrant | VoiceP2pGrant | VoiceP2pDecline | FluxerVoiceGrant | FluxerVoiceDecline;

type VoiceP2pDecision = {kind: 'granted'; maxParticipants: number} | {kind: 'declined'} | {kind: 'channel_full'};

export interface FluxerVoiceEngine {
	placement: Pick<FluxerVoicePlacement, 'plan'>;
	tokens: Pick<FluxerVoiceService, 'createToken' | 'setDirectConsent'>;
	limits: Pick<LimitConfigService, 'getConfigSnapshot'>;
	permissions: VoicePermissionReader;
	qos?: Pick<VoiceQosService, 'resolveJoin' | 'enqueue' | 'roomIndex'> | null;
	stage?: FluxerVoiceStageEngine | null;
}

interface FluxerVoiceJoin {
	user: User;
	channel: Channel;
	params: GetVoiceTokenParams;
	config: FluxerVoiceConfig;
	facts: VoiceEngineFacts | null;
	guildFeatures: ReadonlySet<string>;
	placementRequest: FluxerVoicePlacementRequest;
	p2pDecision: VoiceP2pDecision;
}

interface UpdateParticipantRequest {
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
	stageRole?: StageParticipantRole;
}

interface VoicePermissions {
	canSpeak: boolean;
	canStream: boolean;
	canVideo: boolean;
}

export interface StreamCloseParams {
	streamKey: string;
	rtcServerId: string;
	guildId?: GuildID;
	channelId: ChannelID;
	userId: UserID;
	connectionId: string;
	regionId: string;
	serverId?: string;
	decidedUs?: number;
}

export interface StreamTokenParams {
	streamKey: string;
	rtcServerId: string;
	guildId?: GuildID;
	channelId: ChannelID;
	userId: UserID;
	connectionId: string;
	role: 'publisher' | 'viewer';
	regionId: string;
	serverId?: string;
	authorizedUs?: number;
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
	fluxerVoiceCapable?: boolean;
	clientOs?: FluxerVoiceClientOs;
	heldServer?: {regionId: string; serverId: string};
}

type StageRoomEngine = VoiceEngineFacts['roomEngine'];

export interface StageListenerRemoval {
	userId: UserID;
	connectionId: string;
	room: string | null;
	regionId: string | null;
	serverId: string | null;
	tokenNonce?: string;
}

type StageListenerTokenError =
	| 'stage_full'
	| 'no_server'
	| 'token_failed'
	| 'not_stage'
	| 'unclaimed'
	| 'verification_required'
	| 'age_restricted'
	| 'engine_unavailable'
	| 'engine_unsupported';

const STAGE_LISTENER_CONCURRENCY = 16;
const DAVE_KEY_PACKAGE_BATCH_SIZE = 64;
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
	| {
			connection_id: string;
			fluxer_voice: true;
			token: string;
			endpoint: string;
			token_nonce: string;
			region_id: string;
			server_id: string;
			native_desktop?: true;
			media_transport?: FluxerVoiceMediaTransport;
	  }
	| {connection_id: string; error: StageListenerTokenError};

const STAGE_LISTENER_GRANTS = {speak: false, video: false, stream: false, subscribe: true, prioritySpeaker: false};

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
		private liveKitService: ILiveKitService,
		private guildRepository: GuildRepository,
		private userRepository: UserRepository,
		private channelRepository: ChannelRepository,
		private voiceRoomStore: VoiceRoomStore,
		private voiceAvailabilityService: VoiceAvailabilityService,
		private instanceConfigRepository: InstanceConfigRepository,
		private fluxerVoice: FluxerVoiceEngine,
		private stageRoomAssigner: StageRoomAssigner | null = null,
	) {}

	async getVoiceToken(params: GetVoiceTokenParams): Promise<VoiceTokenResult> {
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
		let guild: Guild | null = null;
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
			guild = await this.guildRepository.findUnique(guildId);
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
		const engineFacts =
			stage && guildId !== undefined
				? await this.stageEngineFacts(guildId, channelId, params.engineFacts ?? null)
				: (params.engineFacts ?? null);
		const context: VoiceAccessContext = {
			requestingUserId: userId,
			guildId,
			guildFeatures,
		};
		const join: FluxerVoiceJoin = {
			user,
			channel,
			params,
			config: await this.instanceConfigRepository.getFluxerVoiceConfig(),
			facts: engineFacts,
			guildFeatures: guildFeatures ?? new Set(),
			placementRequest: {
				guildId,
				channelId,
				regionPreference: params.region ?? channel.rtcRegion ?? null,
				context,
				latitude: params.latitude,
				longitude: params.longitude,
				...(params.connectionId !== undefined && {connectionId: params.connectionId}),
				rejoin: params.engineFacts?.joinerUserPresent === true,
				...(engineFacts !== null && {roomConnections: engineFacts.roomConnections}),
			},
			p2pDecision: params.p2p && !stage ? await this.decideVoiceP2p(user, params) : {kind: 'declined'},
		};
		if (this.meshEnabledFor(join)) {
			join.placementRequest.meshRoom = () =>
				engineFacts?.roomEngine === 'fluxer_voice'
					? this.voiceRoomStore.fluxerVoice.isMesh(guildId, channelId)
					: Promise.resolve(true);
		}
		if (join.facts === null && (await this.declinesWithoutFacts(join))) {
			countRefusal(join, {reason: 'not_capable'});
			throw new FeatureTemporarilyDisabledError();
		}
		const plan = this.planFluxerVoice(join);
		const decision = await this.decideEngine(join, plan);
		if ('decline' in decision) {
			return this.declineFluxerVoice(join, decision.decline, refusalOf(decision));
		}
		if (decision.engine === 'fluxer_voice') {
			if (guildId !== undefined && !canUserAccessNsfwContent(user) && (await this.isAgeRestricted(channel, guild))) {
				throw new NsfwContentAgeRestrictedError();
			}
			const granted = await this.grantFluxerVoice(join, decision.basis, plan, {mute, deaf, ...voicePermissions});
			const fallsBackToP2p =
				join.facts?.roomEngine === 'empty' &&
				join.p2pDecision.kind === 'granted' &&
				'declineReason' in granted &&
				granted.declineReason === 'engine_unavailable';
			if (!fallsBackToP2p) return granted;
			countFluxerVoiceP2pFallback(roomKind(join));
		}
		const {p2pDecision} = join;
		if (p2pDecision.kind === 'channel_full') {
			this.countOldGateway(join, 'p2p');
			return {p2p: false, declineReason: 'channel_full'};
		}
		if (p2pDecision.kind === 'granted') {
			this.countOldGateway(join, 'p2p');
			const stunUrls = Config.voice.p2pStunUrls;
			return {
				p2p: true,
				connectionId: providedConnectionId || generateConnectionId(),
				iceServers: stunUrls?.length ? [{urls: stunUrls}] : [],
				maxParticipants: p2pDecision.maxParticipants,
			};
		}
		if (join.config.enabled && !this.voiceAvailabilityService.hasLiveKitServers()) {
			return {fluxerVoice: false, declineReason: 'not_configured'};
		}
		this.countOldGateway(join, 'livekit');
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
			.getLiveKitRegions(context)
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
			await this.voiceRoomStore.fluxerVoice.delete(guildId, channelId);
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

	async getStreamToken(params: StreamTokenParams): Promise<{token: string; endpoint: string}> {
		const {streamKey, rtcServerId, guildId, channelId, userId, connectionId, role, regionId, serverId} = params;
		const parsed = parseStreamKey(streamKey);
		if (
			parsed?.format !== 'owner' ||
			parsed.channelId !== channelId.toString() ||
			parsed.guildId !== guildId?.toString() ||
			(parsed.ownerId === userId.toString()) !== (role === 'publisher')
		) {
			throw new InvalidStreamKeyFormatError();
		}
		if (serverId === undefined || !isFluxerVoiceConnectionId(connectionId)) {
			throw new FeatureTemporarilyDisabledError();
		}
		if (guildId !== undefined && (await this.voiceRoomStore.fluxerVoice.isMesh(guildId, channelId))) {
			throw new FeatureTemporarilyDisabledError();
		}
		const user = await this.userRepository.findUnique(userId);
		if (!user) {
			throw new UnknownUserError();
		}
		const guild = guildId === undefined ? null : await this.guildRepository.findUnique(guildId);
		if (guildId !== undefined && !canUserAccessNsfwContent(user)) {
			const channel = await this.channelRepository.channelData.findUnique(channelId);
			if (!channel) throw new UnknownChannelError();
			if (await this.isAgeRestricted(channel, guild)) throw new NsfwContentAgeRestrictedError();
		}
		const guildFeatures = guild?.features;
		const placed = await this.placeStream(guildId, channelId, parsed.ownerId, {regionId, serverId});
		void recordVoiceOpsStreamServer(connectionId, placed.serverId);
		return this.fluxerVoice.tokens.createToken({
			userId,
			guildId,
			channelId,
			connectionId,
			tokenNonce: crypto.randomUUID(),
			regionId: placed.regionId,
			serverId: placed.serverId,
			mute: false,
			deaf: false,
			grants: {
				speak: false,
				video: false,
				stream: role === 'publisher',
				subscribe: role === 'viewer',
				prioritySpeaker: false,
			},
			mediaCaps: this.resolveMediaCaps(user, guildFeatures),
			stream: {key: streamKey, rtcServerId},
			...(params.authorizedUs !== undefined && {authorizedUs: params.authorizedUs}),
		});
	}

	private async placeStream(
		guildId: GuildID | undefined,
		channelId: ChannelID,
		ownerId: string,
		hinted: {regionId: string; serverId: string},
	): Promise<{regionId: string; serverId: string}> {
		if (this.keepsStreams(hinted)) return hinted;
		const server = this.voiceAvailabilityService.fluxerVoiceServer(hinted.regionId, hinted.serverId);
		const down = server === null || this.voiceAvailabilityService.isServerDown(server);
		const home = await this.voiceRoomStore.fluxerVoice.get(guildId, channelId);
		if (
			home !== null &&
			this.keepsStreams(home) &&
			(!down || (await this.ownerCallOn(guildId, channelId, ownerId, home)))
		) {
			return {regionId: home.regionId, serverId: home.serverId};
		}
		if (down) throw new FeatureTemporarilyDisabledError();
		return hinted;
	}

	private async ownerCallOn(
		guildId: GuildID | undefined,
		channelId: ChannelID,
		ownerId: string,
		node: {regionId: string; serverId: string},
	): Promise<boolean> {
		const listed = await this.liveKitService.listParticipants({
			...(guildId !== undefined && {guildId}),
			channelId,
			regionId: node.regionId,
			serverId: node.serverId,
		});
		return (
			listed.status === 'ok' &&
			listed.participants.some((participant) => participant.identity.startsWith(`user_${ownerId}_`))
		);
	}

	private keepsStreams(node: {regionId: string; serverId: string}): boolean {
		const server = this.voiceAvailabilityService.fluxerVoiceServer(node.regionId, node.serverId);
		return (
			server !== null &&
			!server.draining &&
			!this.voiceAvailabilityService.isServerDown(server) &&
			voiceOpsRuntime()?.operatorDraining(server) !== true
		);
	}

	async closeStreamConnection(params: StreamCloseParams): Promise<void> {
		const {streamKey, rtcServerId, guildId, channelId, userId, connectionId, regionId, serverId} = params;
		const parsed = parseStreamKey(streamKey);
		if (
			parsed?.format !== 'owner' ||
			parsed.channelId !== channelId.toString() ||
			parsed.guildId !== guildId?.toString()
		) {
			throw new InvalidStreamKeyFormatError();
		}
		if (!isFluxerVoiceConnectionId(connectionId)) {
			return;
		}
		const roomName = streamRoomName(rtcServerId);
		const identity = voiceParticipantIdentity(userId, connectionId);
		const hosts = await this.streamHosts(guildId, channelId, serverId === undefined ? null : {regionId, serverId});
		await Promise.all(
			hosts.map((host) =>
				this.liveKitService.removeParticipant({
					...host,
					roomName,
					identity,
					...(params.decidedUs !== undefined && {decidedUs: params.decidedUs}),
				}),
			),
		);
	}

	private async streamHosts(
		guildId: GuildID | undefined,
		channelId: ChannelID,
		hinted: VoiceOpsNodeRefLike | null,
	): Promise<Array<VoiceOpsNodeRefLike>> {
		const home = await this.voiceRoomStore.fluxerVoice.get(guildId, channelId).catch((error: unknown) => {
			Logger.warn({guildId, channelId, error}, 'fluxer_voice stream close could not read the call room home');
			return null;
		});
		const placeable = [hinted, home].filter(
			(node): node is VoiceOpsNodeRefLike => node !== null && this.liveKitService.isFluxerVoiceServer(node),
		);
		return uniqueStageNodes([...placeable, ...this.fluxerVoiceFanOutTargets()]).map(({regionId, serverId}) => ({
			regionId,
			serverId,
		}));
	}

	async getStageListenerTokens(params: {
		guildId: GuildID;
		channelId: ChannelID;
		requests: ReadonlyArray<StageListenerTokenRequest>;
		roomEngine?: StageRoomEngine;
	}): Promise<Array<StageListenerTokenResult>> {
		const {guildId, channelId, requests} = params;
		const fail = (error: StageListenerTokenError) =>
			requests.map((request) => ({connection_id: request.connectionId, error}));
		const channel = await this.channelRepository.channelData.findUnique(channelId);
		if (!channel || channel.type !== ChannelTypes.GUILD_STAGE_VOICE || channel.guildId !== guildId) {
			return fail('not_stage');
		}
		const guild = await this.guildRepository.findUnique(guildId);
		const guildFeatures = guild?.features;
		if (!guildHasStageChannels(guildFeatures)) {
			return fail('not_stage');
		}
		const engine = await this.stageListenerEngine(guildId, channel, guildFeatures, params.roomEngine);
		if (engine === 'refused') {
			countOldGatewayRequest('declined');
			return requests.map((request) => {
				countFluxerVoiceRefusal({reason: 'unavailable'}, guildId.toString(), 'guild');
				return {connection_id: request.connectionId, error: 'engine_unavailable'};
			});
		}
		if (engine !== 'livekit') {
			return this.grantFluxerVoiceListeners({
				guildId,
				channelId,
				channel,
				guildFeatures,
				requests,
				basis: engine,
				ageRestricted: await this.isAgeRestricted(channel, guild),
			});
		}
		if (!this.stageRoomAssigner) {
			return fail('no_server');
		}
		const {denied} = await this.admitStageListeners(requests, channel, guildId, false);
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

	private async isAgeRestricted(channel: Channel, guild: Guild | null): Promise<boolean> {
		if (!guild) return false;
		const guildView = guildToContentWarningView(guild);
		if (guildView.nsfw) return true;
		const parent =
			channel.nsfwOverride === null && channel.parentId !== null
				? await this.channelRepository.channelData.findUnique(channel.parentId)
				: null;
		return computeEffectiveChannelNsfw(
			channelToContentWarningView(channel),
			parent ? channelToContentWarningView(parent) : null,
			guildView,
		);
	}

	private async stageListenerEngine(
		guildId: GuildID,
		channel: Channel,
		guildFeatures: ReadonlySet<string> | undefined,
		gatewayEngine: StageRoomEngine | undefined,
	): Promise<'livekit' | 'refused' | FluxerVoiceBasis> {
		if (gatewayEngine === undefined) {
			const affinity = await this.voiceRoomStore.fluxerVoice.get(guildId, channel.id);
			const running = affinity !== null || (await this.stageRoomEngine(guildId, channel.id)) === 'fluxer_voice';
			return running ? 'refused' : 'livekit';
		}
		const roomEngine = gatewayEngine === 'empty' ? await this.stageRoomEngine(guildId, channel.id) : gatewayEngine;
		if (roomEngine === 'other') return 'livekit';
		if (roomEngine === 'fluxer_voice') return 'follow';
		const config = await this.instanceConfigRepository.getFluxerVoiceConfig();
		if (!config.enabled || channel.rtcP2p) return 'livekit';
		return stageEnrolmentBasis(guildFeatures, this.voiceAvailabilityService.hasLiveKitServers()) ?? 'livekit';
	}

	private async admitStageListeners(
		requests: ReadonlyArray<StageListenerTokenRequest>,
		channel: Channel,
		guildId: GuildID,
		ageRestricted: boolean,
	): Promise<{users: Map<UserID, User>; denied: Map<string, StageListenerTokenError>}> {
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
			if (ageRestricted && !canUserAccessNsfwContent(user)) {
				denied.set(request.connectionId, 'age_restricted');
				continue;
			}
			if (canReachOthers(user)) continue;
			try {
				await this.assertVoiceReach(user, channel.type, guildId);
			} catch (error) {
				denied.set(request.connectionId, tierDenial(error));
			}
		}
		return {users, denied};
	}

	private async grantFluxerVoiceListeners(input: {
		guildId: GuildID;
		channelId: ChannelID;
		channel: Channel;
		guildFeatures: ReadonlySet<string> | undefined;
		requests: ReadonlyArray<StageListenerTokenRequest>;
		basis: FluxerVoiceBasis;
		ageRestricted: boolean;
	}): Promise<Array<StageListenerTokenResult>> {
		const {guildId, channelId, channel, guildFeatures, requests, basis, ageRestricted} = input;
		const guildKey = guildId.toString();
		const room = voiceRoomName(guildId, channelId);
		const {users, denied} = await this.admitStageListeners(requests, channel, guildId, ageRestricted);
		for (const request of requests) {
			if (denied.has(request.connectionId) || request.fluxerVoiceCapable === true) continue;
			denied.set(request.connectionId, 'engine_unsupported');
			countFluxerVoiceRefusal({reason: 'not_capable'}, guildKey, 'guild');
		}
		const admitted = requests.filter((request) => !denied.has(request.connectionId));
		const stage = this.stage;
		if (stage !== null) await this.confirmHeldServers(admitted);
		const placements =
			stage === null || admitted.length === 0
				? []
				: await stage.placeListeners(
						room,
						admitted.map((request) => ({
							key: request.connectionId,
							regionPreference: request.region ?? channel.rtcRegion ?? null,
							...(request.latitude !== undefined && {latitude: request.latitude}),
							...(request.longitude !== undefined && {longitude: request.longitude}),
						})),
						resolveStageChannelBitrate(channel.bitrate),
					);
		const placedByKey = new Map(placements.map((placement) => [placement.key, placement]));
		const config = await this.instanceConfigRepository.getFluxerVoiceConfig();
		const minted = new Set<string>();
		const records: Array<VoiceOpsGrantInputs> = [];
		const unused = new Map<string, number>();
		const results: Array<StageListenerTokenResult> = [];
		for (const request of requests) {
			const deniedReason = denied.get(request.connectionId);
			if (deniedReason !== undefined) {
				results.push({connection_id: request.connectionId, error: deniedReason});
				continue;
			}
			const placement = placedByKey.get(request.connectionId);
			const user = users.get(request.userId);
			if (placement?.status !== 'placed' || user === undefined) {
				countFluxerVoiceRefusal({reason: 'unavailable'}, guildKey, 'guild');
				results.push({connection_id: request.connectionId, error: 'engine_unavailable'});
				continue;
			}
			const {server, regionId} = placement;
			const tokenInputs = {
				userId: request.userId,
				guildId,
				channelId,
				connectionId: request.connectionId,
				tokenNonce: request.nonce,
				mute: false,
				deaf: request.deaf,
				grants: STAGE_LISTENER_GRANTS,
				mediaCaps: this.resolveMediaCaps(user, guildFeatures),
				stageRole: StageParticipantRoles.AUDIENCE,
			};
			let token: {token: string; endpoint: string};
			try {
				token = this.fluxerVoice.tokens.createToken({
					...tokenInputs,
					regionId,
					serverId: server.serverId,
					mig: {kind: 'join'},
				});
			} catch (error) {
				Logger.warn({error, guildId, channelId, connectionId: request.connectionId}, 'Stage listener token failed');
				results.push({connection_id: request.connectionId, error: 'token_failed'});
				unused.set(server.serverId, (unused.get(server.serverId) ?? 0) + 1);
				continue;
			}
			minted.add(server.serverId);
			const nativeDesktop = isNativeDesktopUser(config, request.userId.toString(), request.clientOs ?? 'other');
			records.push({...tokenInputs, nativeDesktop, server: {regionId, serverId: server.serverId}});
			countFluxerVoiceGrant(basis, 'guild');
			if (nativeDesktop) countFluxerVoiceNativeDesktopGrant(request.clientOs ?? 'other');
			const mediaTransport = stage?.mediaTransport(server) ?? null;
			results.push({
				connection_id: request.connectionId,
				fluxer_voice: true,
				token: token.token,
				endpoint: token.endpoint,
				token_nonce: request.nonce,
				region_id: regionId,
				server_id: server.serverId,
				...(nativeDesktop && {native_desktop: true as const}),
				...(mediaTransport !== null && {media_transport: mediaTransport}),
			});
		}
		for (const serverId of minted) {
			await this.voiceRoomStore.fluxerVoice.recordGrant(guildId, channelId, serverId);
		}
		await mapWithConcurrency(records, STAGE_LISTENER_CONCURRENCY, (record) => recordVoiceOpsGrant(record));
		if (unused.size > 0) await stage?.releasePlaces(room, unused);
		return results;
	}

	private async confirmHeldServers(requests: ReadonlyArray<StageListenerTokenRequest>): Promise<void> {
		const held = new Map<string, VoiceServerRecord>();
		for (const {heldServer} of requests) {
			if (heldServer === undefined) continue;
			const server = this.voiceAvailabilityService.fluxerVoiceServer(heldServer.regionId, heldServer.serverId);
			if (server !== null) held.set(`${server.regionId}\u0000${server.serverId}`, server);
		}
		await Promise.all([...held.values()].map((server) => this.voiceAvailabilityService.confirmServerUp(server)));
	}

	async removeStageListeners(params: {
		guildId: GuildID;
		channelId: ChannelID;
		listeners: ReadonlyArray<StageListenerRemoval>;
		reason?: VoiceParticipantDisconnectReason;
	}): Promise<void> {
		const {guildId, channelId, listeners, reason} = params;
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
					...(listener.tokenNonce !== undefined && {tokenNonce: listener.tokenNonce}),
				},
			];
		});
		await mapWithConcurrency(connected, STAGE_LISTENER_CONCURRENCY, (ref) =>
			this.liveKitService.removeParticipant(ref, reason),
		);
		const liveKitServers = new Set(
			this.liveKitService.listLiveKitServers().map((server) => `${server.regionId}|${server.serverId}`),
		);
		const placed = listeners.filter(
			(listener) =>
				listener.tokenNonce === undefined &&
				(listener.regionId === null ||
					listener.serverId === null ||
					liveKitServers.has(`${listener.regionId}|${listener.serverId}`)),
		);
		if (placed.length === 0) return;
		await this.stageRoomAssigner?.release(
			channelId,
			placed.map((listener) => listener.connectionId),
		);
	}

	private async declinesWithoutFacts(join: FluxerVoiceJoin): Promise<boolean> {
		const {guildId, channelId} = join.placementRequest;
		const affinity = await this.voiceRoomStore.fluxerVoice.get(guildId, channelId);
		if (affinity === null || (await this.releaseAbandonedAffinity(join, affinity))) return false;
		if (!isCallRegionRetoken(join.params)) countOldGatewayRequest('declined');
		return true;
	}

	private async releaseAbandonedAffinity(join: FluxerVoiceJoin, affinity: FluxerVoiceAffinity): Promise<boolean> {
		const {guildId, channelId} = join.placementRequest;
		if (await this.voiceRoomStore.fluxerVoice.isConnecting(voiceRoomName(guildId, channelId), affinity.serverId)) {
			return false;
		}
		const listed = await this.liveKitService.listParticipants({
			guildId,
			channelId,
			regionId: affinity.regionId,
			serverId: affinity.serverId,
			backend: 'fluxer_voice',
		});
		const abandoned = listed.status === 'ok' ? listed.participants.length === 0 : listed.serverMissing === true;
		if (abandoned) await this.voiceRoomStore.fluxerVoice.release(guildId, channelId, affinity);
		return abandoned;
	}

	private countOldGateway(join: FluxerVoiceJoin, outcome: Exclude<OldGatewayOutcome, 'declined'>): void {
		if (join.facts === null && join.config.enabled && !isCallRegionRetoken(join.params)) {
			countOldGatewayRequest(outcome);
		}
	}

	private planFluxerVoice({facts, config, placementRequest}: FluxerVoiceJoin): FluxerVoicePlan | null {
		if (facts?.capable !== true) return null;
		const roomRunning = facts.roomEngine === 'fluxer_voice';
		if (!roomRunning && !(facts.roomEngine === 'empty' && config.enabled)) return null;
		return this.fluxerVoice.placement.plan(placementRequest, roomRunning);
	}

	private decideEngine(join: FluxerVoiceJoin, plan: FluxerVoicePlan | null): Promise<VoiceEngineDecision> {
		const {facts, config, channel, p2pDecision} = join;
		return decideVoiceEngine({
			facts,
			config,
			channel: {
				type: channel.type,
				guildId: channel.guildId?.toString() ?? null,
				rtcP2p: channel.rtcP2p,
				recipientIds: [...channel.recipientIds].map((id) => id.toString()),
			},
			guildFeatures: join.guildFeatures,
			liveKitServers: () => this.voiceAvailabilityService.hasLiveKitServers(),
			userId: join.user.id.toString(),
			p2pRequested: join.params.p2p === true,
			p2pGrantable: () => p2pDecision.kind === 'granted',
			available: async () => (await plan?.available()) ?? false,
			roomHardMax: async () => (await plan?.roomHardMax()) ?? null,
			daveMembersCeiling: async () => (await plan?.daveMembersCeiling()) ?? null,
			forced: {isForcedGuild, isForcedUser},
			mesh: {
				enabled: this.meshEnabledFor(join),
				consented: join.params.p2p === true && join.params.p2pConsent === true,
				native: () => this.nativeDesktopFor(join, join.params.connectionId ?? ''),
				roomMesh: () =>
					this.voiceRoomStore.fluxerVoice.isMesh(join.placementRequest.guildId, join.placementRequest.channelId),
				p2pChannelFull: () => p2pDecision.kind === 'channel_full',
				p2pGranted: () => p2pDecision.kind === 'granted',
			},
		});
	}

	private meshEnabledFor({config, channel, guildFeatures}: FluxerVoiceJoin): boolean {
		const guildId = channel.guildId?.toString();
		if (guildId === undefined || !isDirectMeshOn(config)) return false;
		if (
			!channel.rtcP2p ||
			!isVoiceCapableChannelType(channel.type) ||
			channel.type === ChannelTypes.GUILD_STAGE_VOICE
		) {
			return false;
		}
		return (
			guildFeatures.has(GuildFeatures.FLUXER_VOICE) || (config.scope_guild_voice && isForcedGuild(config, guildId))
		);
	}

	private declineFluxerVoice(
		join: FluxerVoiceJoin,
		declineReason: VoiceEngineDeclineReason,
		refusal: FluxerVoiceRefusal,
	): FluxerVoiceDecline {
		countRefusal(join, refusal);
		return {fluxerVoice: false, declineReason};
	}

	private async grantFluxerVoice(
		join: FluxerVoiceJoin,
		basis: FluxerVoiceBasis,
		plan: FluxerVoicePlan | null,
		state: {mute: boolean; deaf: boolean} & VoicePermissions,
	): Promise<FluxerVoiceGrant | FluxerVoiceDecline> {
		const {params, placementRequest} = join;
		const {guildId, channelId} = placementRequest;
		const stageRole = isStageJoin(join) ? StageParticipantRoles.SPEAKER : undefined;
		const placed = stageRole === undefined ? ((await plan?.place()) ?? null) : await this.placeStageSpeaker(join, plan);
		if (placed === null) {
			return this.declineFluxerVoice(join, 'engine_unavailable', {reason: 'unavailable'});
		}
		if (placed.nodeFull) {
			return this.declineFluxerVoice(join, 'engine_unavailable', {reason: 'room_full', limit: 'node_sessions'});
		}
		const {regionId} = placed;
		const {serverId} = placed.server;
		const providedConnectionId = params.connectionId;
		const connectionId =
			providedConnectionId !== undefined && isFluxerVoiceConnectionId(providedConnectionId)
				? providedConnectionId
				: generateConnectionId();
		const tokenNonce = params.tokenNonce ?? crypto.randomUUID();
		const prioritySpeaker = await this.prioritySpeakerOf(join);
		const qos = await this.resolveQos(join, placed.server);
		const nativeDesktop = await this.nativeDesktopFor(join, connectionId);
		const direct = await this.directClaimFor(join, basis, nativeDesktop);
		const tokenInputs = {
			userId: params.userId,
			guildId,
			channelId,
			connectionId,
			tokenNonce,
			mute: state.mute,
			deaf: state.deaf,
			grants: {
				speak: state.canSpeak,
				stream: state.canStream,
				video: state.canVideo,
				subscribe: true,
				prioritySpeaker,
			},
			mediaCaps:
				qos?.mediaCaps ?? this.resolveMediaCaps(join.user, guildId === undefined ? undefined : join.guildFeatures),
			...(qos?.claim != null && {qos: qos.claim}),
			...(stageRole !== undefined && {stageRole}),
			...(direct !== undefined && {direct}),
		};
		const others = join.facts?.roomConnections;
		const rejoinSize =
			guildId !== undefined &&
			stageRole === undefined &&
			providedConnectionId === connectionId &&
			join.facts?.roomEngine === 'fluxer_voice' &&
			join.facts.joinerUserPresent === false &&
			others !== undefined &&
			Number.isSafeInteger(others) &&
			others >= 1 &&
			others + 1 < DAVE_KEY_PACKAGE_BATCH_SIZE &&
			join.facts.roomUsers === others
				? others + 1
				: undefined;
		const {token, endpoint} = this.fluxerVoice.tokens.createToken({
			...tokenInputs,
			...(rejoinSize !== undefined && {rejoinSize}),
			regionId,
			serverId,
			mig: {kind: 'join'},
		});
		await this.voiceRoomStore.fluxerVoice.recordGrant(guildId, channelId, serverId);
		if (guildId !== undefined && join.facts?.roomEngine === 'empty') {
			await this.voiceRoomStore.fluxerVoice.recordMode(guildId, channelId, direct?.mesh === true);
		}
		await recordVoiceOpsGrant({
			...tokenInputs,
			nativeDesktop,
			server: {regionId, serverId},
		});
		countFluxerVoiceGrant(basis, roomKind(join));
		const grant: FluxerVoiceGrant = {
			fluxerVoice: true,
			token,
			endpoint,
			connectionId,
			tokenNonce,
			regionId,
			serverId,
			...(placed.mediaTransport === null ? {} : {mediaTransport: placed.mediaTransport}),
		};
		if (!nativeDesktop) return grant;
		countFluxerVoiceNativeDesktopGrant(params.clientOs ?? 'other');
		return {...grant, nativeDesktop: true};
	}

	private async placeStageSpeaker(
		join: FluxerVoiceJoin,
		plan: FluxerVoicePlan | null,
	): Promise<FluxerVoicePlacementResult | null> {
		const {guildId, channelId} = join.placementRequest;
		const stage = this.stage;
		if (stage === null) return (await plan?.place()) ?? null;
		const room = voiceRoomName(guildId, channelId);
		const rootServer = async () => {
			const root = (await stage.treeNodes(room))[0];
			if (root === undefined) return undefined;
			const up = this.voiceAvailabilityService.listUpFluxerVoiceServers();
			return up.find((server) => server.regionId === root.regionId && server.serverId === root.serverId) ?? null;
		};
		let server = await rootServer();
		if (server) {
			await this.voiceAvailabilityService.confirmServerUp(server);
			server = await rootServer();
		}
		if (server === null) {
			await stage.replaceDeadRoot(room);
			server = await rootServer();
		}
		if (server === undefined) return (await plan?.place()) ?? null;
		if (server === null) return null;
		return {
			server,
			regionId: server.regionId,
			nodeFull: false,
			roomHardMax: null,
			mediaTransport: stage.mediaTransport(server),
		};
	}

	private async stageEngineFacts(
		guildId: GuildID,
		channelId: ChannelID,
		facts: VoiceEngineFacts | null,
	): Promise<VoiceEngineFacts | null> {
		if (facts === null || facts.roomEngine !== 'empty') return facts;
		return {...facts, roomEngine: await this.stageRoomEngine(guildId, channelId)};
	}

	private async stageRoomEngine(guildId: GuildID, channelId: ChannelID): Promise<StageRoomEngine> {
		const room = voiceRoomName(guildId, channelId);
		if (this.stage !== null && (await this.stage.treeNodes(room)).length > 0) {
			return 'fluxer_voice';
		}
		const liveKitRooms = (await this.stageRoomAssigner?.listRooms(channelId)) ?? [];
		return liveKitRooms.some((stageRoom) => stageRoom.count > 0) ? 'other' : 'empty';
	}

	private async nativeDesktopFor(join: FluxerVoiceJoin, connectionId: string): Promise<boolean> {
		const {params, config} = join;
		if (params.clientOs === undefined && params.connectionId === connectionId) {
			const previous = await voiceOpsNativeDesktopOf(connectionId);
			if (previous !== null) return previous && config.desktop_native.enabled;
		}
		return isNativeDesktopUser(config, params.userId.toString(), params.clientOs ?? 'other');
	}

	private async resolveQos(join: FluxerVoiceJoin, server: VoiceServerRecord): Promise<VoiceQosJoinGrant | null> {
		const qos = this.fluxerVoice.qos;
		if (qos == null) return null;
		const {guildId, channelId} = join.placementRequest;
		try {
			return await qos.resolveJoin({
				user: join.user,
				guildId,
				channelId,
				guildFeatures: guildId === undefined ? new Set() : join.guildFeatures,
				channelBitrate: guildId === undefined ? null : join.channel.bitrate,
				server,
			});
		} catch (error) {
			Logger.warn(
				{error, channelId: channelId.toString()},
				'fluxer_voice qos resolve failed, joining with media caps only',
			);
			return null;
		}
	}

	private async prioritySpeakerOf({params, placementRequest}: FluxerVoiceJoin): Promise<boolean> {
		const {guildId, channelId} = placementRequest;
		if (guildId === undefined) return false;
		return (
			(await readPrioritySpeaker(this.fluxerVoice.permissions, {guildId, channelId, userId: params.userId})) ?? false
		);
	}

	private resolveMediaCaps(user: User, guildFeatures: ReadonlySet<string> | undefined): VoiceMediaCaps {
		const snapshot = this.fluxerVoice.limits.getConfigSnapshot();
		const ctx = createLimitMatchContext({user, guildFeatures});
		return resolveVoiceMediaCaps((key, fallback) => resolveLimitSafe(snapshot, ctx, key, fallback));
	}

	private async directClaimFor(
		join: FluxerVoiceJoin,
		basis: FluxerVoiceBasis,
		native: boolean,
	): Promise<FluxerVoiceDirectClaim | undefined> {
		const {config, channel, params, user} = join;
		if (params.p2pConsent === undefined) return undefined;
		const mesh = basis === 'mesh';
		const call = (channel.type === ChannelTypes.DM || channel.type === ChannelTypes.GROUP_DM) && !isStageJoin(join);
		const eligible = isDirectOn(config) && (mesh ? isDirectMeshOn(config) : call);
		const assigned = eligible && (await this.directP2pAssigned(user, params));
		const meshMax = join.p2pDecision.kind === 'granted' ? join.p2pDecision.maxParticipants : undefined;
		return {
			consent: params.p2pConsent,
			eligible,
			assigned,
			native,
			...(config.direct_relay_only && {relay_only: true}),
			...(mesh && {mesh: true}),
			...(mesh && meshMax !== undefined && {mesh_max: meshMax}),
			probe_ms: config.direct_probe_ms,
			attempts_max: config.direct_attempts_max,
		};
	}

	private async directP2pAssigned(user: User, params: GetVoiceTokenParams): Promise<boolean> {
		const config = await this.instanceConfigRepository.getVoiceP2pConfig();
		if (!config.enabled) return false;
		const targeting = await resolveExperimentTargeting(user, params.countryCode ?? null, [config]);
		return resolveVoiceP2pAssignment(config, user.id.toString(), targeting).enabled;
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

	async setDirectConsent(params: {
		userId: UserID;
		connectionId: string;
		consent: boolean;
		seq?: number;
	}): Promise<boolean> {
		if (!isFluxerVoiceConnectionId(params.connectionId)) return false;
		const server = await voiceOpsGrantServerOf(params.connectionId);
		if (server === null) return false;
		const delivered = await this.fluxerVoice.tokens.setDirectConsent(
			server,
			params.connectionId,
			params.consent,
			params.seq,
		);
		if (!delivered) {
			Logger.warn(
				{userId: params.userId.toString(), serverId: server.serverId},
				'fluxer_voice direct consent change did not reach the voice server',
			);
		}
		return delivered;
	}

	async updateParticipant(params: UpdateParticipantRequest): Promise<void> {
		const {guildId, channelId} = params;
		const servers = await this.roomServersWithStageTree(guildId, channelId);
		if (servers.length === 0) {
			await Promise.all(
				this.fluxerVoiceFanOutTargets().map(async (server) => {
					try {
						await this.updateUserConnections(params, server);
					} catch (error) {
						Logger.warn({guildId, channelId, ...server, error}, 'fluxer_voice participant update fan-out failed');
					}
				}),
			);
			return;
		}
		let failures = 0;
		for (const server of servers) {
			failures += await this.updateUserConnections(params, server);
		}
		if (failures > 0) {
			throw new Error(`Failed to update ${failures} voice participant connection(s)`);
		}
	}

	private async updateUserConnections(params: UpdateParticipantRequest, server: VoiceRoomServer): Promise<number> {
		const {guildId, channelId, userId, mute, deaf, canSpeak, canStream, canVideo, hidden, canPublishData} = params;
		const {regionId, serverId, backend} = server;
		const stageRole = backend === 'fluxer_voice' && params.stageRole !== undefined ? {stageRole: params.stageRole} : {};
		const result = await this.listRoomOnce({guildId, channelId, regionId, serverId, backend});
		if (result.status === 'error') {
			if (server.backend === 'fluxer_voice' && result.errorCode === 'not_found') return 0;
			Logger.error(
				{errorCode: result.errorCode, guildId, channelId},
				'Failed to list participants for self mute/deaf update',
			);
			if (result.serverMissing) return 0;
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
							regionId,
							serverId,
							backend,
							mute,
							deaf,
							canSpeak,
							canStream,
							canVideo,
							hidden,
							canPublishData,
							...stageRole,
						});
					} catch (error) {
						Logger.error(
							{
								identity: participant.identity,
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
							'Failed to update participant',
						);
						failures += 1;
					}
				}
			}
		}
		return failures;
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
		stageRole?: StageParticipantRole;
	}): Promise<void> {
		const {guildId, channelId, room, regionId, serverId, stageRole, ...update} = params;
		if (room != null && (guildId === undefined || !isChannelRoom(guildId, channelId, room))) {
			return;
		}
		if (
			stageRole !== undefined &&
			guildId !== undefined &&
			(await this.updateFluxerVoiceStageConnection({
				...update,
				guildId,
				channelId,
				stageRole,
				target: regionId != null && serverId != null ? {regionId, serverId} : null,
			}))
		) {
			return;
		}
		const roomName = room != null ? {roomName: room} : {};
		if (regionId != null && serverId != null) {
			await this.liveKitService.updateParticipant({...update, guildId, channelId, regionId, serverId, ...roomName});
			return;
		}
		const servers = await this.voiceRoomStore.resolveRoomServers(guildId, channelId);
		if (servers.length === 0) {
			await Promise.all(
				this.fluxerVoiceFanOutTargets().map(async (target) => {
					try {
						await this.liveKitService.updateParticipant({
							...update,
							guildId,
							channelId,
							regionId: target.regionId,
							serverId: target.serverId,
							...(stageRole !== undefined && {stageRole}),
						});
					} catch (error) {
						Logger.warn(
							{guildId, channelId, regionId: target.regionId, serverId: target.serverId, error},
							'fluxer_voice permission update fan-out failed',
						);
					}
				}),
			);
			return;
		}
		await Promise.all(
			servers.map((target) =>
				this.liveKitService.updateParticipant({
					...update,
					guildId,
					channelId,
					regionId: target.regionId,
					serverId: target.serverId,
					backend: target.backend,
					...roomName,
					...(target.backend === 'fluxer_voice' && stageRole !== undefined && {stageRole}),
				}),
			),
		);
	}

	private async updateFluxerVoiceStageConnection(params: {
		guildId: GuildID;
		channelId: ChannelID;
		userId: UserID;
		connectionId: string;
		deaf: boolean;
		canSpeak: boolean;
		canStream: boolean;
		canVideo: boolean;
		mute?: boolean;
		stageRole: StageParticipantRole;
		target: {regionId: string; serverId: string} | null;
	}): Promise<boolean> {
		const stage = this.stage;
		if (stage === null) return false;
		const {guildId, channelId, connectionId, stageRole, target, ...update} = params;
		const known = await stage.connection(connectionId, channelId);
		const explicit = target !== null && this.liveKitService.isFluxerVoiceServer(target) ? target : null;
		if (known === null && explicit === null && target !== null) return false;
		const room = voiceRoomName(guildId, channelId);
		const direct = uniqueStageNodes([known?.owner ?? null, explicit]);
		const tree = direct.length === 0 ? await stage.treeNodes(room) : null;
		if (known === null && tree?.length === 0) return false;
		const publish = {speak: update.canSpeak, video: update.canVideo, stream: update.canStream};
		if (known !== null) await stage.noteRole(connectionId, channelId, stageRole, publish);
		const send = (node: VoiceOpsNodeRefLike) =>
			this.liveKitService.updateParticipantOutcome({
				...update,
				guildId,
				channelId,
				connectionId,
				regionId: node.regionId,
				serverId: node.serverId,
				backend: 'fluxer_voice',
				stageRole,
			});
		let reached: VoiceOpsNodeRefLike | null = null;
		for (const node of direct) {
			if ((await send(node)) === 'updated') {
				reached = node;
				break;
			}
		}
		if (reached === null) {
			const rest = (tree ?? (await stage.treeNodes(room))).filter(
				(node) => !direct.some((other) => sameStageNode(node, other)),
			);
			const answered = await Promise.all(
				rest.map(async (node) => {
					try {
						return (await send(node)) === 'updated' ? node : null;
					} catch (error) {
						Logger.warn({guildId, channelId, ...node, error}, 'fluxer_voice stage role fan-out failed');
						return null;
					}
				}),
			);
			reached = answered.find((node) => node !== null) ?? null;
		}
		if (known === null || reached === null) return true;
		if (known.owner === null || !sameStageNode(known.owner, reached))
			await stage.noteOwner(connectionId, channelId, reached);
		if (stageRole !== StageParticipantRoles.SPEAKER) return true;
		const qos = await this.stageSpeakerQos({
			guildId,
			channelId,
			userId: update.userId,
			connectionId,
			room,
			node: reached,
		});
		if (qos !== null) await stage.noteRole(connectionId, channelId, stageRole, publish, qos);
		return true;
	}

	private async stageSpeakerQos(params: {
		guildId: GuildID;
		channelId: ChannelID;
		userId: UserID;
		connectionId: string;
		room: string;
		node: VoiceOpsNodeRefLike;
	}): Promise<VoiceOpsStageQos | null> {
		const qos = this.fluxerVoice.qos;
		if (qos == null) return null;
		const {guildId, channelId, userId, connectionId, room, node} = params;
		const [user, guild, channel] = await Promise.all([
			this.userRepository.findUnique(userId),
			this.guildRepository.findUnique(guildId),
			this.channelRepository.channelData.findUnique(channelId),
		]);
		if (!user || !channel) return null;
		try {
			const grant = await qos.resolveJoin({
				user,
				guildId,
				channelId,
				guildFeatures: guild?.features ?? new Set(),
				channelBitrate: channel.bitrate,
				server: node,
			});
			const ref = {regionId: node.regionId, serverId: node.serverId, room};
			await qos.roomIndex.joined(ref, userId, voiceParticipantIdentity(userId, connectionId), guildId);
			await qos.enqueue({kind: 'session', ...ref, userId: userId.toString()});
			return {mediaCaps: grant.mediaCaps, claim: grant.claim};
		} catch (error) {
			Logger.warn({error, channelId: channelId.toString()}, 'fluxer_voice qos for a promoted stage speaker failed');
			return null;
		}
	}

	private async roomServersWithStageTree(
		guildId: GuildID | undefined,
		channelId: ChannelID,
	): Promise<Array<VoiceRoomServer>> {
		const servers = await this.voiceRoomStore.resolveRoomServers(guildId, channelId);
		const stage = this.stage;
		if (guildId === undefined || stage === null) return servers;
		const nodes = await stage.treeNodes(voiceRoomName(guildId, channelId));
		const extra = nodes.filter(
			(node) => !servers.some((server) => server.regionId === node.regionId && server.serverId === node.serverId),
		);
		return [...servers, ...extra.map((node): VoiceRoomServer => ({backend: 'fluxer_voice', ...node}))];
	}

	async disconnectParticipant(params: {
		guildId?: GuildID;
		channelId: ChannelID;
		userId: UserID;
		connectionId: string;
		tokenNonce?: string;
		reason?: VoiceParticipantDisconnectReason;
	}): Promise<void> {
		const {guildId, channelId, userId, connectionId, tokenNonce, reason} = params;
		const servers = await this.roomServersWithStageTree(guildId, channelId);
		if (servers.length === 0) {
			disconnectInBackground(this.liveKitService, this.fluxerVoiceFanOutTargets(), params);
			await Promise.allSettled(
				this.liveKitService.listLiveKitServers().map((server) =>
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
		await Promise.all(
			servers.map(({regionId, serverId, backend}) =>
				this.liveKitService.disconnectParticipant({
					userId,
					guildId,
					channelId,
					connectionId,
					regionId,
					serverId,
					backend,
					...(backend === 'fluxer_voice' && tokenNonce !== undefined && {tokenNonce}),
					...(backend === 'fluxer_voice' && reason !== undefined && {reason}),
				}),
			),
		);
	}

	async connectionsHeld(params: {
		guildId: GuildID;
		connections: ReadonlyArray<{channelId: ChannelID; userId: UserID; connectionId: string}>;
	}): Promise<Array<{connection_id: string; present: boolean | null}>> {
		const {guildId, connections} = params;
		const channels = new Map<string, ChannelID>();
		for (const {channelId} of connections) channels.set(channelId.toString(), channelId);
		const listings = new Map<string, Array<ReadonlySet<string> | null> | null>();
		for (const [key, channelId] of channels) {
			listings.set(key, await this.channelIdentityListings(guildId, channelId));
		}
		return connections.map(({channelId, userId, connectionId}) => ({
			connection_id: connectionId,
			present: heldIn(listings.get(channelId.toString()) ?? null, voiceParticipantIdentity(userId, connectionId)),
		}));
	}

	private async channelIdentityListings(
		guildId: GuildID,
		channelId: ChannelID,
	): Promise<Array<ReadonlySet<string> | null> | null> {
		const servers = await this.roomServersWithStageTree(guildId, channelId);
		const targets = servers.length > 0 ? servers : this.fluxerVoiceFanOutTargets();
		if (targets.length === 0) return null;
		return await Promise.all(
			targets.map(async ({regionId, serverId, backend}): Promise<ReadonlySet<string> | null> => {
				const result = await this.listRoomOnce({guildId, channelId, regionId, serverId, backend}).catch(() => null);
				if (result === null) return null;
				if (result.status === 'ok') return new Set(result.participants.map(({identity}) => identity));
				return result.serverMissing === true || result.errorCode === 'not_found' ? new Set() : null;
			}),
		);
	}

	private get stage(): FluxerVoiceStageEngine | null {
		return this.fluxerVoice?.stage ?? null;
	}

	private fluxerVoiceFanOutTargets(): Array<VoiceRoomServer> {
		return this.voiceAvailabilityService
			.listUpFluxerVoiceServers()
			.map(({regionId, serverId}) => ({backend: 'fluxer_voice', regionId, serverId}));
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

function isCallRegionRetoken(params: GetVoiceTokenParams): boolean {
	return params.guildId === undefined && params.connectionId !== undefined;
}

function sameStageNode(left: VoiceOpsNodeRefLike, right: VoiceOpsNodeRefLike): boolean {
	return left.regionId === right.regionId && left.serverId === right.serverId;
}

function uniqueStageNodes(nodes: ReadonlyArray<VoiceOpsNodeRefLike | null>): Array<VoiceOpsNodeRefLike> {
	const unique: Array<VoiceOpsNodeRefLike> = [];
	for (const node of nodes) {
		if (node !== null && !unique.some((other) => sameStageNode(other, node))) unique.push(node);
	}
	return unique;
}

function isStageJoin(join: FluxerVoiceJoin): boolean {
	return join.placementRequest.guildId !== undefined && join.channel.type === ChannelTypes.GUILD_STAGE_VOICE;
}

function roomKind(join: FluxerVoiceJoin): FluxerVoiceRoomKind {
	return join.placementRequest.guildId === undefined ? 'call' : 'guild';
}

function countRefusal(join: FluxerVoiceJoin, refusal: FluxerVoiceRefusal): void {
	countFluxerVoiceRefusal(refusal, join.placementRequest.guildId?.toString() ?? null, roomKind(join));
}

function refusalOf(decision: Extract<VoiceEngineDecision, {decline: string}>): FluxerVoiceRefusal {
	if (decision.decline === 'channel_full') return {reason: 'room_full', limit: decision.limit};
	if (decision.decline === 'p2p_native_required') return {reason: 'native_required'};
	if (decision.decline === 'p2p_unavailable') return {reason: 'p2p_unavailable'};
	if (decision.decline === 'p2p_consent_required') return {reason: 'consent_required'};
	return decision.decline === 'engine_unsupported' ? {reason: 'not_capable'} : {reason: 'unavailable'};
}

function heldIn(listings: ReadonlyArray<ReadonlySet<string> | null> | null, identity: string): boolean | null {
	if (listings === null) return null;
	if (listings.some((listing) => listing?.has(identity) === true)) return true;
	return listings.every((listing) => listing !== null) ? false : null;
}

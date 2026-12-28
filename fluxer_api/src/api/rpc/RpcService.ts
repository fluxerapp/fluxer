// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, randomUUID} from 'node:crypto';
import {setTimeout as sleep} from 'node:timers/promises';
import type {ApiContext} from '@app/api/ApiContext';
import {SNOWFLAKE_REGEX} from '@app/api/attachment/AttachmentPublicUrl';
import * as AuthSession from '@app/api/auth/AuthSession';
import {visibleWebAuthnCredentials} from '@app/api/auth/services/PasskeyRelyingParty';
import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';
import {
	createChannelID,
	createGuildID,
	createMessageID,
	createUserID,
	userIdToChannelId,
	vanityCodeToInviteCode,
} from '@app/api/BrandedTypes';
import {isIpBlockExemptUser} from '@app/api/ban/IpBlockExemptEmails';
import {Config} from '@app/api/Config';
import {mapChannelToResponse} from '@app/api/channel/ChannelMappers';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {buildBroadcastMessageData} from '@app/api/channel/services/message/MessageGatewayDispatch';
import {
	ensurePersonalNotesChannelExists,
	personalNotesEnabled,
} from '@app/api/channel/services/PersonalNotesChannelRepair';
import {withThreadParentFieldsMany} from '@app/api/channel/services/thread/ThreadParentSettings';
import {
	listThreadMembersPage,
	loadForumUnreads,
	loadThreadCollectionRpcData,
	resolveThreadGateRpcData,
} from '@app/api/channel/services/thread/ThreadRpcData';
import {createNetworkBlockError, type NetworkBlock} from '@app/api/enforcement/NetworkBlockError';
import {getChannelThreadsConfig, isTainted, type ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import {hasExtensionUserData, withExtensionUserData} from '@app/api/extension/ExtensionUserData';
import {mapFavoriteItemToFavoriteMeme} from '@app/api/favorites/FavoriteItem';
import {getFavorites} from '@app/api/favorites/FavoritesModule';
import {
	mapGuildEmojiToResponse,
	mapGuildMemberToResponse,
	mapGuildRoleToResponse,
	mapGuildSoundboardSoundsToGatewayResponse,
	mapGuildStickerToResponse,
	mapGuildToGuildResponse,
} from '@app/api/guild/GuildModel';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {resolveGuildSoundboardSlots} from '@app/api/guild/services/content/ExpressionHelpers';
import {GuildMemberSearchIndexService} from '@app/api/guild/services/member/GuildMemberSearchIndexService';
import {enqueueEndGuildVisitsForCode} from '@app/api/guild/visits/GuildVisitLifecycle';
import {resolveSessionGuildVisits} from '@app/api/guild/visits/GuildVisitSession';
import {stripAnimationPrefix} from '@app/api/infrastructure/AssetEntitlementUtils';
import type {AvatarService} from '@app/api/infrastructure/AvatarService';
import type {DiscriminatorService} from '@app/api/infrastructure/DiscriminatorService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import type {PremiumStateReconciliationQueueService} from '@app/api/infrastructure/PremiumStateReconciliationQueueService';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import type {InstanceConfigRepository} from '@app/api/instance/InstanceConfigRepository';
import type {InviteRepository} from '@app/api/invite/InviteRepository';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {resolveLimitSafe} from '@app/api/limits/LimitConfigUtils';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import {getVoiceIdentityService} from '@app/api/middleware/ServiceSingletons';
import type {AuthSession as AuthSessionModel} from '@app/api/models/AuthSession';
import type {Channel} from '@app/api/models/Channel';
import type {Guild} from '@app/api/models/Guild';
import type {GuildMember} from '@app/api/models/GuildMember';
import type {GuildSticker} from '@app/api/models/GuildSticker';
import type {PushSubscription} from '@app/api/models/PushSubscription';
import type {ReadState} from '@app/api/models/ReadState';
import type {Relationship} from '@app/api/models/Relationship';
import type {User} from '@app/api/models/User';
import type {UserGuildSettings} from '@app/api/models/UserGuildSettings';
import {UserSettings} from '@app/api/models/UserSettings';
import type {WebAuthnCredential} from '@app/api/models/WebAuthnCredential';
import type {BotAuthService} from '@app/api/oauth/BotAuthService';
import {mapReadStateResponse} from '@app/api/read_state/ReadStateResponseMapper';
import type {ReadStateService} from '@app/api/read_state/ReadStateService';
import {visibleReadStates} from '@app/api/read_state/ReadStateVisibility';
import {RpcSessionStartService} from '@app/api/rpc/RpcSessionStartService';
import {
	createRpcTimingNode,
	RpcTimingRecorder,
	type RpcTimingSteps,
	startRpcTiming,
	timeRpcStep,
	timeRpcStepSync,
} from '@app/api/rpc/RpcTimings';
import type {StageService} from '@app/api/stage/StageService';
import {getAccountTier} from '@app/api/user/AccountTier';
import {isDateOfBirthEnforced} from '@app/api/user/DateOfBirth';
import {dedupePushDevices} from '@app/api/user/PushDeviceIdentity';
import {passBadgeSettingFields} from '@app/api/user/profile_badges/PremiumBadgeMasking';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {CustomStatusValidator} from '@app/api/user/services/CustomStatusValidator';
import {
	mapUserGuildSettingsForViewer,
	SYSTEM_USER_GUILD_SETTINGS_VIEW,
} from '@app/api/user/UserGuildSettingsThreadView';
import {isSignInRefused} from '@app/api/user/UserHelpers';
import {
	mapRelationshipToResponse,
	mapUserGuildSettingsToResponse,
	mapUserSettingsToResponse,
	mapUserToPrivateResponse,
	mapWebAuthnCredentialToResponse,
} from '@app/api/user/UserMappers';
import {canUserAccessNsfwContent, isMatureContentUnlocked} from '@app/api/utils/AgeUtils';
import {deriveDominantAvatarColor} from '@app/api/utils/AvatarColorUtils';
import {allSettledWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {calculateDistance, parseCoordinate} from '@app/api/utils/GeoUtils';
import {lookupGeoip} from '@app/api/utils/IpUtils';
import {fluxerVoiceEnabledNow} from '@app/api/voice/FluxerVoiceActivation';
import {recordVoiceOpsTokenRpcTiming, voiceOpsReplaceResult} from '@app/api/voice/ops/VoiceOpsHooks';
import {isSoundboardEnabled} from '@app/api/voice/soundboard/SoundboardSwitch';
import {
	isRegionPickable,
	type VoiceAccessContext,
	type VoiceAvailabilityService,
} from '@app/api/voice/VoiceAvailabilityService';
import type {VoiceEngineFacts} from '@app/api/voice/VoiceEngineDecision';
import type {VoiceService} from '@app/api/voice/VoiceService';
import type {WebhookRepository} from '@app/api/webhook/WebhookRepository';
import {ensureGuildThreadPermissionsSeeded} from '@app/api/worker/tasks/SeedThreadPermissions';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {AUTOMATIC_VOICE_REGION_ID, ChannelTypes, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import type {LimitKey} from '@fluxer/constants/src/LimitConfigMetadata';
import {MAX_PRIVATE_CHANNELS_PER_USER} from '@fluxer/constants/src/LimitConstants';
import {Locales} from '@fluxer/constants/src/Locales';
import {THREAD_ONLY_CHANNEL_TYPES} from '@fluxer/constants/src/ThreadConstants';
import {
	GroupDmAddPermissionFlags,
	IncomingCallFlags,
	UserFlags,
	UserPremiumTypes,
} from '@fluxer/constants/src/UserConstants';
import {RateLimitError} from '@fluxer/errors/src/domains/core/RateLimitError';
import {UnauthorizedError} from '@fluxer/errors/src/domains/core/UnauthorizedError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import {getSameIpDecisionKey} from '@fluxer/ip_utils/src/IpAddress';
import type {ChannelResponse} from '@fluxer/schema/src/domains/channel/ChannelSchemas';
import type {FavoritesStateResponse} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {VoiceStateResponse} from '@fluxer/schema/src/domains/gateway/GatewaySchemas';
import type {GuildMemberResponse} from '@fluxer/schema/src/domains/guild/GuildMemberSchemas';
import type {FavoriteMemeResponse} from '@fluxer/schema/src/domains/meme/MemeSchemas';
import type {
	PersistedVoiceState,
	RpcGuildCollectionType,
	RpcRequest,
	RpcResponse,
	RpcResponseGuildCollectionData,
	RpcResponseSessionData,
} from '@fluxer/schema/src/domains/rpc/RpcSchemas';
import type {RelationshipResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {IRateLimitService} from '@pkgs/rate_limit/src/IRateLimitService';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';
import {ms} from 'itty-time';
import sharp from 'sharp';
import {uint8ArrayToBase64} from 'uint8array-extras';

interface HandleRpcRequestParams {
	request: RpcRequest;
	requestCache: RequestCache;
	networkBlock?: NetworkBlock | null;
}

interface HandleSessionRequestParams {
	token: string;
	version: number;
	requestCache: RequestCache;
	ip?: string;
	latitude?: string;
	longitude?: string;
	threadChannelsCapable?: boolean;
	guildVisitsCapable?: boolean;
	favoritesCapable?: boolean;
	networkBlock?: NetworkBlock | null;
}

interface HandleGuildCollectionRequestParams {
	guildId: GuildID;
	collection: RpcGuildCollectionType;
	requestCache: RequestCache;
	afterUserId?: UserID;
	limit?: number;
}

interface GetUserDataParams {
	userId: UserID;
	includePrivateChannels?: boolean;
	favoritesCapable?: boolean;
	timingSteps?: RpcTimingSteps;
}

interface UserData {
	user: User;
	settings: UserSettings | null;
	guildSettings: Array<UserGuildSettings>;
	notes: Map<UserID, string>;
	readStates: Array<ReadState>;
	guildIds: Array<GuildID>;
	privateChannels: Array<Channel>;
	relationships: Array<Relationship>;
	favoriteMemes: Array<FavoriteMemeResponse> | null;
	favorites: FavoritesStateResponse | null;
	pinnedDMs: Array<ChannelID>;
	webAuthnCredentials: Array<WebAuthnCredential>;
}

const GUILD_COLLECTION_DEFAULT_LIMIT = 250;
const GUILD_COLLECTION_MAX_LIMIT = 1000;
const RPC_RESPONSE_MAP_CONCURRENCY = 32;
const IOS_APP_PUSH_PLATFORMS: ReadonlySet<string> = new Set(['ios_apns', 'ios_apns_voip']);
const VOICE_STATE_KV_KEY_PREFIX = 'voice:guild:states:';
const VOICE_STATE_TOMBSTONE_KEY_PREFIX = 'voice:guild:state_tombstone:';
const VOICE_STATE_LOCK_KEY_PREFIX = 'voice:guild:state_lock:';
const VOICE_STATE_TOMBSTONE_TTL_SECONDS = 600;
const VOICE_STATE_LOCK_TTL_SECONDS = 5;
const VOICE_STATE_LOCK_ATTEMPTS = 40;
const VOICE_STATE_LOCK_RETRY_MS = 25;
const PREMIUM_RECONCILE_ENQUEUE_COOLDOWN_SECONDS = 10 * 60;
const PREMIUM_RECONCILE_ENQUEUE_COOLDOWN_KEY_PREFIX = 'rpc:premium:reconcile:enqueue:';
const PAYMENT_RECONCILE_ENQUEUE_COOLDOWN_SECONDS = 30 * 60;
const PAYMENT_RECONCILE_ENQUEUE_COOLDOWN_KEY_PREFIX = 'rpc:payment:reconcile:enqueue:';

function serializeCoordinate(value: number | null | undefined): string | undefined {
	if (value === null || value === undefined || !Number.isFinite(value)) {
		return undefined;
	}
	return value.toString();
}

function voiceEngineFacts(request: Extract<RpcRequest, {type: 'voice_get_token'}>): VoiceEngineFacts | null {
	const {
		fluxer_voice_capable: capable,
		voice_room_engine: roomEngine,
		voice_room_users: roomUsers,
		voice_room_connections: roomConnections,
		voice_joiner_user_present: joinerUserPresent,
	} = request;
	if (
		capable === undefined ||
		roomEngine === undefined ||
		roomUsers === undefined ||
		roomConnections === undefined ||
		joinerUserPresent === undefined
	) {
		return null;
	}
	return {capable, roomEngine, roomUsers, roomConnections, joinerUserPresent};
}

const THREAD_MEMBERS_RPC_DEFAULT_LIMIT = 1000;

export class RpcService {
	private readonly customStatusValidator: CustomStatusValidator;
	private readonly sessionStartService: RpcSessionStartService;

	constructor(
		private userRepository: UserRepository,
		private guildRepository: GuildRepository,
		private channelRepository: ChannelRepository,
		private userCacheService: UserCacheService,
		private readStateService: ReadStateService,
		private apiContext: ApiContext,
		private gatewayService: IGatewayService,
		private discriminatorService: DiscriminatorService,
		private botAuthService: BotAuthService,
		private inviteRepository: InviteRepository,
		private webhookRepository: WebhookRepository,
		private storageService: IStorageService,
		private avatarService: AvatarService,
		private rateLimitService: IRateLimitService,
		private readonly limitConfigService: LimitConfigService,
		private readonly kvClient: IKVProvider,
		private readonly workerService: IWorkerService<WorkerTaskName>,
		private readonly premiumStateReconciliationQueueService: PremiumStateReconciliationQueueService,
		private readonly instanceConfigRepository: InstanceConfigRepository,
		private voiceService: VoiceService | null,
		private voiceAvailabilityService: VoiceAvailabilityService | null,
		private stageService: StageService | null = null,
	) {
		this.customStatusValidator = new CustomStatusValidator(
			this.userRepository,
			this.guildRepository,
			this.limitConfigService,
		);
		this.sessionStartService = new RpcSessionStartService({
			userRepository: this.userRepository,
			guildRepository: this.guildRepository,
			userCacheService: this.userCacheService,
			gatewayService: this.gatewayService,
			discriminatorService: this.discriminatorService,
		});
	}

	private loadPassBadgeFields(user: User): Record<string, unknown> | null {
		if (user.isBot || !hasExtensionUserData()) {
			return null;
		}
		return passBadgeSettingFields(user);
	}

	private async ensurePersonalNotesChannel(user: User): Promise<void> {
		const personalNotesChannelId = userIdToChannelId(user.id);
		const existingChannel = await this.channelRepository.channelData.findUnique(personalNotesChannelId);
		if (existingChannel) {
			if (existingChannel.type !== ChannelTypes.DM_PERSONAL_NOTES) {
				Logger.warn(
					{channelId: personalNotesChannelId.toString(), type: existingChannel.type},
					'Unexpected channel type already exists for personal notes channel',
				);
			}
			return;
		}
		await ensurePersonalNotesChannelExists({channelRepository: this.channelRepository.channelData, userId: user.id});
	}

	private async migrateStickerAnimated(sticker: GuildSticker): Promise<GuildSticker> {
		if (sticker.animated !== null && sticker.animated !== undefined) {
			return sticker;
		}
		try {
			const animated = await this.avatarService.checkStickerAnimated(sticker.id);
			if (animated !== null) {
				const updatedSticker = await this.guildRepository.upsertSticker({
					guild_id: sticker.guildId,
					sticker_id: sticker.id,
					name: sticker.name,
					description: sticker.description,
					animated,
					tags: sticker.tags,
					creator_id: sticker.creatorId,
					version: sticker.version,
				});
				Logger.debug({stickerId: sticker.id, animated}, 'Migrated sticker animated field');
				return updatedSticker;
			}
		} catch (error) {
			Logger.warn({stickerId: sticker.id, error}, 'Failed to migrate sticker animated field');
		}
		return sticker;
	}

	private requireVoiceService(): VoiceService {
		if (this.voiceService === null) {
			throw new Error('Voice is not enabled on this server');
		}
		return this.voiceService;
	}

	private requireStageService(): StageService {
		if (this.stageService === null) {
			throw new Error('Stage channels are not wired into this RPC service');
		}
		return this.stageService;
	}

	async handleRpcRequest({request, requestCache, networkBlock = null}: HandleRpcRequestParams): Promise<RpcResponse> {
		switch (request.type) {
			case 'session':
				return {
					type: 'session',
					data: await this.handleSessionRequest({
						token: request.token,
						version: request.version,
						requestCache,
						ip: request.ip,
						latitude: request.latitude,
						longitude: request.longitude,
						threadChannelsCapable: request.thread_channels_capable === true,
						guildVisitsCapable: request.guild_visits_capable === true,
						favoritesCapable: request.favorites_capable === true,
						networkBlock,
					}),
				};
			case 'guild_collection':
				return {
					type: 'guild_collection',
					data: await this.handleGuildCollectionRequest({
						guildId: createGuildID(request.guild_id),
						collection: request.collection,
						requestCache,
						afterUserId: request.after_user_id ? createUserID(request.after_user_id) : undefined,
						limit: request.limit,
					}),
				};
			case 'guild_member':
				return {
					type: 'guild_member',
					data: {
						member: await this.findRpcGuildMember({
							guildId: createGuildID(request.guild_id),
							userId: createUserID(request.user_id),
							requestCache,
						}),
					},
				};
			case 'voice_state_upsert':
				await this.persistGuildVoiceState({
					guildId: createGuildID(request.guild_id),
					voiceState: request.voice_state,
					order: persistOrderOf(request),
				});
				return {
					type: 'voice_state_upsert',
					data: {success: true},
				};
			case 'voice_state_remove':
				await this.removeGuildVoiceState({
					guildId: createGuildID(request.guild_id),
					connectionId: request.connection_id,
					order: persistOrderOf(request),
				});
				return {
					type: 'voice_state_remove',
					data: {success: true},
				};
			case 'voice_participants_present':
				return {
					type: 'voice_participants_present',
					data: {
						present: await this.requireVoiceService().connectionsHeld({
							guildId: createGuildID(request.guild_id),
							connections: request.connections.map((connection) => ({
								channelId: createChannelID(connection.channel_id),
								userId: createUserID(connection.user_id),
								connectionId: connection.connection_id,
							})),
						}),
					},
				};
			case 'get_user_guild_settings': {
				const result = await this.getUserGuildSettings({
					userIds: request.user_ids.map(createUserID),
					guildId: createGuildID(request.guild_id),
				});
				return {
					type: 'get_user_guild_settings',
					data: {
						user_guild_settings: result.user_guild_settings.map((settings) =>
							settings ? mapUserGuildSettingsToResponse(settings, SYSTEM_USER_GUILD_SETTINGS_VIEW) : null,
						),
					},
				};
			}
			case 'get_push_subscriptions':
				return {
					type: 'get_push_subscriptions',
					data: await this.getPushSubscriptions({
						userIds: request.user_ids.map(createUserID),
						ageRestricted: request.age_restricted === true,
					}),
				};
			case 'get_badge_counts': {
				const badgeCounts = await this.getBadgeCounts({
					userIds: request.user_ids.map(createUserID),
				});
				return {
					type: 'get_badge_counts',
					data: {
						badge_counts: badgeCounts,
					},
				};
			}
			case 'delete_push_subscriptions':
				return {
					type: 'delete_push_subscriptions',
					data: await this.deletePushSubscriptions({
						subscriptions: request.subscriptions.map((sub) => ({
							userId: createUserID(sub.user_id),
							subscriptionId: sub.subscription_id,
						})),
					}),
				};
			case 'get_user_blocked_ids':
				return {
					type: 'get_user_blocked_ids',
					data: await this.getUserBlockedIds({
						userIds: request.user_ids.map(createUserID),
					}),
				};
			case 'get_users_adult_content_allowed':
				return {
					type: 'get_users_adult_content_allowed',
					data: {user_ids: await this.getUsersAdultContentAllowed(request.user_ids.map(createUserID))},
				};
			case 'voice_get_token': {
				Logger.debug(
					{type: 'voice_get_token', guildId: request.guild_id, channelId: request.channel_id, userId: request.user_id},
					'RPC voice_get_token received',
				);
				const startedAt = performance.now();
				let minted = false;
				try {
					const result = await this.requireVoiceService().getVoiceToken({
						guildId: request.guild_id !== undefined ? createGuildID(request.guild_id) : undefined,
						channelId: createChannelID(request.channel_id),
						userId: createUserID(request.user_id),
						connectionId: request.connection_id,
						region: request.rtc_region,
						latitude: request.latitude,
						longitude: request.longitude,
						canSpeak: request.can_speak,
						canStream: request.can_stream,
						canVideo: request.can_video,
						tokenNonce: request.token_nonce,
						p2p: request.p2p,
						p2pInitiator: request.p2p_initiator,
						...(request.p2p_consent !== undefined && {p2pConsent: request.p2p_consent}),
						p2pParticipantCount: request.p2p_participant_count,
						countryCode: request.country_code,
						...(request.stage_role ? {stageRole: request.stage_role} : {}),
						engineFacts: voiceEngineFacts(request),
						clientOs: request.voice_client_os ?? 'other',
					});
					minted = 'fluxerVoice' in result && result.fluxerVoice === true;
					return {
						type: 'voice_get_token',
						data: result,
					};
				} finally {
					void recordVoiceOpsTokenRpcTiming(performance.now() - startedAt, minted);
				}
			}
			case 'voice_get_stream_token': {
				const data = await this.requireVoiceService().getStreamToken({
					streamKey: request.stream_key,
					rtcServerId: request.rtc_server_id.toString(),
					guildId: request.guild_id !== undefined ? createGuildID(request.guild_id) : undefined,
					channelId: createChannelID(request.channel_id),
					userId: createUserID(request.user_id),
					connectionId: request.connection_id,
					role: request.role,
					regionId: request.region_id,
					...(request.server_id !== undefined && {serverId: request.server_id}),
					...(request.authorized_us !== undefined && {authorizedUs: request.authorized_us}),
				});
				return {type: 'voice_get_stream_token', data};
			}
			case 'voice_get_tokens': {
				const results = await this.requireVoiceService().getStageListenerTokens({
					guildId: createGuildID(request.guild_id),
					channelId: createChannelID(request.channel_id),
					requests: request.requests.map((item) => ({
						userId: createUserID(item.user_id),
						connectionId: item.connection_id,
						sessionId: item.session_id,
						region: item.region,
						shard: item.shard,
						latitude: item.latitude,
						longitude: item.longitude,
						countryCode: item.country_code,
						nonce: item.nonce,
						deaf: item.deaf,
						...(item.fluxer_voice_capable !== undefined && {fluxerVoiceCapable: item.fluxer_voice_capable}),
						...(item.voice_client_os !== undefined && {clientOs: item.voice_client_os}),
						...(item.held_region_id != null &&
							item.held_server_id != null && {
								heldServer: {regionId: item.held_region_id, serverId: item.held_server_id},
							}),
					})),
					...(request.voice_room_engine !== undefined && {roomEngine: request.voice_room_engine}),
				});
				return {type: 'voice_get_tokens', data: {results}};
			}
			case 'voice_state_bulk':
				await this.persistGuildVoiceStatesBulk({
					guildId: createGuildID(request.guild_id),
					upserts: request.upserts,
					removes: request.removes.map((remove) => remove.connection_id),
				});
				return {type: 'voice_state_bulk', data: {ok: true}};
			case 'stage_instance_auto_close': {
				const deleted = await this.requireStageService().autoClose({
					guildId: createGuildID(request.guild_id),
					channelId: createChannelID(request.channel_id),
					instanceId: request.instance_id,
				});
				return {type: 'stage_instance_auto_close', data: {deleted}};
			}
			case 'stage_instance_check': {
				const stale = await this.requireStageService().staleInstances({
					guildId: createGuildID(request.guild_id),
					instances: request.instances.map((item) => ({
						channelId: createChannelID(item.channel_id),
						instanceId: item.instance_id,
					})),
				});
				return {type: 'stage_instance_check', data: {stale: stale.map((channelId) => channelId.toString())}};
			}
			case 'stage_rooms_close':
				await this.requireStageService().closeRooms({
					guildId: createGuildID(request.guild_id),
					channelId: createChannelID(request.channel_id),
					since: request.since ?? null,
				});
				return {type: 'stage_rooms_close', data: {ok: true}};
			case 'stage_listeners_remove':
				await this.requireVoiceService().removeStageListeners({
					guildId: createGuildID(request.guild_id),
					channelId: createChannelID(request.channel_id),
					listeners: request.listeners.map((listener) => ({
						userId: createUserID(listener.user_id),
						connectionId: listener.connection_id,
						room: listener.room ?? null,
						regionId: listener.region_id ?? null,
						serverId: listener.server_id ?? null,
						...(listener.token_nonce !== undefined && {tokenNonce: listener.token_nonce}),
					})),
					...(request.reason !== undefined && {reason: request.reason}),
				});
				return {type: 'stage_listeners_remove', data: {ok: true}};
			case 'get_stage_channels_config': {
				const config = await this.instanceConfigRepository.getStageChannelsConfig();
				return {type: 'get_stage_channels_config', data: {config}};
			}
			case 'voice_close_stream': {
				await this.requireVoiceService().closeStreamConnection({
					streamKey: request.stream_key,
					rtcServerId: request.rtc_server_id.toString(),
					guildId: request.guild_id !== undefined ? createGuildID(request.guild_id) : undefined,
					channelId: createChannelID(request.channel_id),
					userId: createUserID(request.user_id),
					connectionId: request.connection_id,
					regionId: request.region_id,
					...(request.server_id !== undefined && {serverId: request.server_id}),
					...(request.decided_us !== undefined && {decidedUs: request.decided_us}),
				});
				return {
					type: 'voice_close_stream',
					data: {success: true},
				};
			}
			case 'voice_force_disconnect_participant': {
				await this.requireVoiceService().disconnectParticipant({
					guildId: request.guild_id !== undefined ? createGuildID(request.guild_id) : undefined,
					channelId: createChannelID(request.channel_id),
					userId: createUserID(request.user_id),
					connectionId: request.connection_id,
					tokenNonce: request.token_nonce,
					...(request.reason !== undefined && {reason: request.reason}),
				});
				return {
					type: 'voice_force_disconnect_participant',
					data: {success: true},
				};
			}
			case 'voice_replace_result': {
				await voiceOpsReplaceResult({
					connectionId: request.connection_id,
					moveId: request.move_id ?? null,
					epoch: request.replace_epoch,
					outcome: request.outcome,
					serverId: request.server_id ?? null,
				});
				return {
					type: 'voice_replace_result',
					data: {success: true},
				};
			}
			case 'voice_update_participant': {
				await this.requireVoiceService().updateParticipant({
					guildId: request.guild_id !== undefined ? createGuildID(request.guild_id) : undefined,
					channelId: createChannelID(request.channel_id),
					userId: createUserID(request.user_id),
					mute: request.mute,
					deaf: request.deaf,
					canSpeak: request.can_speak,
					canStream: request.can_stream,
					canVideo: request.can_video,
					hidden: request.hidden,
					canPublishData: request.can_publish_data,
					...(request.stage_role !== undefined && {stageRole: request.stage_role}),
				});
				return {
					type: 'voice_update_participant',
					data: {success: true},
				};
			}
			case 'voice_direct_consent_set': {
				const delivered = await this.requireVoiceService().setDirectConsent({
					userId: createUserID(request.user_id),
					connectionId: request.connection_id,
					consent: request.consent,
					seq: request.seq,
				});
				return {
					type: 'voice_direct_consent_set',
					data: {delivered},
				};
			}
			case 'voice_update_participant_permissions': {
				await this.requireVoiceService().updateConnectionPermissions({
					guildId: request.guild_id !== undefined ? createGuildID(request.guild_id) : undefined,
					channelId: createChannelID(request.channel_id),
					userId: createUserID(request.user_id),
					connectionId: request.connection_id,
					deaf: request.deaf,
					canSpeak: request.can_speak,
					canStream: request.can_stream,
					canVideo: request.can_video,
					hidden: request.hidden,
					canPublishData: request.can_publish_data,
					mute: request.mute,
					room: request.room ?? null,
					regionId: request.region_id ?? null,
					serverId: request.server_id ?? null,
					...(request.stage_role !== undefined && {stageRole: request.stage_role}),
				});
				return {
					type: 'voice_update_participant_permissions',
					data: {success: true},
				};
			}
			case 'prune_missing_guild_member': {
				const pruned = await this.guildRepository.deleteMemberOfMissingGuild(
					createGuildID(request.guild_id),
					createUserID(request.user_id),
				);
				if (pruned) {
					Logger.info(
						{guildId: request.guild_id, userId: request.user_id},
						'Removed a membership of a guild that no longer exists',
					);
				}
				return {
					type: 'prune_missing_guild_member',
					data: {pruned},
				};
			}
			case 'kick_temporary_member': {
				const success = await this.kickTemporaryMember({
					userId: createUserID(request.user_id),
					guildIds: request.guild_ids.map(createGuildID),
				});
				return {
					type: 'kick_temporary_member',
					data: {success},
				};
			}
			case 'call_ended': {
				await this.handleCallEnded({
					channelId: createChannelID(request.channel_id),
					messageId: createMessageID(request.message_id),
					participants: request.participants.map(createUserID),
					endedTimestamp: new Date(request.ended_timestamp),
					requestCache,
				});
				return {
					type: 'call_ended',
					data: {success: true},
				};
			}
			case 'validate_custom_status': {
				const userId = createUserID(request.user_id);
				const validatedCustomStatus =
					request.custom_status === null || request.custom_status === undefined
						? null
						: await this.customStatusValidator.validate(userId, request.custom_status);
				return {
					type: 'validate_custom_status',
					data: {
						custom_status: validatedCustomStatus
							? {
									text: validatedCustomStatus.text,
									expires_at: validatedCustomStatus.expiresAt?.toISOString() ?? null,
									emoji_id: validatedCustomStatus.emojiId?.toString() ?? null,
									emoji_name: validatedCustomStatus.emojiName,
									emoji_animated: validatedCustomStatus.emojiAnimated,
								}
							: null,
					},
				};
			}
			case 'get_dm_channel': {
				const channel = await this.getDmChannel({
					channelId: createChannelID(request.channel_id),
					userId: createUserID(request.user_id),
					requestCache,
				});
				return {
					type: 'get_dm_channel',
					data: {channel},
				};
			}
			case 'get_read_state': {
				const readState = await this.readStateService.getReadState(
					createUserID(request.user_id),
					createChannelID(request.channel_id),
				);
				return {
					type: 'get_read_state',
					data: {last_message_id: readState?.lastMessageId?.toString() ?? null},
				};
			}
			case 'get_gateway_rollout_config': {
				const rolloutConfig = await this.instanceConfigRepository.getGatewayRolloutWire();
				return {
					type: 'get_gateway_rollout_config',
					data: {config: rolloutConfig},
				};
			}
			case 'get_push_service_delivery_config': {
				const config = await this.instanceConfigRepository.getLegacyPushServiceDeliveryWire();
				return {
					type: 'get_push_service_delivery_config',
					data: {config},
				};
			}
			case 'list_thread_members':
				return {
					type: 'list_thread_members',
					data: await listThreadMembersPage(this.channelRepository, {
						guildId: createGuildID(request.guild_id),
						threadIds: request.thread_ids.map(createChannelID),
						limit: request.limit ?? THREAD_MEMBERS_RPC_DEFAULT_LIMIT,
						after: request.after_user_id !== undefined ? createUserID(request.after_user_id) : undefined,
					}),
				};
			case 'forum_unreads':
				return {
					type: 'forum_unreads',
					data: {
						threads: await loadForumUnreads(this.channelRepository, {
							guildId: createGuildID(request.guild_id),
							channelId: createChannelID(request.channel_id),
							threads: request.threads.map((thread) => ({
								threadId: createChannelID(thread.thread_id),
								ackMessageId: thread.ack_message_id !== undefined ? createMessageID(thread.ack_message_id) : undefined,
							})),
						}),
					},
				};
			case 'guild_thread_flip_data':
				return {
					type: 'guild_thread_flip_data',
					data: await this.handleGuildThreadFlipData({
						guildId: createGuildID(request.guild_id),
						pagedMembers: request.paged_members === true,
						requestCache,
					}),
				};
			default: {
				const exhaustiveCheck: never = request;
				throw new Error(
					`Unknown RPC request type: ${String(
						(
							exhaustiveCheck as {
								type?: string;
							}
						).type ?? 'unknown',
					)}`,
				);
			}
		}
	}

	private parseTokenType(token: string): 'user' | 'bot' | 'unknown' {
		if (token.startsWith('flx_')) {
			return 'user';
		}
		const dotIndex = token.indexOf('.');
		if (dotIndex > 0 && dotIndex < token.length - 1) {
			const beforeDot = token.slice(0, dotIndex);
			if (/^\d+$/.test(beforeDot)) {
				return 'bot';
			}
		}
		return 'unknown';
	}

	private parseBotTokenApplicationIdField(token: string): {applicationId?: string} {
		const applicationId = token.slice(0, token.indexOf('.'));
		return SNOWFLAKE_REGEX.test(applicationId) ? {applicationId} : {};
	}

	private normalizeSessionToken(token: string): string {
		if (token.startsWith('Bot ')) {
			return token.slice('Bot '.length);
		}
		return token;
	}

	private isUnknownUserError(error: unknown): error is UnknownUserError {
		return error instanceof UnknownUserError;
	}

	private async mapRpcSessionPrivateChannels(params: {
		channels: Array<Channel>;
		userId: UserID;
		requestCache: RequestCache;
	}): Promise<Array<ChannelResponse>> {
		const {channels, userId, requestCache} = params;
		const mappedChannels = await allSettledWithConcurrency(channels, RPC_RESPONSE_MAP_CONCURRENCY, (channel) =>
			mapChannelToResponse({
				channel,
				currentUserId: userId,
				userCacheService: this.userCacheService,
				requestCache,
			}),
		);
		const validChannels: Array<ChannelResponse> = [];
		for (const [index, mappedChannel] of mappedChannels.entries()) {
			if (mappedChannel.status === 'fulfilled') {
				validChannels.push(mappedChannel.value);
				continue;
			}
			const channel = channels[index];
			if (this.isUnknownUserError(mappedChannel.reason)) {
				Logger.warn(
					{
						userId: userId.toString(),
						channelId: channel?.id.toString(),
					},
					'Skipping RPC session private channel with unknown user reference',
				);
				continue;
			}
			throw mappedChannel.reason;
		}
		return validChannels;
	}

	private async mapRpcSessionRelationships(params: {
		relationships: Array<Relationship>;
		userId: UserID;
		requestCache: RequestCache;
	}): Promise<Array<RelationshipResponse>> {
		const {relationships, userId, requestCache} = params;
		const userPartialResolver = (targetUserId: UserID) =>
			this.userCacheService.getUserPartialResponse(targetUserId, requestCache);
		const mappedRelationships = await allSettledWithConcurrency(
			relationships,
			RPC_RESPONSE_MAP_CONCURRENCY,
			(relationship) => mapRelationshipToResponse({relationship, userPartialResolver}),
		);
		const validRelationships: Array<RelationshipResponse> = [];
		for (const [index, mappedRelationship] of mappedRelationships.entries()) {
			if (mappedRelationship.status === 'fulfilled') {
				validRelationships.push(mappedRelationship.value);
				continue;
			}
			const relationship = relationships[index];
			if (this.isUnknownUserError(mappedRelationship.reason)) {
				Logger.warn(
					{
						userId: userId.toString(),
						targetUserId: relationship?.targetUserId.toString(),
						type: relationship?.type,
					},
					'Skipping RPC session relationship with unknown user reference',
				);
				continue;
			}
			throw mappedRelationship.reason;
		}
		return validRelationships;
	}

	private async preloadRpcSessionUserPartials(params: {
		channels: Array<Channel>;
		relationships: Array<Relationship>;
		userId: UserID;
		requestCache: RequestCache;
		steps?: RpcTimingSteps;
	}): Promise<void> {
		const {channels, relationships, userId, requestCache, steps} = params;
		const userIds = timeRpcStepSync(steps ?? {}, 'collect_user_partial_ids', () => {
			const collected = new Set<UserID>();
			for (const channel of channels) {
				if (
					channel.guildId != null ||
					channel.type === ChannelTypes.DM_PERSONAL_NOTES ||
					!channel.recipientIds ||
					channel.recipientIds.size === 0
				) {
					continue;
				}
				for (const recipientId of channel.recipientIds) {
					if (recipientId !== userId) {
						collected.add(recipientId);
					}
				}
			}
			for (const relationship of relationships) {
				collected.add(relationship.targetUserId);
			}
			return Array.from(collected);
		});
		if (userIds.length === 0) {
			return;
		}
		await this.userCacheService.getUserPartialResponses(userIds, requestCache, {
			timeStep: (name, operation) => timeRpcStep(steps ?? {}, name, operation),
		});
	}

	private async mapRpcGuildMembers(params: {
		guildId: GuildID;
		members: Array<GuildMember>;
		requestCache: RequestCache;
	}): Promise<Array<GuildMemberResponse>> {
		const {guildId, members, requestCache} = params;
		await this.userCacheService.getUserPartialResponses(
			members.map((member) => member.userId),
			requestCache,
		);
		const mappedMembers = await allSettledWithConcurrency(members, RPC_RESPONSE_MAP_CONCURRENCY, (member) =>
			mapGuildMemberToResponse(member, this.userCacheService, requestCache),
		);
		const validMembers: Array<GuildMemberResponse> = [];
		for (const [index, mappedMember] of mappedMembers.entries()) {
			if (mappedMember.status === 'fulfilled') {
				validMembers.push(mappedMember.value);
				continue;
			}
			const member = members[index];
			if (this.isUnknownUserError(mappedMember.reason)) {
				Logger.warn(
					{
						guildId: guildId.toString(),
						userId: member?.userId.toString(),
					},
					'Skipping RPC guild member with unknown user reference',
				);
				continue;
			}
			throw mappedMember.reason;
		}
		return validMembers;
	}

	private queueStripePremiumStateReconciliation(user: User): void {
		if (user.isBot || user.premiumType === UserPremiumTypes.LIFETIME) {
			return;
		}
		if (!user.stripeSubscriptionId && !user.stripeCustomerId) {
			return;
		}
		const userIdString = user.id.toString();
		const cooldownKey = `${PREMIUM_RECONCILE_ENQUEUE_COOLDOWN_KEY_PREFIX}${userIdString}`;
		void this.kvClient
			.setnx(cooldownKey, new Date().toISOString(), PREMIUM_RECONCILE_ENQUEUE_COOLDOWN_SECONDS)
			.then(async (queueAllowed) => {
				if (!queueAllowed) {
					return;
				}
				await this.premiumStateReconciliationQueueService.enqueueUser(user.id);
			})
			.catch((error) => {
				Logger.warn(
					{userId: userIdString, error},
					'Failed to queue user for premium reconciliation during RPC session handling',
				);
			});
	}

	private queuePaymentReconciliation(user: User): void {
		if (user.isBot) {
			return;
		}
		if (!user.stripeCustomerId) {
			return;
		}
		const userIdString = user.id.toString();
		const cooldownKey = `${PAYMENT_RECONCILE_ENQUEUE_COOLDOWN_KEY_PREFIX}${userIdString}`;
		void this.kvClient
			.setnx(cooldownKey, new Date().toISOString(), PAYMENT_RECONCILE_ENQUEUE_COOLDOWN_SECONDS)
			.then(async (queueAllowed) => {
				if (!queueAllowed) {
					return;
				}
				await this.workerService.addJob('reconcileUserPayments', {userId: userIdString}, {skipLedger: true});
			})
			.catch((error) => {
				Logger.warn(
					{userId: userIdString, error},
					'Failed to queue user for payment reconciliation during RPC session handling',
				);
			});
	}

	private async handleSessionRequest({
		token,
		version,
		requestCache,
		ip,
		latitude,
		longitude,
		threadChannelsCapable = false,
		guildVisitsCapable = false,
		favoritesCapable = false,
		networkBlock = null,
	}: HandleSessionRequestParams): Promise<RpcResponseSessionData> {
		const timings = new RpcTimingRecorder();
		const normalizedToken = timings.timeSync('normalize_session_token', () => this.normalizeSessionToken(token));
		const tokenHash = timings.timeSync('hash_session_token', () =>
			createHash('sha256').update(normalizedToken).digest('hex'),
		);
		const tokenType = timings.timeSync('parse_token_type', () => this.parseTokenType(normalizedToken));
		const tokenHashPrefix = timings.timeSync('compute_token_hash_prefix', () => tokenHash.slice(0, 12));
		const applicationIdField = tokenType === 'bot' ? this.parseBotTokenApplicationIdField(normalizedToken) : {};
		timings.timeSync('log_session_handling_started', () => {
			Logger.debug(
				{
					tokenType,
					tokenHashPrefix,
					version,
					hasIp: ip !== undefined,
					hasLatitude: latitude !== undefined,
					hasLongitude: longitude !== undefined,
				},
				'RPC session handling started',
			);
		});
		const bucketKey = timings.timeSync(
			'build_rate_limit_bucket_key',
			() => `gateway:rpc:session:${tokenType}:${tokenHash}`,
		);
		const rateLimitResult = await timings.time('check_session_rate_limit', async () =>
			this.rateLimitService.checkLimit({
				identifier: bucketKey,
				maxAttempts: 20,
				windowMs: ms('1 minute'),
			}),
		);
		const refusalKey = `${bucketKey}:refused`;
		if (!rateLimitResult.allowed) {
			const refused = await timings.time(
				'check_session_refusal',
				async () => (await this.kvClient.exists(refusalKey)) > 0,
			);
			Logger.warn(
				{
					tokenType,
					tokenHashPrefix,
					...applicationIdField,
					refused,
					retryAfter: rateLimitResult.retryAfter,
					limit: rateLimitResult.limit,
					resetTime: rateLimitResult.resetTime,
				},
				'RPC session request rate limited',
			);
			if (refused) {
				throw new UnauthorizedError();
			}
			throw new RateLimitError({
				retryAfter: rateLimitResult.retryAfter!,
				limit: rateLimitResult.limit,
				resetTime: rateLimitResult.resetTime,
			});
		}
		let userId: UserID | null = null;
		let authSession: AuthSessionModel | null = null;
		let rejectionReason: string | undefined;
		if (tokenType === 'user') {
			authSession = await timings.time('validate_user_session_token', async () =>
				AuthSession.getAuthSessionByToken(this.apiContext, normalizedToken),
			);
			if (authSession) {
				userId = authSession.userId;
			}
		} else if (tokenType === 'bot') {
			const botTokenCheck = await timings.time('validate_bot_token', async () =>
				this.botAuthService.checkBotToken(normalizedToken),
			);
			if (botTokenCheck.ok) {
				userId = botTokenCheck.userId;
			} else {
				rejectionReason = botTokenCheck.reason;
			}
		}
		if (!userId) {
			Logger.warn(
				{
					tokenType,
					tokenHashPrefix,
					...applicationIdField,
					...(rejectionReason !== undefined ? {rejectionReason} : {}),
				},
				'RPC session token validation failed',
			);
			await this.kvClient.setex(refusalKey, 60, '1');
			throw new UnauthorizedError();
		}
		const loadUserDataSteps: RpcTimingSteps = {};
		const loadUserDataStartedAtNs = startRpcTiming();
		const userData = await this.getUserData({
			userId,
			includePrivateChannels: true,
			favoritesCapable,
			timingSteps: loadUserDataSteps,
		});
		timings.record('load_user_data', loadUserDataStartedAtNs, loadUserDataSteps);
		if (!userData?.user) {
			Logger.warn(
				{
					tokenType,
					tokenHashPrefix,
					userId: userId.toString(),
				},
				'RPC session user lookup failed',
			);
			throw new UnauthorizedError();
		}
		if (tokenType === 'user' && isSignInRefused(userData.user)) {
			Logger.warn({tokenType, tokenHashPrefix, userId: userId.toString()}, 'RPC session rejected by account standing');
			throw new UnauthorizedError();
		}
		if (networkBlock && !(tokenType === 'user' && isIpBlockExemptUser(userData.user))) {
			throw createNetworkBlockError(networkBlock, userData.user.locale ?? Locales.EN_US);
		}
		if (authSession && fluxerVoiceEnabledNow()) {
			const voiceIdentityUserId = userId;
			void getVoiceIdentityService()
				.refreshLastUsed(voiceIdentityUserId, authSession.sessionIdHash, new Date())
				.catch((error: unknown) => {
					Logger.error({error, userId: voiceIdentityUserId.toString()}, 'Failed to refresh the voice identity key');
				});
		}
		let user = userData.user;
		if (user.avatarHash && user.avatarColor == null) {
			const avatarRepairSteps: RpcTimingSteps = {};
			const avatarRepairStartedAtNs = startRpcTiming();
			try {
				const avatarKey = timeRpcStepSync(
					avatarRepairSteps,
					'build_avatar_storage_key',
					() => `avatars/${user.id}/${stripAnimationPrefix(user.avatarHash!)}`,
				);
				const object = await timeRpcStep(avatarRepairSteps, 'read_avatar_object', async () =>
					this.storageService.readObject(Config.s3.buckets.cdn, avatarKey),
				);
				const avatarColor = await timeRpcStep(avatarRepairSteps, 'derive_avatar_color', async () =>
					deriveDominantAvatarColor(object),
				);
				const updatedUser = await timeRpcStep(avatarRepairSteps, 'persist_avatar_color', async () =>
					this.userRepository.patchUpsert(user.id, {avatar_color: avatarColor}, user.toRow()),
				);
				if (updatedUser) {
					user = updatedUser;
					this.userCacheService.setUserPartialResponseFromUserInBackground(updatedUser, requestCache);
				}
			} catch (error) {
				Logger.warn({userId: user.id, error}, 'Failed to repair user avatar color');
			} finally {
				timings.record('repair_avatar_color', avatarRepairStartedAtNs, avatarRepairSteps);
			}
		}
		if (user.bannerHash && user.bannerColor == null) {
			const bannerRepairSteps: RpcTimingSteps = {};
			const bannerRepairStartedAtNs = startRpcTiming();
			try {
				const bannerKey = timeRpcStepSync(
					bannerRepairSteps,
					'build_banner_storage_key',
					() => `banners/${user.id}/${stripAnimationPrefix(user.bannerHash!)}`,
				);
				const object = await timeRpcStep(bannerRepairSteps, 'read_banner_object', async () =>
					this.storageService.readObject(Config.s3.buckets.cdn, bannerKey),
				);
				const bannerColor = await timeRpcStep(bannerRepairSteps, 'derive_banner_color', async () =>
					deriveDominantAvatarColor(object),
				);
				const updatedUser = await timeRpcStep(bannerRepairSteps, 'persist_banner_color', async () =>
					this.userRepository.patchUpsert(user.id, {banner_color: bannerColor}, user.toRow()),
				);
				if (updatedUser) {
					user = updatedUser;
				}
			} catch (error) {
				Logger.warn({userId: user.id, error}, 'Failed to repair user banner color');
			} finally {
				timings.record('repair_banner_color', bannerRepairStartedAtNs, bannerRepairSteps);
			}
		}
		timings.timeSync('sync_repaired_user_data', () => {
			userData.user = user;
		});
		let countryCode = 'US';
		let geoipCountryIso: string | null = null;
		let geoipLatitude: string | undefined;
		let geoipLongitude: string | undefined;
		if (ip) {
			const geoip = await timings.time('lookup_geoip', async () => lookupGeoip(ip));
			timings.timeSync('map_geoip_result', () => {
				geoipCountryIso = geoip.countryCode ?? null;
				countryCode = geoip.countryCode ?? countryCode;
				geoipLatitude = serializeCoordinate(geoip.latitude);
				geoipLongitude = serializeCoordinate(geoip.longitude);
			});
		} else {
			timings.timeSync('log_missing_geoip_ip', () => {
				Logger.warn({context: 'rpc_geoip', reason: 'ip_missing'}, 'RPC session request missing IP for GeoIP');
			});
		}
		const sessionStartStartedAtNs = startRpcTiming();
		const sessionStartResult = await this.sessionStartService.processSessionStart({
			userData,
			requestCache,
			clientIp: ip ?? null,
			authSession,
		});
		timings.record('process_session_start', sessionStartStartedAtNs, sessionStartResult.timings.steps);
		user = sessionStartResult.user;
		timings.timeSync('queue_stripe_premium_state_reconciliation', () =>
			this.queueStripePremiumStateReconciliation(user),
		);
		timings.timeSync('queue_payment_reconciliation', () => this.queuePaymentReconciliation(user));
		if (await personalNotesEnabled()) {
			await timings.time('ensure_personal_notes_channel', async () => this.ensurePersonalNotesChannel(user));
		} else {
			userData.privateChannels = userData.privateChannels.filter(
				(channel) => channel.type !== ChannelTypes.DM_PERSONAL_NOTES,
			);
		}
		const privateChannelLimitSteps: RpcTimingSteps = {};
		const privateChannelLimitStartedAtNs = startRpcTiming();
		userData.privateChannels = await this.ensurePrivateChannelsWithinLimit({
			user,
			channels: userData.privateChannels,
			steps: privateChannelLimitSteps,
		});
		timings.record('ensure_private_channels_within_limit', privateChannelLimitStartedAtNs, privateChannelLimitSteps);
		const readyPayloadSteps: RpcTimingSteps = {};
		const readyPayloadStartedAtNs = startRpcTiming();
		const preloadUserPartialsSteps: RpcTimingSteps = {};
		const preloadUserPartialsStartedAtNs = startRpcTiming();
		await this.preloadRpcSessionUserPartials({
			channels: userData.privateChannels,
			relationships: userData.relationships,
			userId: user.id,
			requestCache,
			steps: preloadUserPartialsSteps,
		});
		readyPayloadSteps.preload_user_partials = createRpcTimingNode(
			preloadUserPartialsStartedAtNs,
			preloadUserPartialsSteps,
		);
		const [privateChannels, relationships, guilds, operatorPassFields, extensionUserFields] = await Promise.all([
			timeRpcStep(readyPayloadSteps, 'map_private_channels', async () =>
				this.mapRpcSessionPrivateChannels({
					channels: userData.privateChannels,
					userId: user.id,
					requestCache,
				}),
			),
			timeRpcStep(readyPayloadSteps, 'map_relationships', async () =>
				this.mapRpcSessionRelationships({
					relationships: userData.relationships,
					userId: user.id,
					requestCache,
				}),
			),
			timeRpcStepSync(readyPayloadSteps, 'map_guild_ids', () =>
				userData.guildIds.map((guildId) => ({id: guildId.toString()})),
			),
			timeRpcStepSync(readyPayloadSteps, 'load_operator_pass', () => this.loadPassBadgeFields(user)),
			timeRpcStep(readyPayloadSteps, 'load_extension_user_data', async () => withExtensionUserData(user.id, {})),
		]);
		timings.record('map_ready_payloads', readyPayloadStartedAtNs, readyPayloadSteps);
		const rtcRegions = timings.timeSync('build_rtc_regions', () => {
			const voiceAccessContext: VoiceAccessContext = {requestingUserId: user.id};
			const availableRegions =
				this.voiceAvailabilityService === null
					? []
					: this.voiceAvailabilityService.getAvailableRegions(voiceAccessContext);
			const sortedRegions = availableRegions.filter(isRegionPickable);
			const userLatitude = parseCoordinate(latitude);
			const userLongitude = parseCoordinate(longitude);
			const hasLocation = userLatitude !== null && userLongitude !== null;
			if (hasLocation) {
				sortedRegions.sort((a, b) => {
					const distanceA = calculateDistance(userLatitude, userLongitude, a.latitude, a.longitude);
					const distanceB = calculateDistance(userLatitude, userLongitude, b.latitude, b.longitude);
					if (distanceA !== distanceB) {
						return distanceA - distanceB;
					}
					return a.id.localeCompare(b.id);
				});
			} else {
				sortedRegions.sort((a, b) => a.id.localeCompare(b.id));
			}
			return [
				{id: AUTOMATIC_VOICE_REGION_ID, name: 'Automatic', emoji: '🌐'},
				...sortedRegions.map((region) => ({
					id: region.id,
					name: region.name,
					emoji: region.emoji,
				})),
			];
		});
		timings.timeSync('log_session_handling_completed', () => {
			Logger.debug(
				{
					tokenType,
					tokenHashPrefix,
					userId: user.id.toString(),
					guildCount: guilds.length,
					privateChannelCount: privateChannels.length,
					relationshipCount: relationships.length,
					countryCode,
					rtcRegionCount: rtcRegions.length,
				},
				'RPC session handling completed',
			);
		});
		const sessionViewer: ThreadViewer = {
			kind: 'user',
			userId: user.id,
			bot: user.isBot,
			capable: user.isBot || threadChannelsCapable,
		};
		const userGuildSettings = await timings.time('map_user_guild_settings', () =>
			Promise.all(userData.guildSettings.map((settings) => mapUserGuildSettingsForViewer(settings, sessionViewer))),
		);
		const visitGuildIds =
			guildVisitsCapable && !isDateOfBirthEnforced(user)
				? await timings.time('resolve_guild_visits', async () =>
						resolveSessionGuildVisits({user, ip: ip ?? null, memberGuildIds: userData.guildIds}),
					)
				: [];
		const responseBuildSteps: RpcTimingSteps = {};
		const responseBuildStartedAtNs = startRpcTiming();
		const responsePayload = {
			auth_session_id_hash: timeRpcStepSync(responseBuildSteps, 'map_auth_session_id_hash', () =>
				authSession ? uint8ArrayToBase64(authSession.sessionIdHash, {urlSafe: true}) : undefined,
			),
			user: timeRpcStepSync(responseBuildSteps, 'map_user', () => ({
				...mapUserToPrivateResponse(user),
				...(operatorPassFields ? {operator_pass_since: null} : {}),
				...extensionUserFields,
				...operatorPassFields,
			})),
			user_settings: timeRpcStepSync(responseBuildSteps, 'map_user_settings', () =>
				userData.settings
					? mapUserSettingsToResponse({
							settings: userData.settings,
						})
					: null,
			),
			user_guild_settings: userGuildSettings,
			notes: timeRpcStepSync(responseBuildSteps, 'map_notes', () =>
				Object.fromEntries(Array.from(userData.notes.entries()).map(([userId, note]) => [userId.toString(), note])),
			),
			read_states: timeRpcStepSync(responseBuildSteps, 'map_read_states', () =>
				visibleReadStates(userData.readStates, sessionViewer).map(mapReadStateResponse),
			),
			guilds,
			private_channels: privateChannels,
			relationships,
			...(userData.favoriteMemes !== null && {favorite_memes: userData.favoriteMemes}),
			...(userData.favorites !== null && {favorites: userData.favorites}),
			pinned_dms: timeRpcStepSync(responseBuildSteps, 'map_pinned_dms', () => userData.pinnedDMs?.map(String) ?? []),
			country_code: countryCode,
			geoip_country_code: geoipCountryIso,
			latitude: geoipLatitude,
			longitude: geoipLongitude,
			rtc_regions: rtcRegions,
			webauthn_credentials: timeRpcStepSync(responseBuildSteps, 'map_webauthn_credentials', () =>
				visibleWebAuthnCredentials(userData.webAuthnCredentials).map((cred) =>
					mapWebAuthnCredentialToResponse(cred, Config.auth.passkeys.rpId),
				),
			),
			version,
			visit_guild_ids: visitGuildIds.map((visit) => visit.guildId.toString()),
			operator_visit_guild_ids: visitGuildIds
				.filter((visit) => visit.operator)
				.map((visit) => visit.guildId.toString()),
			adult_content_allowed: canUserAccessNsfwContent(user),
			account_tier: getAccountTier(user),
			ip_key: ip ? (getSameIpDecisionKey(ip) ?? ip) : null,
		};
		timings.record('build_session_response_payload', responseBuildStartedAtNs, responseBuildSteps);
		if ((user.flags & UserFlags.STAFF) === 0n) {
			return responsePayload;
		}
		return {
			_timings: timings.finalize(),
			...responsePayload,
		};
	}

	private async findRpcGuildMember({
		guildId,
		userId,
		requestCache,
	}: {
		guildId: GuildID;
		userId: UserID;
		requestCache: RequestCache;
	}): Promise<GuildMemberResponse | null> {
		const member = await this.guildRepository.getMember(guildId, userId);
		if (!member) return null;
		const [ban, metadata] = await Promise.all([
			this.guildRepository.getBan(guildId, userId),
			this.guildRepository.getMembershipMetadata(guildId, userId),
		]);
		if (ban) return null;
		if (metadata?.last_left_at && metadata.last_left_at.getTime() > member.joinedAt.getTime()) return null;
		return await mapGuildMemberToResponse(member, this.userCacheService, requestCache);
	}

	private async handleGuildCollectionRequest({
		guildId,
		collection,
		requestCache,
		afterUserId,
		limit,
	}: HandleGuildCollectionRequestParams): Promise<RpcResponseGuildCollectionData> {
		switch (collection) {
			case 'guild':
				return await this.handleGuildCollectionGuildRequest({guildId});
			case 'roles':
				return await this.handleGuildCollectionRolesRequest({guildId});
			case 'channels':
				return await this.handleGuildCollectionChannelsRequest({guildId, requestCache});
			case 'emojis':
				return await this.handleGuildCollectionEmojisRequest({guildId});
			case 'stickers':
				return await this.handleGuildCollectionStickersRequest({guildId});
			case 'soundboard_sounds':
				return await this.handleGuildCollectionSoundboardSoundsRequest({guildId});
			case 'members':
				return await this.handleGuildCollectionMembersRequest({guildId, requestCache, afterUserId, limit});
			case 'voice_states':
				return await this.handleGuildCollectionVoiceStatesRequest({guildId});
			case 'stage_instances':
				return {
					...this.createGuildCollectionResponse('stage_instances'),
					stage_instances: this.stageService ? await this.stageService.listGuildInstances(guildId) : [],
				};
			default: {
				const exhaustiveCheck: never = collection;
				throw new Error(`Unknown guild collection: ${String(exhaustiveCheck)}`);
			}
		}
	}

	private createGuildCollectionResponse(collection: RpcGuildCollectionType): RpcResponseGuildCollectionData {
		return {
			collection,
			guild: undefined,
			roles: undefined,
			channels: undefined,
			emojis: undefined,
			stickers: undefined,
			soundboard_sounds: undefined,
			members: undefined,
			voice_states: undefined,
			has_more: false,
			next_after_user_id: null,
		};
	}

	private async getGuildOrThrow(guildId: GuildID): Promise<Guild> {
		const guild = await this.guildRepository.findUnique(guildId);
		if (!guild) {
			throw new UnknownGuildError();
		}
		return guild;
	}

	private resolveGuildCollectionLimit(limit?: number): number {
		if (!limit || !Number.isInteger(limit) || limit < 1) {
			return GUILD_COLLECTION_DEFAULT_LIMIT;
		}
		return Math.min(limit, GUILD_COLLECTION_MAX_LIMIT);
	}

	private async handleGuildCollectionGuildRequest({
		guildId,
	}: {
		guildId: GuildID;
	}): Promise<RpcResponseGuildCollectionData> {
		const guild = await this.getGuildOrThrow(guildId);
		await this.ensureThreadPermissionsSeeded(guildId);
		const repairedMemberCountGuild = (await this.guildRepository.syncMemberCount(guildId)) ?? guild;

		const repairedBannerGuild = await this.repairGuildAssetDimensions(
			repairedMemberCountGuild,
			'banner',
			'banners',
			'Failed to repair guild banner height',
			(width, height) => ({banner_height: height, banner_width: width}),
		);
		const repairedSplashGuild = await this.repairGuildAssetDimensions(
			repairedBannerGuild,
			'splash',
			'splashes',
			'Failed to repair guild splash dimensions',
			(width, height) => ({splash_height: height, splash_width: width}),
		);
		const repairedEmbedSplashGuild = await this.repairGuildAssetDimensions(
			repairedSplashGuild,
			'embedSplash',
			'embed-splashes',
			'Failed to repair guild embed splash dimensions',
			(width, height) => ({embed_splash_height: height, embed_splash_width: width}),
		);
		const response = mapGuildToGuildResponse(repairedEmbedSplashGuild);
		return {
			...this.createGuildCollectionResponse('guild'),
			guild: response,
		};
	}

	private async ensureThreadPermissionsSeeded(guildId: GuildID): Promise<void> {
		try {
			await ensureGuildThreadPermissionsSeeded(this.channelRepository.threads, guildId);
		} catch (error) {
			Logger.warn({guildId: guildId.toString(), error}, 'Failed to ensure thread permissions are seeded');
		}
	}

	private async handleGuildCollectionRolesRequest({
		guildId,
	}: {
		guildId: GuildID;
	}): Promise<RpcResponseGuildCollectionData> {
		await this.getGuildOrThrow(guildId);
		const roles = await this.guildRepository.listRoles(guildId);
		return {
			...this.createGuildCollectionResponse('roles'),
			roles: roles.map(mapGuildRoleToResponse),
		};
	}

	private async handleGuildCollectionChannelsRequest({
		guildId,
		requestCache,
	}: {
		guildId: GuildID;
		requestCache: RequestCache;
	}): Promise<RpcResponseGuildCollectionData> {
		const guild = await this.getGuildOrThrow(guildId);
		const channels = await this.channelRepository.channelData.listGuildChannels(guildId, 'enrolled');
		const channelIds = new Set(channels.map((channel) => channel.id));
		let maintenanceChannelIds: Promise<ReadonlySet<ChannelID>> | null = null;
		const resolveMaintenanceChannelIds = () => {
			maintenanceChannelIds ??= this.resolveMaintenanceChannelIds(guildId, channelIds);
			return maintenanceChannelIds;
		};
		const repairedGuild = await this.repairDanglingChannelReferences({
			guild,
			channelIds,
			resolveMaintenanceChannelIds,
		});
		this.repairOrphanedInvitesAndWebhooks({
			guild: repairedGuild,
			channelIds,
			resolveMaintenanceChannelIds,
		}).catch((error) => {
			Logger.warn({guildId: guildId.toString(), error}, 'Failed to repair orphaned invites/webhooks');
		});
		const mappedChannels = await Promise.all(
			channels.map((channel) =>
				mapChannelToResponse({
					channel,
					currentUserId: null,
					userCacheService: this.userCacheService,
					requestCache,
				}),
			),
		);
		const threadGate = await resolveThreadGateRpcData(guildId);

		const channelsWithParentFields = await withThreadParentFieldsMany(
			this.channelRepository.threads,
			guildId,
			channels,
			mappedChannels,
		);
		return {
			...this.createGuildCollectionResponse('channels'),
			channels: channelsWithParentFields,
			...threadGate,
			thread_only_channels: channelsWithParentFields.filter((channel) => THREAD_ONLY_CHANNEL_TYPES.has(channel.type)),
		};
	}

	private async handleGuildThreadFlipData({
		guildId,
		pagedMembers,
		requestCache,
	}: {
		guildId: GuildID;
		pagedMembers: boolean;
		requestCache: RequestCache;
	}): Promise<Extract<RpcResponse, {type: 'guild_thread_flip_data'}>['data']> {
		await this.getGuildOrThrow(guildId);
		const active = true;
		const [channels, roles, tainted] = await Promise.all([
			this.channelRepository.channelData.listGuildChannels(guildId, 'enrolled'),
			this.guildRepository.listRoles(guildId),
			isTainted(guildId),
		]);
		const configVersion = getChannelThreadsConfig().config_version;
		const mappedChannels = await Promise.all(
			channels.map((channel) =>
				mapChannelToResponse({channel, currentUserId: null, userCacheService: this.userCacheService, requestCache}),
			),
		);
		return {
			config_version: configVersion,
			thread_gate: {active, config_version: configVersion},
			thread_tainted: tainted,
			channels: mappedChannels,
			roles: roles.map(mapGuildRoleToResponse),
			...(active
				? await loadThreadCollectionRpcData(
						this.channelRepository,
						guildId,
						channels.filter((channel) => channel.isThreadParent()),
						{members: !pagedMembers},
					)
				: {}),
		};
	}

	private async handleGuildCollectionEmojisRequest({
		guildId,
	}: {
		guildId: GuildID;
	}): Promise<RpcResponseGuildCollectionData> {
		await this.getGuildOrThrow(guildId);
		const emojis = await this.guildRepository.listEmojis(guildId);
		return {
			...this.createGuildCollectionResponse('emojis'),
			emojis: emojis.map(mapGuildEmojiToResponse),
		};
	}

	private async handleGuildCollectionStickersRequest({
		guildId,
	}: {
		guildId: GuildID;
	}): Promise<RpcResponseGuildCollectionData> {
		await this.getGuildOrThrow(guildId);
		const stickers = await this.guildRepository.listStickers(guildId);
		const migratedStickers = await this.migrateGuildStickersForRpc(guildId, stickers);
		return {
			...this.createGuildCollectionResponse('stickers'),
			stickers: migratedStickers.map(mapGuildStickerToResponse),
		};
	}

	private async handleGuildCollectionSoundboardSoundsRequest({
		guildId,
	}: {
		guildId: GuildID;
	}): Promise<RpcResponseGuildCollectionData> {
		if (!(await isSoundboardEnabled())) {
			return {...this.createGuildCollectionResponse('soundboard_sounds'), soundboard_sounds: []};
		}
		const guild = await this.getGuildOrThrow(guildId);
		const sounds = await this.guildRepository.listSoundboardSounds(guildId);
		return {
			...this.createGuildCollectionResponse('soundboard_sounds'),
			soundboard_sounds: mapGuildSoundboardSoundsToGatewayResponse(
				sounds,
				resolveGuildSoundboardSlots(this.limitConfigService, guild.features),
			),
		};
	}

	private async handleGuildCollectionMembersRequest({
		guildId,
		requestCache,
		afterUserId,
		limit,
	}: {
		guildId: GuildID;
		requestCache: RequestCache;
		afterUserId?: UserID;
		limit?: number;
	}): Promise<RpcResponseGuildCollectionData> {
		if (!afterUserId) {
			await this.getGuildOrThrow(guildId);
		}
		const chunkSize = this.resolveGuildCollectionLimit(limit);
		const members = await this.guildRepository.listMembersPaginated(guildId, chunkSize + 1, afterUserId);
		const hasMore = members.length > chunkSize;
		const pageMembers = hasMore ? members.slice(0, chunkSize) : members;
		const mappedMembers = await this.mapRpcGuildMembers({guildId, members: pageMembers, requestCache});
		let nextAfterUserId: string | null = null;
		if (hasMore) {
			const lastMember = pageMembers[pageMembers.length - 1];
			if (!lastMember) {
				throw new Error('Failed to build next member collection cursor');
			}
			nextAfterUserId = lastMember.userId.toString();
		}
		return {
			...this.createGuildCollectionResponse('members'),
			members: mappedMembers,
			has_more: hasMore,
			next_after_user_id: nextAfterUserId,
		};
	}

	private async handleGuildCollectionVoiceStatesRequest({
		guildId,
	}: {
		guildId: GuildID;
	}): Promise<RpcResponseGuildCollectionData> {
		await this.getGuildOrThrow(guildId);
		const persistedVoiceStates = await this.kvClient.hgetall(this.guildVoiceStatesKey(guildId));
		const voiceStates = this.parsePersistedGuildVoiceStates(guildId, persistedVoiceStates);
		return {
			...this.createGuildCollectionResponse('voice_states'),
			voice_states: voiceStates,
		};
	}

	private guildVoiceStatesKey(guildId: GuildID): string {
		return `${VOICE_STATE_KV_KEY_PREFIX}${guildId.toString()}`;
	}

	private isPersistedVoiceState(value: unknown): value is PersistedVoiceState {
		if (typeof value !== 'object' || value === null || Array.isArray(value)) {
			return false;
		}
		const candidate = value as Record<string, unknown>;
		const hasGuildId = typeof candidate.guild_id === 'string' || candidate.guild_id === null;
		const hasChannelId = typeof candidate.channel_id === 'string' || candidate.channel_id === null;
		return (
			hasGuildId &&
			hasChannelId &&
			typeof candidate.user_id === 'string' &&
			typeof candidate.mute === 'boolean' &&
			typeof candidate.deaf === 'boolean' &&
			typeof candidate.self_mute === 'boolean' &&
			typeof candidate.self_deaf === 'boolean'
		);
	}

	private parsePersistedGuildVoiceStates(
		guildId: GuildID,
		persistedVoiceStates: Record<string, string>,
	): Array<PersistedVoiceState> {
		const voiceStates: Array<PersistedVoiceState> = [];
		for (const [connectionId, serializedVoiceState] of Object.entries(persistedVoiceStates)) {
			try {
				const parsed = JSON.parse(serializedVoiceState);
				if (!this.isPersistedVoiceState(parsed)) {
					Logger.warn(
						{guildId: guildId.toString(), connectionId},
						'Dropping malformed persisted guild voice state payload',
					);
					continue;
				}
				const {persist_order: _persistOrder, ...voiceState} = parsed as PersistedVoiceState & {persist_order?: unknown};
				voiceStates.push({
					...voiceState,
					connection_id:
						typeof parsed.connection_id === 'string' && parsed.connection_id.length > 0
							? parsed.connection_id
							: connectionId,
					guild_id: guildId.toString(),
				});
			} catch (error) {
				Logger.warn(
					{guildId: guildId.toString(), connectionId, error},
					'Failed to decode persisted guild voice state payload',
				);
			}
		}
		return voiceStates;
	}

	private async persistGuildVoiceState(params: {
		guildId: GuildID;
		voiceState: PersistedVoiceState;
		order: PersistOrder | null;
	}): Promise<void> {
		const {guildId, voiceState, order} = params;
		const connectionId = voiceState.connection_id;
		if (!connectionId || connectionId.length === 0) {
			return;
		}
		const key = this.guildVoiceStatesKey(guildId);
		const normalizedVoiceState: PersistedVoiceState = {
			...voiceState,
			guild_id: guildId.toString(),
			connection_id: connectionId,
		};
		if (order === null) {
			await this.kvClient.hset(key, connectionId, JSON.stringify(normalizedVoiceState));
			return;
		}
		await this.withGuildVoiceStateLock(guildId, connectionId, async () => {
			if (await this.isStaleGuildVoiceStateWrite(guildId, connectionId, order)) return;
			await this.kvClient.hset(key, connectionId, JSON.stringify({...normalizedVoiceState, persist_order: order}));
		});
	}

	private async isStaleGuildVoiceStateWrite(
		guildId: GuildID,
		connectionId: string,
		order: PersistOrder,
	): Promise<boolean> {
		const [[row], tombstone] = await Promise.all([
			this.kvClient.hmget(this.guildVoiceStatesKey(guildId), connectionId),
			this.kvClient.get(this.guildVoiceStateTombstoneKey(guildId, connectionId)),
		]);
		const stored = [persistOrderOfRow(row ?? null), persistOrderOfJson(tombstone)];
		return stored.some((found) => found !== null && isLaterOrder(found, order));
	}

	private async withGuildVoiceStateLock(guildId: GuildID, connectionId: string, write: () => Promise<void>) {
		const lockKey = `${VOICE_STATE_LOCK_KEY_PREFIX}${guildId.toString()}:${connectionId}`;
		const token = randomUUID();
		for (let attempt = 0; !(await this.kvClient.acquireLock(lockKey, token, VOICE_STATE_LOCK_TTL_SECONDS)); attempt++) {
			if (attempt + 1 >= VOICE_STATE_LOCK_ATTEMPTS) {
				throw new Error('Guild voice state write lock is busy');
			}
			await sleep(VOICE_STATE_LOCK_RETRY_MS);
		}
		try {
			await write();
		} finally {
			await this.kvClient.releaseLock(lockKey, token);
		}
	}

	private guildVoiceStateTombstoneKey(guildId: GuildID, connectionId: string): string {
		return `${VOICE_STATE_TOMBSTONE_KEY_PREFIX}${guildId.toString()}:${connectionId}`;
	}

	private async persistGuildVoiceStatesBulk(params: {
		guildId: GuildID;
		upserts: ReadonlyArray<VoiceStateResponse>;
		removes: ReadonlyArray<string>;
	}): Promise<void> {
		const key = this.guildVoiceStatesKey(params.guildId);
		const pipeline = this.kvClient.pipeline();
		let commands = 0;
		for (const voiceState of params.upserts) {
			const connectionId = voiceState.connection_id;
			if (!connectionId) continue;
			pipeline.hset(
				key,
				connectionId,
				JSON.stringify({...voiceState, guild_id: params.guildId.toString(), connection_id: connectionId}),
			);
			commands += 1;
		}
		if (params.removes.length > 0) {
			pipeline.hdel(key, ...params.removes);
			commands += 1;
		}
		if (commands === 0) return;
		const results = await pipeline.exec();
		const failed = results.find(([error]) => error !== null);
		if (failed?.[0]) throw failed[0];
	}

	private async removeGuildVoiceState(params: {
		guildId: GuildID;
		connectionId: string;
		order: PersistOrder | null;
	}): Promise<void> {
		const {guildId, connectionId, order} = params;
		const key = this.guildVoiceStatesKey(guildId);
		if (order === null) {
			await this.kvClient.hdel(key, connectionId);
			return;
		}
		await this.withGuildVoiceStateLock(guildId, connectionId, async () => {
			if (await this.isStaleGuildVoiceStateWrite(guildId, connectionId, order)) return;
			await this.kvClient.setex(
				this.guildVoiceStateTombstoneKey(guildId, connectionId),
				VOICE_STATE_TOMBSTONE_TTL_SECONDS,
				JSON.stringify(order),
			);
			await this.kvClient.hdel(key, connectionId);
		});
	}

	private async migrateGuildStickersForRpc(
		guildId: GuildID,
		stickers: Array<GuildSticker>,
	): Promise<Array<GuildSticker>> {
		const needsMigration = stickers.filter((sticker) => sticker.animated === null || sticker.animated === undefined);
		if (needsMigration.length === 0) {
			return stickers;
		}
		Logger.info({count: needsMigration.length, guildId}, 'Migrating sticker animated fields');
		const migrated = await Promise.all(needsMigration.map((sticker) => this.migrateStickerAnimated(sticker)));
		return stickers.map((sticker) => {
			const migratedSticker = migrated.find((candidate) => candidate.id === sticker.id);
			return migratedSticker ?? sticker;
		});
	}

	private async getUserData({
		userId,
		includePrivateChannels = true,
		favoritesCapable = false,
		timingSteps,
	}: GetUserDataParams): Promise<UserData | null> {
		const timeUserDataStep = <T>(name: string, operation: () => Promise<T>): Promise<T> =>
			timingSteps ? timeRpcStep(timingSteps, name, operation) : operation();
		const user = await timeUserDataStep('find_user', async () => this.userRepository.findUnique(userId));
		if (!user) return null;
		if (user.isBot) {
			const guildIds = await timeUserDataStep('get_user_guild_ids', async () =>
				this.userRepository.getUserGuildIds(userId),
			);
			return {
				user,
				settings: null,
				guildSettings: [],
				notes: new Map(),
				readStates: [],
				guildIds,
				privateChannels: [],
				relationships: [],
				favoriteMemes: [],
				favorites: null,
				pinnedDMs: [],
				webAuthnCredentials: [],
			};
		}
		const [
			settingsResult,
			notes,
			readStates,
			guildIds,
			relationships,
			favoriteMemes,
			pinnedDMs,
			webAuthnCredentials,
			guildSettings,
			privateChannels,
		] = await Promise.all([
			timeUserDataStep('find_settings', async () => this.userRepository.findSettings(userId)),
			timeUserDataStep('get_user_notes', async () => this.userRepository.getUserNotes(userId)),
			timeUserDataStep('get_read_states', async () => this.readStateService.getReadStates(userId)),
			timeUserDataStep('get_user_guild_ids', async () => this.userRepository.getUserGuildIds(userId)),
			timeUserDataStep('list_relationships', async () => this.userRepository.listRelationships(userId)),
			timeUserDataStep('list_favorite_memes', async () => this.loadSavedMedia(user, favoritesCapable)),
			timeUserDataStep('get_pinned_dms', async () => this.userRepository.getPinnedDms(userId)),
			timeUserDataStep('list_webauthn_credentials', async () => this.userRepository.listWebAuthnCredentials(userId)),
			timeUserDataStep('find_all_guild_settings', async () => this.userRepository.findAllGuildSettings(userId)),
			includePrivateChannels
				? timeUserDataStep('list_private_channels', async () => this.userRepository.listPrivateChannels(userId))
				: Promise.resolve<Array<Channel>>([]),
		]);
		let settings = settingsResult;
		if (settings) {
			const needsIncomingCallRepair = settings.incomingCallFlags === 0;
			const needsGroupDmRepair = settings.groupDmAddPermissionFlags === 0;
			if (needsIncomingCallRepair || needsGroupDmRepair) {
				const isAdult = canUserAccessNsfwContent({
					isBot: false,
					dateOfBirth: user.dateOfBirth,
					traits: user.traits,
				});
				const baseRow = settings.toRow();
				const updatedRow = {
					...baseRow,
					...(needsIncomingCallRepair && {
						incoming_call_flags: isAdult ? IncomingCallFlags.EVERYONE : IncomingCallFlags.FRIENDS_ONLY,
					}),
					...(needsGroupDmRepair && {group_dm_add_permission_flags: GroupDmAddPermissionFlags.FRIENDS_ONLY}),
				};
				await timeUserDataStep('repair_user_settings_defaults', async () =>
					this.userRepository.upsertSettings(updatedRow, baseRow),
				);
				settings = new UserSettings(updatedRow);
			}
		}
		return {
			user,
			settings,
			guildSettings,
			notes,
			readStates,
			guildIds: isDateOfBirthEnforced(user) ? [] : guildIds,
			privateChannels,
			relationships,
			favoriteMemes: favoriteMemes.memes,
			favorites: favoriteMemes.favorites,
			pinnedDMs,
			webAuthnCredentials,
		};
	}

	private async loadSavedMedia(
		user: User,
		favoritesCapable: boolean,
	): Promise<{memes: Array<FavoriteMemeResponse> | null; favorites: FavoritesStateResponse | null}> {
		try {
			const favorites = getFavorites();
			if (favoritesCapable) {
				return {memes: [], favorites: await favorites.service.getState(user)};
			}
			const rows = await favorites.legacy.memesView(user.id);
			return {memes: rows.map(mapFavoriteItemToFavoriteMeme), favorites: null};
		} catch (error) {
			Logger.error(
				{userId: user.id.toString(), favoritesCapable, error},
				'Failed to load favorites for session, sending ready without them',
			);
			return {memes: favoritesCapable ? [] : null, favorites: null};
		}
	}

	private async ensurePrivateChannelsWithinLimit(params: {
		user: User;
		channels: Array<Channel>;
		steps?: RpcTimingSteps;
	}): Promise<Array<Channel>> {
		const {user, channels, steps} = params;
		if (user.isBot) {
			return [];
		}
		const totalPrivateChannels = channels.length;
		const limit = timeRpcStepSync(steps ?? {}, 'resolve_private_channel_limit', () =>
			this.resolveLimitForUser(user, 'max_private_channels_per_user', MAX_PRIVATE_CHANNELS_PER_USER),
		);
		if (totalPrivateChannels <= limit) {
			return channels;
		}
		const pinnedDmIds = new Set(
			await timeRpcStep(steps ?? {}, 'get_pinned_dms_for_limit', async () => this.userRepository.getPinnedDms(user.id)),
		);
		const toClose = totalPrivateChannels - limit;
		const channelsToClose = timeRpcStepSync(steps ?? {}, 'select_private_channels_to_close', () =>
			channels
				.filter((channel) => channel.type === ChannelTypes.DM && !pinnedDmIds.has(channel.id))
				.sort((a, b) => {
					const aValue = a.lastMessageId ?? 0n;
					const bValue = b.lastMessageId ?? 0n;
					if (aValue < bValue) return -1;
					if (aValue > bValue) return 1;
					return 0;
				})
				.slice(0, toClose),
		);
		await timeRpcStep(steps ?? {}, 'close_private_channels_over_limit', async () => {
			await Promise.all(channelsToClose.map((channel) => this.userRepository.closeDmForUser(user.id, channel.id)));
		});
		if (channelsToClose.length < toClose) {
			Logger.warn(
				{
					user_id: user.id.toString(),
					total_private_channels: totalPrivateChannels,
					required_closures: toClose,
					actual_closures: channelsToClose.length,
				},
				'Unable to close enough DMs to satisfy private channel limit',
			);
		}
		if (channelsToClose.length === 0) {
			return channels;
		}
		const closedChannelIds = new Set(channelsToClose.map((channel) => channel.id));
		return channels.filter((channel) => !closedChannelIds.has(channel.id));
	}

	private resolveLimitForUser(user: User | null, key: LimitKey, fallback: number): number {
		const ctx = createLimitMatchContext({user});
		return resolveLimitSafe(this.limitConfigService.getConfigSnapshot(), ctx, key, fallback);
	}

	private async getUserGuildSettings(params: {userIds: Array<UserID>; guildId: GuildID}): Promise<{
		user_guild_settings: Array<UserGuildSettings | null>;
	}> {
		const {userIds, guildId} = params;
		const actualGuildId = guildId === createGuildID(0n) ? null : guildId;
		const settled = await allSettledWithConcurrency(userIds, RPC_RESPONSE_MAP_CONCURRENCY, (userId) =>
			this.userRepository.findGuildSettings(userId, actualGuildId),
		);
		const userGuildSettings: Array<UserGuildSettings | null> = [];
		for (const result of settled) {
			if (result.status === 'rejected') {
				throw result.reason;
			}
			userGuildSettings.push(result.value);
		}
		return {user_guild_settings: userGuildSettings};
	}

	private async getPushSubscriptions(params: {userIds: Array<UserID>; ageRestricted: boolean}): Promise<
		Record<
			string,
			Array<{
				subscription_id: string;
				endpoint: string;
				p256dh_key: string | null;
				auth_key: string | null;
				platform: string;
				app_id: string | null;
				provider_environment: string | null;
				thread_channels?: true;
			}>
		>
	> {
		const {userIds, ageRestricted} = params;
		const subscriptionsMap = await this.userRepository.getBulkPushSubscriptions(userIds);
		const iosLocked = ageRestricted ? await this.usersWithoutIosMatureContent(subscriptionsMap) : new Set<UserID>();
		const result: Record<
			string,
			Array<{
				subscription_id: string;
				endpoint: string;
				p256dh_key: string | null;
				auth_key: string | null;
				platform: string;
				app_id: string | null;
				provider_environment: string | null;
				thread_channels?: true;
			}>
		> = {};
		for (const [userId, allSubscriptions] of subscriptionsMap.entries()) {
			const devices = dedupePushDevices(allSubscriptions);
			const subscriptions = iosLocked.has(userId)
				? devices.filter((sub) => !IOS_APP_PUSH_PLATFORMS.has(sub.platform))
				: devices;
			result[userId.toString()] = subscriptions.map((sub) => ({
				subscription_id: sub.subscriptionId,
				endpoint: sub.endpoint,
				p256dh_key: sub.p256dhKey,
				auth_key: sub.authKey,
				platform: sub.platform,
				app_id: sub.appId,
				provider_environment: sub.providerEnvironment,
				...(sub.threadChannels ? {thread_channels: true as const} : {}),
			}));
		}
		return result;
	}

	private async usersWithoutIosMatureContent(
		subscriptionsMap: Map<UserID, Array<PushSubscription>>,
	): Promise<Set<UserID>> {
		const iosUserIds = Array.from(subscriptionsMap.entries())
			.filter(([, subscriptions]) => subscriptions.some((sub) => IOS_APP_PUSH_PLATFORMS.has(sub.platform)))
			.map(([userId]) => userId);
		const settled = await allSettledWithConcurrency(iosUserIds, RPC_RESPONSE_MAP_CONCURRENCY, (userId) =>
			this.userRepository.findSettings(userId),
		);
		const locked = new Set<UserID>();
		for (const [index, settings] of settled.entries()) {
			if (settings.status === 'rejected' || settings.value?.allowMatureContentOnIos !== true) {
				locked.add(iosUserIds[index]!);
			}
		}
		return locked;
	}

	private async getBadgeCounts(params: {userIds: Array<UserID>}): Promise<Record<string, number>> {
		const {userIds} = params;
		const uniqueUserIds = Array.from(new Set(userIds)) as Array<UserID>;
		const badgeCounts: Record<string, number> = {};
		await Promise.all(
			uniqueUserIds.map(async (userId) => {
				const readStates = await this.readStateService.getReadStates(userId);
				const totalMentions = readStates.reduce((sum, state) => sum + state.mentionCount, 0);
				badgeCounts[userId.toString()] = totalMentions;
			}),
		);
		return badgeCounts;
	}

	private async deletePushSubscriptions(params: {
		subscriptions: Array<{
			userId: UserID;
			subscriptionId: string;
		}>;
	}): Promise<{
		success: boolean;
	}> {
		const {subscriptions} = params;
		await Promise.all(
			subscriptions.map((sub) => this.userRepository.deletePushSubscription(sub.userId, sub.subscriptionId)),
		);
		return {success: true};
	}

	private async resolveMaintenanceChannelIds(
		_guildId: GuildID,
		enrolledChannelIds: ReadonlySet<ChannelID>,
	): Promise<ReadonlySet<ChannelID>> {
		return enrolledChannelIds;
	}

	private async repairDanglingChannelReferences(params: {
		guild: Guild;
		channelIds: ReadonlySet<ChannelID>;
		resolveMaintenanceChannelIds: () => Promise<ReadonlySet<ChannelID>>;
	}): Promise<Guild> {
		const {guild} = params;
		const referencedChannelIds = [guild.systemChannelId, guild.rulesChannelId, guild.afkChannelId];
		if (referencedChannelIds.every((channelId) => channelId == null || params.channelIds.has(channelId))) {
			return guild;
		}
		const channelIds = await params.resolveMaintenanceChannelIds();
		const danglingSystemChannel = guild.systemChannelId != null && !channelIds.has(guild.systemChannelId);
		const danglingRulesChannel = guild.rulesChannelId != null && !channelIds.has(guild.rulesChannelId);
		const danglingAfkChannel = guild.afkChannelId != null && !channelIds.has(guild.afkChannelId);
		if (!danglingSystemChannel && !danglingRulesChannel && !danglingAfkChannel) {
			return guild;
		}
		Logger.info(
			{
				guildId: guild.id.toString(),
				danglingSystemChannel,
				danglingRulesChannel,
				danglingAfkChannel,
			},
			'Repairing dangling guild channel references',
		);
		const patch: {
			system_channel_id?: null;
			rules_channel_id?: null;
			afk_channel_id?: null;
		} = {};
		if (danglingSystemChannel) patch.system_channel_id = null;
		if (danglingRulesChannel) patch.rules_channel_id = null;
		if (danglingAfkChannel) patch.afk_channel_id = null;
		return this.guildRepository.upsertPartial(guild.id, patch, guild.toRow());
	}

	private async repairGuildAssetDimensions(
		guild: Guild,
		asset: 'banner' | 'splash' | 'embedSplash',
		prefix: string,
		failureMessage: string,
		toPatch: (width: number, height: number) => Parameters<GuildRepository['upsertPartial']>[1],
	): Promise<Guild> {
		const hash = guild[`${asset}Hash`];
		if (!hash || (guild[`${asset}Width`] != null && guild[`${asset}Height`] != null)) return guild;
		const s3Key = `${prefix}/${guild.id}/${stripAnimationPrefix(hash)}`;
		try {
			const object = await this.storageService.readObject(Config.s3.buckets.cdn, s3Key);
			const metadata = await sharp(object).metadata();
			const height = metadata.height ?? null;
			const width = metadata.width ?? null;
			if (height == null || width == null) return guild;
			return await this.guildRepository.upsertPartial(guild.id, toPatch(width, height), guild.toRow());
		} catch (error) {
			Logger.warn({guildId: guild.id, error}, failureMessage);
			return guild;
		}
	}

	private async repairOrphanedInvitesAndWebhooks(params: {
		guild: Guild;
		channelIds: ReadonlySet<ChannelID>;
		resolveMaintenanceChannelIds: () => Promise<ReadonlySet<ChannelID>>;
	}): Promise<void> {
		const {guild} = params;
		const vanityInviteCode = guild.vanityUrlCode ? vanityCodeToInviteCode(guild.vanityUrlCode) : null;
		const [invites, webhooks] = await Promise.all([
			this.inviteRepository.listGuildInvites(guild.id),
			this.webhookRepository.listByGuild(guild.id),
		]);
		const findOrphans = (channelIds: ReadonlySet<ChannelID>) => ({
			invites: invites.filter((invite) => {
				if (!invite.channelId) {
					return false;
				}
				if (vanityInviteCode && invite.code === vanityInviteCode) {
					return false;
				}
				return !channelIds.has(invite.channelId);
			}),
			webhooks: webhooks.filter((webhook) => {
				if (!webhook.channelId) {
					return false;
				}
				return !channelIds.has(webhook.channelId);
			}),
		});
		let orphans = findOrphans(params.channelIds);
		if (orphans.invites.length > 0 || orphans.webhooks.length > 0) {
			orphans = findOrphans(await params.resolveMaintenanceChannelIds());
		}
		const orphanedInvites = orphans.invites;
		const orphanedWebhooks = orphans.webhooks;
		if (orphanedInvites.length > 0) {
			Logger.info(
				{
					guildId: guild.id.toString(),
					count: orphanedInvites.length,
					codes: orphanedInvites.map((i) => i.code),
				},
				'Repairing orphaned invites',
			);
			await Promise.all(
				orphanedInvites.map(async (invite) => {
					await this.inviteRepository.delete(invite.code);
					await enqueueEndGuildVisitsForCode(guild.id, invite.code);
				}),
			);
		}
		if (orphanedWebhooks.length > 0) {
			Logger.info(
				{
					guildId: guild.id.toString(),
					count: orphanedWebhooks.length,
					webhookIds: orphanedWebhooks.map((w) => w.id.toString()),
				},
				'Repairing orphaned webhooks',
			);
			await Promise.all(orphanedWebhooks.map((webhook) => this.webhookRepository.delete(webhook.id)));
		}
	}

	private async getUserBlockedIds(params: {userIds: Array<UserID>}): Promise<Record<string, Array<string>>> {
		const {userIds} = params;
		const settled = await allSettledWithConcurrency(userIds, RPC_RESPONSE_MAP_CONCURRENCY, (userId) =>
			this.userRepository.listBlockedUserIds(userId),
		);
		const result: Record<string, Array<string>> = {};
		for (const [index, settledBlockedIds] of settled.entries()) {
			if (settledBlockedIds.status === 'rejected') {
				throw settledBlockedIds.reason;
			}
			result[userIds[index]!.toString()] = settledBlockedIds.value.map((blockedUserId) => blockedUserId.toString());
		}
		return result;
	}

	private async getUsersAdultContentAllowed(userIds: Array<UserID>): Promise<Array<string>> {
		const users = await this.userRepository.listUsers(userIds);
		const adults = users.filter((user) => canUserAccessNsfwContent(user));
		const restrictedCountries = new Set(
			Config.instance.agePolicy.restricted
				.filter((geo) => geo.regionCode === null)
				.map((geo) => geo.countryCode.toUpperCase()),
		);
		if (restrictedCountries.size === 0) {
			return adults.map((user) => user.id.toString());
		}
		const settled = await allSettledWithConcurrency(adults, RPC_RESPONSE_MAP_CONCURRENCY, async (user) => {
			if (isMatureContentUnlocked(user)) return true;
			const sessions = await this.userRepository.listAuthSessions(user.id);
			const latest = sessions.reduce<(typeof sessions)[number] | null>(
				(newest, session) =>
					newest === null || session.approximateLastUsedAt > newest.approximateLastUsedAt ? session : newest,
				null,
			);
			const country = latest?.clientCountry?.toUpperCase() ?? null;
			return country === null || !restrictedCountries.has(country);
		});
		return adults
			.filter((_user, index) => {
				const allowed = settled[index]!;
				return allowed.status === 'fulfilled' && allowed.value;
			})
			.map((user) => user.id.toString());
	}

	private async kickTemporaryMember(params: {userId: UserID; guildIds: Array<GuildID>}): Promise<boolean> {
		const {userId, guildIds} = params;
		try {
			await Promise.all(
				guildIds.map(async (guildId) => {
					try {
						const [member, guild] = await Promise.all([
							this.guildRepository.getMember(guildId, userId),
							this.guildRepository.findUnique(guildId),
						]);
						if (member?.isTemporary && guild) {
							await this.guildRepository.deleteMember(guildId, userId);
							new GuildMemberSearchIndexService().deleteMember(guildId, userId);
							await this.guildRepository.syncMemberCount(guildId);
							await this.gatewayService.dispatchGuild({
								guildId,
								event: 'GUILD_MEMBER_REMOVE',
								data: {user: {id: userId.toString()}},
							});
							await this.gatewayService.leaveGuild({userId, guildId});
						}
					} catch (error) {
						Logger.error(
							{userId: userId.toString(), guildId: guildId.toString(), error},
							'Failed to kick temporary member from guild',
						);
						throw error;
					}
				}),
			);
			return true;
		} catch (error) {
			Logger.error(
				{userId: userId.toString(), guildIds: guildIds.map(String), error},
				'Failed to kick temporary member from multiple guilds',
			);
			return false;
		}
	}

	private async handleCallEnded(params: {
		channelId: ChannelID;
		messageId: bigint;
		participants: Array<UserID>;
		endedTimestamp: Date;
		requestCache: RequestCache;
	}): Promise<void> {
		const {channelId, messageId, participants, endedTimestamp} = params;
		const [message, channel] = await Promise.all([
			this.channelRepository.messages.getMessage(channelId, createMessageID(messageId)),
			this.channelRepository.channelData.findUnique(channelId),
		]);
		if (!message || !channel) {
			return;
		}
		if (message.type !== MessageTypes.CALL) {
			return;
		}
		const messageRow = message.toRow();
		const updatedMessage = await this.channelRepository.messages.upsertMessage({
			...messageRow,
			call: {
				participant_ids: new Set(participants),
				ended_timestamp: endedTimestamp,
			},
		});
		if (!updatedMessage) {
			return;
		}
		const participantIds = participants.filter((id) => channel.recipientIds.has(id));
		if (participantIds.length > 0) {
			await Promise.all(
				participantIds.map((participantId) =>
					this.readStateService
						.ackMessage({
							userId: participantId,
							channelId,
							messageId: createMessageID(messageId),
							mentionCount: 0,
							implicit: {unreadThrough: createMessageID(messageId)},
						})
						.catch((error) => {
							Logger.error(
								{
									userId: participantId.toString(),
									channelId: channelId.toString(),
									messageId: messageId.toString(),
									error,
								},
								'Failed to ack call message for participant on call end',
							);
							return null;
						}),
				),
			);
		}
		const messageResponse = await buildBroadcastMessageData({
			channel,
			message: updatedMessage,
		});
		for (const recipientId of channel.recipientIds) {
			await this.gatewayService.dispatchPresence({
				userId: recipientId,
				event: 'MESSAGE_UPDATE',
				data: messageResponse,
			});
		}
	}

	private async getDmChannel(params: {
		channelId: ChannelID;
		userId: UserID;
		requestCache: RequestCache;
	}): Promise<ChannelResponse | null> {
		const {channelId, userId, requestCache} = params;
		const channel = await this.channelRepository.channelData.findUnique(channelId);
		if (!channel) {
			return null;
		}
		if (!channel.recipientIds.has(userId)) {
			return null;
		}
		try {
			return await mapChannelToResponse({
				channel,
				currentUserId: userId,
				userCacheService: this.userCacheService,
				requestCache,
			});
		} catch (error) {
			if (this.isUnknownUserError(error)) {
				Logger.warn(
					{
						userId: userId.toString(),
						channelId: channelId.toString(),
					},
					'Skipping RPC get_dm_channel response with unknown user reference',
				);
				return null;
			}
			throw error;
		}
	}
}

interface PersistOrder {
	epoch: number;
	seq: number;
}

function persistOrderOf(request: {epoch?: number; seq?: number}): PersistOrder | null {
	return request.seq === undefined ? null : {epoch: request.epoch ?? 0, seq: request.seq};
}

function isLaterOrder(stored: PersistOrder, incoming: PersistOrder): boolean {
	return stored.epoch > incoming.epoch || (stored.epoch === incoming.epoch && stored.seq > incoming.seq);
}

function persistOrderOfRow(row: string | null): PersistOrder | null {
	const parsed = parseJsonObject(row);
	return parsed === null ? null : persistOrderOfValue(parsed.persist_order);
}

function persistOrderOfJson(text: string | null): PersistOrder | null {
	return persistOrderOfValue(parseJsonObject(text));
}

function persistOrderOfValue(value: unknown): PersistOrder | null {
	if (typeof value !== 'object' || value === null) return null;
	const {epoch, seq} = value as {epoch?: unknown; seq?: unknown};
	return typeof epoch === 'number' && typeof seq === 'number' ? {epoch, seq} : null;
}

function parseJsonObject(text: string | null): Record<string, unknown> | null {
	if (text === null) return null;
	try {
		const parsed: unknown = JSON.parse(text);
		return typeof parsed === 'object' && parsed !== null ? (parsed as Record<string, unknown>) : null;
	} catch {
		return null;
	}
}

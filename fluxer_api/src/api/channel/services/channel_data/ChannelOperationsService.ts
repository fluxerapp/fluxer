// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type ChannelID,
	createChannelID,
	createGuildID,
	createRoleID,
	createUserID,
	type GuildID,
	type RoleID,
	type UserID,
} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {ChannelAccess} from '@app/api/channel/services/AuthenticatedChannel';
import {
	enqueueChannelFollowerRemoval,
	scheduleDeletedChannelFollowerRemoval,
	withChannelFollowLock,
} from '@app/api/channel/services/ChannelFollowers';
import type {ChannelAuthService} from '@app/api/channel/services/channel_data/ChannelAuthService';
import type {ChannelUtilsService} from '@app/api/channel/services/channel_data/ChannelUtilsService';
import {dispatchChannelDelete, dispatchDmChannelDelete} from '@app/api/channel/services/group_dm/GroupDmHelpers';
import {isPersonalNotesChannelId} from '@app/api/channel/services/PersonalNotesChannelRepair';
import {dispatchThreadEvents} from '@app/api/channel/services/thread/ThreadDispatch';
import {
	loadConvertibleParentThreads,
	PARENT_CONVERSION_LOCK_TTL_SECONDS,
	retypedThreadEvents,
	retypeParentThreads,
} from '@app/api/channel/services/thread/ThreadParentConversion';
import {
	buildThreadParentPatch,
	loadThreadParentConfig,
	serializeThreadParentForAudit,
	type ThreadParentSettingsInput,
} from '@app/api/channel/services/thread/ThreadParentSettings';
import {enqueueDeleteChannelThreads} from '@app/api/channel/threads/ThreadJobs';
import {withRetryingLock} from '@app/api/channel/utils/RetryingLock';
import {valuesEqual} from '@app/api/database/CassandraVersionedUpdate';
import type {ChannelRow} from '@app/api/database/types/ChannelTypes';
import {
	isTainted,
	THREAD_FEATURE_CHANNEL_TYPES,
	type ThreadViewer,
	userViewerActive,
} from '@app/api/experiment/ChannelThreadsGate';
import {resolveExperimentTargeting} from '@app/api/experiment/ExperimentTargeting';
import type {GuildAuditLogService} from '@app/api/guild/GuildAuditLogService';
import {mapGuildToGuildResponse} from '@app/api/guild/GuildModel';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {assertCategoryCapacity, assertValidParentCategory} from '@app/api/guild/services/channel/ChannelHelpers';
import {requireGuildPermission} from '@app/api/guild/services/GuildMfaEnforcement';
import {hasThreadPermissionBits, resolveProtectedBitActor} from '@app/api/guild/services/ThreadPermissionBits';
import {enqueueEndGuildVisitsForCode} from '@app/api/guild/visits/GuildVisitLifecycle';
import {contentModerationService} from '@app/api/infrastructure/ContentModerationService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ILiveKitService} from '@app/api/infrastructure/ILiveKitService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {IVoiceRoomStore} from '@app/api/infrastructure/IVoiceRoomStore';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import type {InviteRepository} from '@app/api/invite/InviteRepository';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import {getWorkerService} from '@app/api/middleware/ServiceRegistry';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {Channel} from '@app/api/models/Channel';
import {ChannelPermissionOverwrite} from '@app/api/models/ChannelPermissionOverwrite';
import type {ThreadState} from '@app/api/models/ThreadState';
import {queueChannelMessageSearchDocumentDeletion} from '@app/api/search/MessageSearchIndexCleanup';
import {voiceLikeChannelConnectionLimit} from '@app/api/stage/StageChannelFields';
import {endStageForDeletedChannel} from '@app/api/stage/StageChannelLifecycle';
import {assertGuildHasStageChannels} from '@app/api/stage/StageChannelsGate';
import {getStageInstanceRepository} from '@app/api/stage/StageSingletons';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {serializeChannelForAudit} from '@app/api/utils/AuditSerializationUtils';
import {applyProtectedOverwriteBits, permissionWriteMask, protectedThreadBits} from '@app/api/utils/featureUtils';
import {overwriteAppliesToTarget, overwriteGrantedBits} from '@app/api/utils/PermissionUtils';
import {fluxerVoiceEnabledNow} from '@app/api/voice/FluxerVoiceActivation';
import {voiceOpsLegacyReplaceReady, voiceOpsRegionChanged} from '@app/api/voice/ops/VoiceOpsHooks';
import {enqueueVoiceQos} from '@app/api/voice/qos/VoiceQosHooks';
import {isRegionPickable, type VoiceAvailabilityService} from '@app/api/voice/VoiceAvailabilityService';
import type {VoiceRegionAvailability} from '@app/api/voice/VoiceModel';
import type {WebhookRepository} from '@app/api/webhook/WebhookRepository';
import {AuditLogActionType} from '@fluxer/constants/src/AuditLogActionType';
import {
	ANNOUNCEMENT_CONVERTIBLE_CHANNEL_TYPES,
	ChannelTypes,
	GUILD_TEXT_BASED_CHANNEL_TYPES,
	isGuildVoiceLikeChannelType,
	Permissions,
	WebhookTypes,
} from '@fluxer/constants/src/ChannelConstants';
import {ContentWarningLevel, clampVoiceChannelBitrate, GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {MODERATOR_VOTES_SETTING_CHANNEL_TYPES} from '@fluxer/constants/src/PollConstants';
import {resolveStageChannelBitrate} from '@fluxer/constants/src/StageConstants';
import {THREAD_ONLY_CHANNEL_TYPES} from '@fluxer/constants/src/ThreadConstants';
import {withImplicitThreadBits} from '@fluxer/constants/src/ThreadPermissionUtils';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {ChannelHasFollowedChannelsError} from '@fluxer/errors/src/domains/channel/ChannelHasFollowedChannelsError';
import {ChannelTypeConversionNotSupportedError} from '@fluxer/errors/src/domains/channel/ChannelTypeConversionNotSupportedError';
import {InvalidChannelTypeError} from '@fluxer/errors/src/domains/channel/InvalidChannelTypeError';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {CannotExecuteOnDmError} from '@fluxer/errors/src/domains/core/CannotExecuteOnDmError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {resolveVoiceP2pAssignment} from '@fluxer/schema/src/domains/admin/VoiceP2pSchemas';
import {ChannelNameType} from '@fluxer/schema/src/primitives/ChannelValidators';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import type {IRateLimitService} from '@pkgs/rate_limit/src/IRateLimitService';

const PURGE_CHANNEL_MESSAGES_DELAY_MS = 10_000;

export interface ChannelUpdateData {
	name?: string;
	topic?: string | null;
	url?: string | null;
	parent_id?: bigint | null;
	bitrate?: number | null;
	user_limit?: number | null;
	voice_connection_limit?: number | null;
	nsfw?: boolean;
	nsfw_override?: boolean | null;
	content_warning_level?: number;
	content_warning_text?: string | null;
	rate_limit_per_user?: number;
	permission_overwrites?: Array<{
		id: bigint;
		type: number;
		allow?: bigint;
		deny?: bigint;
	}> | null;
	rtc_region?: string | null;
	rtc_p2p?: boolean;
	moderators_see_anonymous_votes?: boolean;
	icon?: string | null;
	owner_id?: bigint | null;
	nicks?: Record<string, string | null> | null;
}

function assertOverwriteTarget(channel: Channel, viewer: ThreadViewer | undefined): void {
	if (!THREAD_FEATURE_CHANNEL_TYPES.has(channel.type)) return;
	const active = viewer !== undefined && channel.guildId !== null && userViewerActive(viewer);
	if (!active) throw new UnknownChannelError();
	if (channel.isThread()) throw new InvalidChannelTypeError();
}

export class ChannelOperationsService {
	private async persistOverwritesAndDispatch(
		channelId: ChannelID,
		applyChange: (overwrites: Channel['permissionOverwrites']) => void,
		requestCache: RequestCache,
		guildId: GuildID,
	): Promise<void> {
		const {current, updated} = await withRetryingLock(
			this.cacheService,
			`channel:${channelId}:overwrites`,
			async () => {
				const current = await this.channelRepository.channelData.findUnique(channelId);
				if (!current) throw new UnknownChannelError();
				const overwrites = new Map(current.permissionOverwrites ?? []);
				applyChange(overwrites);
				const updated = await this.channelRepository.channelData.upsert(
					{
						...current.toRow(),
						permission_overwrites: new Map(
							Array.from(overwrites.entries()).map(([id, ow]) => [id, ow.toPermissionOverwrite()]),
						),
					},
					current.toRow(),
				);
				return {current, updated};
			},
		);
		await this.channelUtilsService.dispatchChannelUpdate({channel: updated, requestCache: requestCache});
		if (current.type === ChannelTypes.GUILD_CATEGORY) {
			await this.propagatePermissionsToSyncedChildren({
				categoryChannel: updated,
				previousPermissionOverwrites: current.permissionOverwrites,
				guildId,
				requestCache: requestCache,
			});
		}
	}
	constructor(
		private channelRepository: ChannelRepository,
		private userRepository: UserRepository,
		private gatewayService: IGatewayService,
		private userCacheService: UserCacheService,
		private channelAuthService: ChannelAuthService,
		private channelUtilsService: ChannelUtilsService,
		private voiceRoomStore: IVoiceRoomStore,
		private liveKitService: ILiveKitService,
		private voiceAvailabilityService: VoiceAvailabilityService | null,
		private readonly guildAuditLogService: GuildAuditLogService,
		private inviteRepository: InviteRepository,
		private webhookRepository: WebhookRepository,
		private guildRepository: GuildRepository,
		private limitConfigService: LimitConfigService,
		private rateLimitService: IRateLimitService,
		private cacheService: ICacheService,
		private snowflakeService: ISnowflakeService,
	) {}

	private async assertVoiceP2pAssigned(userId: UserID, countryCode: string | null): Promise<void> {
		const config = await getInstanceConfigRepository().getVoiceP2pConfig();
		const user = config.enabled ? await this.userRepository.findUnique(userId) : null;
		if (
			user === null ||
			!resolveVoiceP2pAssignment(
				config,
				userId.toString(),
				await resolveExperimentTargeting(user, countryCode, [config]),
			).enabled
		) {
			throw InputValidationError.fromCode('rtc_p2p', ValidationErrorCodes.GUILD_FEATURE_NOT_TOGGLEABLE);
		}
	}

	async getChannel({
		userId,
		viewer,
		channelId,
		skipNsfwValidation,
		access,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		skipNsfwValidation?: boolean;
		access?: ChannelAccess;
	}): Promise<Channel> {
		const {channel} = await this.channelAuthService.getChannelAuthenticated({
			userId,
			channelId,
			viewer,
			skipNsfwValidation,
			access,
		});
		return channel;
	}

	async getPublicChannelData(channelId: ChannelID) {
		const channel = await this.channelRepository.channelData.findUnique(channelId);
		if (!channel) throw new UnknownChannelError();
		return channel;
	}

	async getChannelMemberCount(channelId: ChannelID): Promise<number> {
		const channel = await this.channelRepository.channelData.findUnique(channelId);
		if (!channel) throw new UnknownChannelError();
		return channel.recipientIds.size;
	}

	async getChannelSystem(channelId: ChannelID): Promise<Channel | null> {
		return await this.channelRepository.channelData.findUnique(channelId);
	}

	async editChannel({
		userId,
		viewer,
		channelId,
		data,
		clientFeatures,
		requestCache,
		auditLogReason,
		typeConversion,
		threadParent,
		countryCode,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		data: ChannelUpdateData;
		clientFeatures: ReadonlySet<string>;
		requestCache: RequestCache;
		auditLogReason: string | null;
		typeConversion?: ChannelTypeConversion | null;
		threadParent?: ThreadParentSettingsInput | null;
		countryCode?: string | null;
	}): Promise<Channel> {
		const {channel, guild, checkPermission} = await this.channelAuthService.getChannelAuthenticated({
			userId,
			channelId,
			viewer,
			skipNsfwValidation: true,
		});
		if (channel.type === ChannelTypes.GROUP_DM) {
			throw new InvalidChannelTypeError();
		}
		if (!guild) throw new MissingPermissionsError();
		await checkPermission(Permissions.MANAGE_CHANNELS);
		const nextType = resolveNextChannelType(channel, typeConversion ?? null);
		const guildIdValue = createGuildID(BigInt(guild.id));
		const parentConfig = await loadThreadParentConfig(this.channelRepository.threads, channel);
		const parentPatch = threadParent
			? await buildThreadParentPatch({
					channelType: channel.type,
					guildId: guildIdValue,
					input: threadParent,
					current: parentConfig,
					guildRepository: this.guildRepository,
					generateId: () => this.snowflakeService.generate(),
				})
			: null;
		contentModerationService.scanText(data.name ?? null, {
			userId,
			guildId: guildIdValue,
			channelId,
			messageId: null,
			surface: 'profile_field',
		});
		contentModerationService.scanText(data.topic ?? null, {
			userId,
			guildId: guildIdValue,
			channelId,
			messageId: null,
			surface: 'profile_field',
		});
		let channelName = data.name ?? channel.name;
		if (data.name !== undefined && (isTextNamedChannelType(channel.type) || channel.isThreadOnly())) {
			const hasFlexibleNamesEnabled = guild.features?.includes(GuildFeatures.TEXT_CHANNEL_FLEXIBLE_NAMES) ?? false;
			if (!hasFlexibleNamesEnabled) {
				channelName = ChannelNameType.parse(data.name);
			}
		}
		const voiceLike = isGuildVoiceLikeChannelType(channel.type);
		const stage = channel.type === ChannelTypes.GUILD_STAGE_VOICE;
		if (stage) assertGuildHasStageChannels(guild.features ?? []);
		if (stage && data.rtc_p2p === true) {
			throw InputValidationError.fromCode('rtc_p2p', ValidationErrorCodes.STAGE_CHANNEL_CANNOT_BE_PEER_TO_PEER);
		}
		if (data.rtc_region !== undefined && voiceLike) {
			await checkPermission(Permissions.UPDATE_RTC_REGION);
			if (data.rtc_region !== null && data.rtc_region !== channel.rtcRegion) {
				if (this.voiceAvailabilityService !== null) {
					const guildId = createGuildID(BigInt(guild.id));
					const availableRegions = this.voiceAvailabilityService.getAvailableRegions({
						requestingUserId: userId,
						guildId,
						guildFeatures: new Set(guild.features ?? []),
					});
					const regionAllowed = availableRegions.some(
						(region) => region.id === data.rtc_region && isRegionPickable(region),
					);
					if (!regionAllowed) {
						throw InputValidationError.fromCode('rtc_region', ValidationErrorCodes.INVALID_OR_RESTRICTED_RTC_REGION, {
							region: data.rtc_region ?? 'unknown',
						});
					}
				} else {
					const availableRegions = this.liveKitService
						.getRegionMetadata()
						.filter((region) => !region.hidden)
						.map((region) => region.id);
					if (availableRegions.length > 0 && !availableRegions.includes(data.rtc_region)) {
						throw InputValidationError.fromCode('rtc_region', ValidationErrorCodes.INVALID_RTC_REGION, {
							region: data.rtc_region ?? 'unknown',
							availableRegions: availableRegions.join(', '),
						});
					}
				}
			}
		}
		if (data.rtc_p2p === true && !channel.rtcP2p && channel.type === ChannelTypes.GUILD_VOICE) {
			await this.assertVoiceP2pAssigned(userId, countryCode ?? null);
		}
		const previousPermissionOverwrites = channel.permissionOverwrites;
		let permissionOverwrites = channel.permissionOverwrites;
		if (data.permission_overwrites !== undefined) {
			const guildId = createGuildID(BigInt(guild.id));
			await checkPermission(Permissions.MANAGE_ROLES);
			const isOwner = guild.owner_id === userId.toString();
			const gatewayPermissions = await this.gatewayService.getUserPermissions({
				guildId,
				userId,
				channelId: channel.id,
			});
			const actor = await resolveProtectedBitActor({
				guildId,
				userId,
				clientFeatures,
				viewer,
				isBot: async () => viewer.kind === 'user' && viewer.bot,
			});
			const writeMask = permissionWriteMask(actor);
			const channelPermissions = actor.threadBits ? withImplicitThreadBits(gatewayPermissions) : gatewayPermissions;
			const roleIds = await this.listRoleIds(guildId);
			permissionOverwrites = new Map();
			for (const [index, overwrite] of (data.permission_overwrites ?? []).entries()) {
				const type = overwrite.id === guildId ? 0 : overwrite.type;
				const targetId = type === 0 ? createRoleID(overwrite.id) : createUserID(overwrite.id);
				const existing = previousPermissionOverwrites?.get(targetId);
				const sameType = existing?.type === type;
				if (!sameType && !overwriteAppliesToTarget({id: overwrite.id, type}, guildId, roleIds)) {
					throw InputValidationError.fromCode(
						`permission_overwrites.${index}.id`,
						ValidationErrorCodes.INVALID_ROLE_ID,
						{roleId: overwrite.id.toString()},
					);
				}
				const protectedBits = applyProtectedOverwriteBits(
					{
						allow: (overwrite.allow ? BigInt(overwrite.allow) : 0n) & writeMask,
						deny: (overwrite.deny ? BigInt(overwrite.deny) : 0n) & writeMask,
					},
					{
						allow: sameType ? existing.allow : 0n,
						deny: sameType ? existing.deny : 0n,
					},
					actor,
				);
				permissionOverwrites.set(
					targetId,
					new ChannelPermissionOverwrite({
						type,
						allow_: protectedBits.allow,
						deny_: protectedBits.deny,
					}),
				);
			}
			const keptBits = protectedThreadBits(actor);
			if (keptBits !== 0n) {
				for (const [targetId, previous] of previousPermissionOverwrites ?? []) {
					if (permissionOverwrites.has(targetId)) continue;
					const allow = previous.allow & keptBits;
					const deny = previous.deny & keptBits;
					if (allow === 0n && deny === 0n) continue;
					permissionOverwrites.set(
						targetId,
						new ChannelPermissionOverwrite({type: previous.type, allow_: allow, deny_: deny}),
					);
				}
			}
			if (!isOwner) {
				const targetIds = new Set([...(previousPermissionOverwrites?.keys() ?? []), ...permissionOverwrites.keys()]);
				for (const targetId of targetIds) {
					const previous = previousPermissionOverwrites?.get(targetId);
					const grantedBits = overwriteGrantedBits(
						previous,
						permissionOverwrites.get(targetId),
						previous ? overwriteAppliesToTarget({id: targetId, type: previous.type}, guildId, roleIds) : true,
					);
					if ((grantedBits & ~keptBits & ~channelPermissions) !== 0n) {
						throw new MissingPermissionsError();
					}
				}
			}
		}
		let requestedParentId: ChannelID | null;
		if (data.parent_id !== undefined) {
			requestedParentId = data.parent_id ? createChannelID(data.parent_id) : null;
		} else {
			requestedParentId = channel.parentId;
		}
		if (data.parent_id !== undefined) {
			await this.validateParentCategory({
				guildId: guildIdValue,
				channel,
				parentId: requestedParentId,
				validateCapacity: requestedParentId !== null && requestedParentId !== (channel.parentId ?? null),
			});
		}
		let nextBitrate = channel.bitrate;
		if (data.bitrate !== undefined && channel.type === ChannelTypes.GUILD_VOICE) {
			nextBitrate = data.bitrate === null ? null : clampVoiceChannelBitrate(data.bitrate, guild.features ?? []);
		} else if (data.bitrate !== undefined && stage) {
			nextBitrate = resolveStageChannelBitrate(data.bitrate);
		}
		const updatedChannelData = {
			...channel.toRow(),
			type: nextType,
			name: channelName,
			topic: data.topic !== undefined ? data.topic : channel.topic,
			url: data.url !== undefined && channel.type === ChannelTypes.GUILD_LINK ? data.url : channel.url,
			parent_id: requestedParentId,
			bitrate: nextBitrate,
			user_limit: data.user_limit !== undefined && voiceLike ? data.user_limit : channel.userLimit,
			voice_connection_limit: voiceLikeChannelConnectionLimit(
				channel.type,
				data.voice_connection_limit ?? channel.voiceConnectionLimit,
			),
			rate_limit_per_user:
				data.rate_limit_per_user !== undefined && acceptsRateLimit(channel.type)
					? data.rate_limit_per_user
					: channel.rateLimitPerUser,
			nsfw: resolveNsfwOverrideWrite(channel, data),
			content_warning_level: resolveContentWarningLevelWrite(channel, data),
			content_warning_text: resolveContentWarningTextWrite(channel, data),
			rtc_region: data.rtc_region !== undefined && voiceLike ? data.rtc_region : channel.rtcRegion,
			rtc_p2p: data.rtc_p2p !== undefined && channel.type === ChannelTypes.GUILD_VOICE ? data.rtc_p2p : channel.rtcP2p,
			moderators_see_anonymous_votes:
				data.moderators_see_anonymous_votes !== undefined && MODERATOR_VOTES_SETTING_CHANNEL_TYPES.has(channel.type)
					? data.moderators_see_anonymous_votes
					: channel.moderatorsSeeAnonymousVotes,
			permission_overwrites:
				permissionOverwrites.size > 0
					? new Map(
							Array.from(permissionOverwrites.entries()).map(([targetId, overwrite]) => [
								targetId,
								overwrite.toPermissionOverwrite(),
							]),
						)
					: null,
		};
		const writeChannel = async (): Promise<Channel> => {
			const current = await this.channelRepository.channelData.findUnique(channelId);
			if (!current) throw new UnknownChannelError();
			const currentRow = current.toRow();
			return this.channelRepository.channelData.upsert(
				rebaseChangedColumns(updatedChannelData, channel.toRow(), currentRow),
				currentRow,
			);
		};
		let retypedThreads: Array<ThreadState> = [];
		const toAnnouncement =
			nextType === ChannelTypes.GUILD_ANNOUNCEMENT && channel.type !== ChannelTypes.GUILD_ANNOUNCEMENT;
		const updatedChannel =
			toAnnouncement || nextType !== channel.type
				? await withChannelFollowLock(
						this.cacheService,
						channelId,
						async () => {
							if (toAnnouncement) {
								const webhooks = await this.webhookRepository.listByChannel(channelId);
								if (webhooks.some((webhook) => webhook.type === WebhookTypes.CHANNEL_FOLLOWER)) {
									throw new ChannelHasFollowedChannelsError();
								}
							}
							const threads = await loadConvertibleParentThreads(
								this.channelRepository,
								guildIdValue,
								channel,
								nextType,
							);
							if (threads.length === 0) return writeChannel();
							const {parent, active} = await retypeParentThreads(
								this.channelRepository,
								threads,
								nextType,
								writeChannel,
							);
							retypedThreads = active;
							return parent;
						},
						PARENT_CONVERSION_LOCK_TTL_SECONDS,
					)
				: await writeChannel();
		if (updatedChannel.bitrate !== channel.bitrate) {
			enqueueVoiceQos({
				kind: 'channel',
				channelId: channelId.toString(),
				guildId: guildIdValue.toString(),
				channelEdit: true,
			});
		}
		if (channel.type === ChannelTypes.GUILD_ANNOUNCEMENT && nextType !== ChannelTypes.GUILD_ANNOUNCEMENT) {
			await enqueueChannelFollowerRemoval({sourceChannelId: channelId, reason: 'converted'});
		}
		if (parentPatch) await this.channelRepository.threads.patchParentConfig(guildIdValue, channel.id, parentPatch);
		const nextParentConfig = parentPatch
			? await loadThreadParentConfig(this.channelRepository.threads, updatedChannel)
			: parentConfig;
		if (
			data.rate_limit_per_user !== undefined &&
			acceptsRateLimit(channel.type) &&
			data.rate_limit_per_user !== channel.rateLimitPerUser
		) {
			try {
				await this.rateLimitService.clearLimitsByIdentifierPrefix(`slowmode:${channelId}:`);
				if (await isTainted(guildIdValue)) {
					await this.rateLimitService.clearLimitsByIdentifierPrefix(`slowmode-thread:${channelId}:`);
				}
			} catch (error) {
				Logger.error(
					{error, channelId: channelId.toString()},
					'Failed to clear slowmode rate-limit state on channel edit',
				);
			}
		}
		await this.channelUtilsService.dispatchChannelUpdate({channel: updatedChannel, requestCache});
		await dispatchThreadEvents(
			this.gatewayService,
			guildIdValue,
			await retypedThreadEvents(this.channelRepository, updatedChannel, retypedThreads),
		);
		if (channel.type === ChannelTypes.GUILD_CATEGORY && data.permission_overwrites !== undefined && guild) {
			await this.propagatePermissionsToSyncedChildren({
				categoryChannel: updatedChannel,
				previousPermissionOverwrites,
				guildId: createGuildID(BigInt(guild.id)),
				requestCache,
			});
		}
		if (
			data.rtc_region !== undefined &&
			isGuildVoiceLikeChannelType(channel.type) &&
			data.rtc_region !== channel.rtcRegion &&
			this.voiceRoomStore
		) {
			await this.handleRtcRegionSwitch({
				guildId: createGuildID(BigInt(guild.id)),
				channelId,
				regionId: data.rtc_region,
			});
		}
		const beforeSnapshot = {
			...serializeChannelForAudit(channel),
			...serializeThreadParentForAudit(channel.type, parentConfig),
		};
		const afterSnapshot = {
			...serializeChannelForAudit(updatedChannel),
			...serializeThreadParentForAudit(updatedChannel.type, nextParentConfig),
		};
		const changes = this.guildAuditLogService.computeChanges(beforeSnapshot, afterSnapshot);
		if (changes.length > 0) {
			const builder = this.guildAuditLogService
				.createBuilder(guildIdValue, userId)
				.withAction(AuditLogActionType.CHANNEL_UPDATE, channel.id.toString())
				.withReason(auditLogReason)
				.withMetadata({
					type: updatedChannel.type.toString(),
				})
				.withChanges(changes);
			try {
				await builder.commit();
			} catch (error) {
				Logger.error(
					{
						error,
						guildId: guildIdValue.toString(),
						userId: userId.toString(),
						action: AuditLogActionType.CHANNEL_UPDATE,
						targetId: channel.id.toString(),
					},
					'Failed to record guild audit log',
				);
			}
		}
		if (data.permission_overwrites !== undefined) {
			await this.guildAuditLogService.recordPermissionOverwriteDiff({
				guildId: guildIdValue,
				userId,
				channelId: updatedChannel.id,
				previous: previousPermissionOverwrites,
				next: updatedChannel.permissionOverwrites,
				reason: auditLogReason,
			});
		}
		return updatedChannel;
	}

	async deleteChannel({
		userId,
		viewer,
		channelId,
		requestCache,
		auditLogReason,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		requestCache: RequestCache;
		auditLogReason: string | null;
	}): Promise<void> {
		const {channel, guild, checkPermission} = await this.channelAuthService.getChannelAuthenticated({
			userId,
			channelId,
			viewer,
			skipNsfwValidation: true,
		});
		if (isPersonalNotesChannelId({userId, channelId})) {
			throw new CannotExecuteOnDmError();
		}
		if (guild) {
			await checkPermission(Permissions.MANAGE_CHANNELS);
			const guildId = createGuildID(BigInt(guild.id));
			if (channel.type === ChannelTypes.GUILD_CATEGORY) {
				const guildChannels = await this.channelRepository.channelData.listGuildChannels(guildId, 'maintenance');
				const childChannels = guildChannels.filter((ch: Channel) => ch.parentId === channelId);
				for (const childChannel of childChannels) {
					const childRow = childChannel.toRow();
					const updatedChild = await this.channelRepository.channelData.upsert(
						{...childRow, parent_id: null},
						childRow,
					);
					await this.channelUtilsService.dispatchChannelUpdate({channel: updatedChild, requestCache});
				}
			}
			await scheduleDeletedChannelFollowerRemoval({
				channel,
				crossposts: this.channelRepository.crossposts,
				copyMode: 'source_deleted',
			});
			const [channelInvites, channelWebhooks] = await Promise.all([
				this.inviteRepository.listChannelInvites(channelId),
				this.webhookRepository.listByChannel(channelId),
			]);
			await Promise.all([
				...channelInvites.map((invite) => this.inviteRepository.delete(invite.code)),
				...channelWebhooks.map((webhook) => this.webhookRepository.delete(webhook.id)),
			]);
			for (const invite of channelInvites) {
				if (invite.guildId) await enqueueEndGuildVisitsForCode(invite.guildId, invite.code);
			}
			await getWorkerService().addJob(
				'purgeChannelMessages',
				{channelId: channelId.toString()},
				{jobKey: `purge-channel-messages-${channelId}`, runAt: new Date(Date.now() + PURGE_CHANNEL_MESSAGES_DELAY_MS)},
			);
			queueChannelMessageSearchDocumentDeletion(channelId, {context: {source: 'channel_delete'}});
			await endStageForDeletedChannel({
				channel,
				gatewayService: this.gatewayService,
				repository: getStageInstanceRepository(),
			});
			await dispatchChannelDelete({
				gatewayService: this.gatewayService,
				userCacheService: this.userCacheService,
				channel,
				requestCache,
			});
			const guildIdValue = createGuildID(BigInt(guild.id));
			const changes = this.guildAuditLogService.computeChanges(serializeChannelForAudit(channel), null);
			const builder = this.guildAuditLogService
				.createBuilder(guildIdValue, userId)
				.withAction(AuditLogActionType.CHANNEL_DELETE, channel.id.toString())
				.withReason(auditLogReason)
				.withMetadata({
					type: channel.type.toString(),
				})
				.withChanges(changes);
			try {
				await builder.commit();
			} catch (error) {
				Logger.error(
					{
						error,
						guildId: guildIdValue.toString(),
						userId: userId.toString(),
						action: AuditLogActionType.CHANNEL_DELETE,
						targetId: channel.id.toString(),
					},
					'Failed to record guild audit log',
				);
			}
			await this.channelRepository.channelData.delete(channelId, guildId, channel.type);
			if (channel.isThreadParent() && (await isTainted(guildId, {fresh: true}))) {
				await enqueueDeleteChannelThreads(guildId, channelId);
				await this.channelRepository.threads.deleteParentConfig(guildId, channelId);
			}
			const guildModel = await this.guildRepository.findUnique(guildId);
			if (guildModel) {
				const guildRow = guildModel.toRow();
				const patch: Partial<typeof guildRow> = {};
				if (guildRow.system_channel_id === channelId) patch.system_channel_id = null;
				if (guildRow.rules_channel_id === channelId) patch.rules_channel_id = null;
				if (guildRow.afk_channel_id === channelId) patch.afk_channel_id = null;
				if (Object.keys(patch).length > 0) {
					const updatedGuild = await this.guildRepository.upsertPartial(guildId, patch, guildRow);
					await this.gatewayService.dispatchGuild({
						guildId,
						event: 'GUILD_UPDATE',
						data: mapGuildToGuildResponse(updatedGuild),
					});
				}
			}
		} else {
			await this.userRepository.closeDmForUser(userId, channelId);
			await dispatchDmChannelDelete({
				gatewayService: this.gatewayService,
				userCacheService: this.userCacheService,
				channel,
				userId,
				requestCache,
			});
		}
	}

	async getAvailableRtcRegions({
		userId,
		viewer,
		channelId,
	}: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
	}): Promise<Array<VoiceRegionAvailability>> {
		if (this.voiceAvailabilityService === null) {
			return [];
		}
		const {channel, guild} = await this.channelAuthService.getChannelAuthenticated({
			userId,
			channelId,
			viewer,
			skipNsfwValidation: true,
		});
		if (!isGuildVoiceLikeChannelType(channel.type)) {
			throw new InvalidChannelTypeError();
		}
		if (!guild) {
			return [];
		}
		const guildId = createGuildID(BigInt(guild.id));
		const regions = this.voiceAvailabilityService.getAvailableRegions({
			requestingUserId: userId,
			guildId,
			guildFeatures: new Set(guild.features ?? []),
		});
		const pickableRegions = regions.filter(isRegionPickable);
		return pickableRegions.sort((a, b) => a.name.localeCompare(b.name));
	}

	private async propagatePermissionsToSyncedChildren({
		categoryChannel,
		previousPermissionOverwrites,
		guildId,
		requestCache,
	}: {
		categoryChannel: Channel;
		previousPermissionOverwrites: Map<RoleID | UserID, ChannelPermissionOverwrite>;
		guildId: GuildID;
		requestCache: RequestCache;
	}): Promise<void> {
		const guildChannels = await this.channelRepository.channelData.listGuildChannels(guildId, 'maintenance');
		const childChannels = guildChannels.filter((ch: Channel) => ch.parentId === categoryChannel.id);
		const syncedChannels: Array<Channel> = [];
		for (const child of childChannels) {
			if (this.arePermissionsEqual(child.permissionOverwrites, previousPermissionOverwrites)) {
				syncedChannels.push(child);
			}
		}
		if (syncedChannels.length > 0) {
			await Promise.all(
				syncedChannels.map(async (child) => {
					const childRow = child.toRow();
					const updatedChild = await this.channelRepository.channelData.upsert(
						{
							...childRow,
							permission_overwrites: new Map(
								Array.from(categoryChannel.permissionOverwrites.entries()).map(([targetId, overwrite]) => [
									targetId,
									overwrite.toPermissionOverwrite(),
								]),
							),
						},
						childRow,
					);
					await this.channelUtilsService.dispatchChannelUpdate({channel: updatedChild, requestCache});
				}),
			);
		}
	}

	private arePermissionsEqual(
		perms1: Map<RoleID | UserID, ChannelPermissionOverwrite>,
		perms2: Map<RoleID | UserID, ChannelPermissionOverwrite>,
	): boolean {
		if (perms1.size !== perms2.size) return false;
		for (const [targetId, overwrite1] of perms1.entries()) {
			const overwrite2 = perms2.get(targetId);
			if (!overwrite2) return false;
			if (
				overwrite1.type !== overwrite2.type ||
				overwrite1.allow !== overwrite2.allow ||
				overwrite1.deny !== overwrite2.deny
			) {
				return false;
			}
		}
		return true;
	}

	private async handleRtcRegionSwitch({
		guildId,
		channelId,
		regionId,
	}: {
		guildId: GuildID;
		channelId: ChannelID;
		regionId: string | null;
	}): Promise<void> {
		if (!this.voiceRoomStore) {
			Logger.warn('[ChannelOperationsService] VoiceRoomStore not available, skipping region switch');
			return;
		}
		await this.voiceRoomStore.deleteRoomServer(guildId, channelId);
		if (fluxerVoiceEnabledNow()) {
			const moving = await voiceOpsRegionChanged({guildId, channelId, regionId, cause: 'guild_rtc_region'});
			if (!moving) await this.voiceRoomStore.fluxerVoice.delete(guildId, channelId);
			if (moving && (await voiceOpsLegacyReplaceReady())) return;
		}
		await this.gatewayService.switchVoiceRegion({guildId, channelId});
	}

	private async validateParentCategory(params: {
		guildId: GuildID;
		channel: Channel;
		parentId: ChannelID | null;
		validateCapacity: boolean;
	}): Promise<void> {
		if (params.parentId === null) {
			return;
		}
		if (params.channel.type === ChannelTypes.GUILD_CATEGORY) {
			throw InputValidationError.fromCode('parent_id', ValidationErrorCodes.CATEGORIES_CANNOT_HAVE_PARENTS);
		}
		const guildChannels = await this.channelRepository.channelData.listGuildChannels(params.guildId, 'enrolled');
		assertValidParentCategory(params.parentId, params.channel.type, guildChannels);
		if (params.validateCapacity) {
			await assertCategoryCapacity({
				gatewayService: this.gatewayService,
				guildRepository: this.guildRepository,
				limitConfigService: this.limitConfigService,
				...{guildId: params.guildId, categoryId: params.parentId},
			});
		}
	}

	private async listRoleIds(guildId: GuildID): Promise<Set<bigint>> {
		const roles = await this.guildRepository.listRoles(guildId);
		return new Set(roles.map((role) => role.id));
	}

	private async checkOverwritePermission(params: {
		guildId: GuildID;
		userId: UserID;
		channelId: ChannelID;
	}): Promise<void> {
		await requireGuildPermission(this.gatewayService, this.userRepository, {
			...params,
			permission: Permissions.MANAGE_ROLES,
		});
	}

	async setChannelPermissionOverwrite(params: {
		userId: UserID;
		channelId: ChannelID;
		overwriteId: bigint;
		overwrite: {
			type: number;
			allow_: bigint;
			deny_: bigint;
		};
		clientFeatures: ReadonlySet<string>;
		viewer?: ThreadViewer;
		requestCache: RequestCache;
		auditLogReason: string | null;
	}): Promise<void> {
		const channel = await this.channelRepository.channelData.findUnique(params.channelId);
		if (!channel?.guildId) throw new UnknownChannelError();
		assertOverwriteTarget(channel, params.viewer);
		await this.checkOverwritePermission({guildId: channel.guildId, userId: params.userId, channelId: channel.id});
		const userPermissions = await this.gatewayService.getUserPermissions({
			guildId: channel.guildId,
			userId: params.userId,
			channelId: channel.id,
		});
		const type = params.overwriteId === channel.guildId ? 0 : params.overwrite.type;
		const targetId = type === 0 ? createRoleID(params.overwriteId) : createUserID(params.overwriteId);
		const existing = channel.permissionOverwrites?.get(targetId);
		const sameType = existing?.type === type;
		const roleIds = await this.listRoleIds(channel.guildId);
		if (!sameType && !overwriteAppliesToTarget({id: params.overwriteId, type}, channel.guildId, roleIds)) {
			throw InputValidationError.fromCode('overwrite_id', ValidationErrorCodes.INVALID_ROLE_ID, {
				roleId: params.overwriteId.toString(),
			});
		}
		const actor = await resolveProtectedBitActor({
			guildId: channel.guildId,
			userId: params.userId,
			clientFeatures: params.clientFeatures,
			viewer: params.viewer,
			isBot: async () => (await this.userRepository.findUnique(params.userId))?.isBot ?? false,
		});
		const writeMask = permissionWriteMask(actor);
		const protectedBits = applyProtectedOverwriteBits(
			{
				allow: params.overwrite.allow_ & writeMask,
				deny: params.overwrite.deny_ & writeMask,
			},
			{
				allow: sameType ? existing.allow : 0n,
				deny: sameType ? existing.deny : 0n,
			},
			actor,
		);
		const sanitizedAllow = protectedBits.allow;
		const sanitizedDeny = protectedBits.deny;
		const hasAdministrator = (userPermissions & Permissions.ADMINISTRATOR) !== 0n;
		const grantedBits = overwriteGrantedBits(
			existing,
			{type, allow: sanitizedAllow, deny: sanitizedDeny},
			existing
				? overwriteAppliesToTarget({id: params.overwriteId, type: existing.type}, channel.guildId, roleIds)
				: true,
		);
		const effectivePermissions = actor.threadBits ? withImplicitThreadBits(userPermissions) : userPermissions;
		if (!hasAdministrator && (grantedBits & ~effectivePermissions) !== 0n) throw new MissingPermissionsError();
		const nextOverwrite = new ChannelPermissionOverwrite({
			type,
			allow_: sanitizedAllow,
			deny_: sanitizedDeny,
		});
		await this.persistOverwritesAndDispatch(
			channel.id,
			(overwrites) => {
				overwrites.set(targetId, nextOverwrite);
			},
			params.requestCache,
			channel.guildId,
		);
		await this.guildAuditLogService.recordPermissionOverwriteDiff({
			guildId: channel.guildId,
			userId: params.userId,
			channelId: channel.id,
			previous: existing ? new Map([[targetId, existing]]) : null,
			next: new Map([[targetId, nextOverwrite]]),
			reason: params.auditLogReason,
		});
	}

	async systemSetMemberOverwrite(params: {
		channelId: ChannelID;
		userId: UserID;
		allow: bigint | null;
		requestCache: RequestCache;
	}): Promise<void> {
		const channel = await this.channelRepository.channelData.findUnique(params.channelId);
		if (!channel?.guildId) throw new UnknownChannelError();
		const {userId, allow} = params;
		await this.persistOverwritesAndDispatch(
			channel.id,
			(overwrites) => {
				if (allow === null) {
					overwrites.delete(userId);
				} else {
					overwrites.set(userId, new ChannelPermissionOverwrite({type: 1, allow_: allow, deny_: 0n}));
				}
			},
			params.requestCache,
			channel.guildId,
		);
	}

	async deleteChannelPermissionOverwrite(params: {
		userId: UserID;
		channelId: ChannelID;
		overwriteId: bigint;
		clientFeatures?: ReadonlySet<string>;
		viewer?: ThreadViewer;
		requestCache: RequestCache;
		auditLogReason: string | null;
	}): Promise<void> {
		const channel = await this.channelRepository.channelData.findUnique(params.channelId);
		if (!channel?.guildId) throw new UnknownChannelError();
		assertOverwriteTarget(channel, params.viewer);
		await this.checkOverwritePermission({guildId: channel.guildId, userId: params.userId, channelId: channel.id});
		const removedRole = channel.permissionOverwrites?.get(createRoleID(params.overwriteId));
		const removedUser = channel.permissionOverwrites?.get(createUserID(params.overwriteId));
		const removed = removedRole ?? removedUser;
		const kept =
			removed && (hasThreadPermissionBits(removed.allow) || hasThreadPermissionBits(removed.deny))
				? protectedThreadBits(
						await resolveProtectedBitActor({
							guildId: channel.guildId,
							userId: params.userId,
							clientFeatures: params.clientFeatures ?? new Set(),
							viewer: params.viewer,
							isBot: async () => (await this.userRepository.findUnique(params.userId))?.isBot ?? false,
						}),
					)
				: 0n;
		if (removed) {
			const userPermissions = await this.gatewayService.getUserPermissions({
				guildId: channel.guildId,
				userId: params.userId,
				channelId: channel.id,
			});
			const hasAdministrator = (userPermissions & Permissions.ADMINISTRATOR) !== 0n;
			if (!hasAdministrator && (removed.deny & ~kept & ~userPermissions) !== 0n) throw new MissingPermissionsError();
		}
		await this.persistOverwritesAndDispatch(
			channel.id,
			(overwrites) => {
				overwrites.delete(createRoleID(params.overwriteId));
				overwrites.delete(createUserID(params.overwriteId));
				if (removed && kept !== 0n) {
					const removedTargetId =
						removed.type === 0 ? createRoleID(params.overwriteId) : createUserID(params.overwriteId);
					overwrites.set(
						removedTargetId,
						new ChannelPermissionOverwrite({
							type: removed.type,
							allow_: removed.allow & kept,
							deny_: removed.deny & kept,
						}),
					);
				}
			},
			params.requestCache,
			channel.guildId,
		);
		if (removed) {
			const removedTargetId = removed.type === 0 ? createRoleID(params.overwriteId) : createUserID(params.overwriteId);
			await this.guildAuditLogService.recordPermissionOverwriteDiff({
				guildId: channel.guildId,
				userId: params.userId,
				channelId: channel.id,
				previous: new Map([[removedTargetId, removed]]),
				next: null,
				reason: params.auditLogReason,
			});
		}
	}
}

export interface ChannelTypeConversion {
	from: number;
	to: number;
}

function rebaseChangedColumns(desired: ChannelRow, snapshot: ChannelRow, current: ChannelRow): ChannelRow {
	const next = {...current};
	for (const column of Object.keys(desired) as Array<keyof ChannelRow>) {
		if (!valuesEqual(desired[column], snapshot[column])) Object.assign(next, {[column]: desired[column]});
	}
	return next;
}

function resolveNextChannelType(channel: Channel, typeConversion: ChannelTypeConversion | null): number {
	if (typeConversion === null || typeConversion.to === channel.type) {
		return channel.type;
	}
	if (
		typeConversion.from !== channel.type ||
		!ANNOUNCEMENT_CONVERTIBLE_CHANNEL_TYPES.has(channel.type) ||
		!ANNOUNCEMENT_CONVERTIBLE_CHANNEL_TYPES.has(typeConversion.to)
	) {
		throw new ChannelTypeConversionNotSupportedError();
	}
	return typeConversion.to;
}

function isTextNamedChannelType(type: number): boolean {
	return type === ChannelTypes.GUILD_TEXT || type === ChannelTypes.GUILD_ANNOUNCEMENT;
}

function isWritableGuildChannel(type: number): boolean {
	return (
		type === ChannelTypes.GUILD_TEXT ||
		type === ChannelTypes.GUILD_ANNOUNCEMENT ||
		type === ChannelTypes.GUILD_VOICE ||
		type === ChannelTypes.GUILD_STAGE_VOICE ||
		type === ChannelTypes.GUILD_LINK ||
		type === ChannelTypes.GUILD_CATEGORY ||
		THREAD_ONLY_CHANNEL_TYPES.has(type)
	);
}

function acceptsRateLimit(type: number): boolean {
	return GUILD_TEXT_BASED_CHANNEL_TYPES.has(type) || THREAD_ONLY_CHANNEL_TYPES.has(type);
}

function resolveNsfwOverrideWrite(channel: Channel, data: ChannelUpdateData): boolean | null {
	if (!isWritableGuildChannel(channel.type)) {
		return channel.nsfwOverride;
	}
	if (data.nsfw_override !== undefined) {
		return data.nsfw_override;
	}
	if (data.nsfw !== undefined) {
		return data.nsfw === true ? true : null;
	}
	return channel.nsfwOverride;
}

function resolveContentWarningLevelWrite(channel: Channel, data: ChannelUpdateData): number {
	if (!isWritableGuildChannel(channel.type)) {
		return channel.contentWarningLevel;
	}
	if (data.content_warning_level === undefined) {
		return channel.contentWarningLevel;
	}
	return data.content_warning_level === ContentWarningLevel.CONTENT_WARNING
		? ContentWarningLevel.CONTENT_WARNING
		: ContentWarningLevel.INHERIT;
}

function resolveContentWarningTextWrite(channel: Channel, data: ChannelUpdateData): string | null {
	if (!isWritableGuildChannel(channel.type)) {
		return channel.contentWarningText;
	}
	if (data.content_warning_text === undefined) {
		return channel.contentWarningText;
	}
	const trimmed = data.content_warning_text == null ? null : data.content_warning_text.trim();
	return trimmed && trimmed.length > 0 ? trimmed : null;
}

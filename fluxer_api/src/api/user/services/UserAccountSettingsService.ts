// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {
	type ChannelID,
	createChannelID,
	createGuildID,
	createSoundboardSoundID,
	createUserID,
	type GuildID,
	type UserID,
} from '@app/api/BrandedTypes';
import type {ChannelOverride, UserGuildSettingsRow} from '@app/api/database/types/UserTypes';
import {type ThreadViewer, userViewerActive} from '@app/api/experiment/ChannelThreadsGate';
import {diffGifEntries, favoriteGifEntries} from '@app/api/favorites/FavoritesGifSync';
import {enqueueFavoritesGifSync} from '@app/api/favorites/FavoritesJobs';
import {getFavorites} from '@app/api/favorites/FavoritesModule';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {guildVisitRepository} from '@app/api/guild/visits/GuildVisitorAccess';
import {emitProductEvent} from '@app/api/infrastructure/events/ProductEvents';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {resolveLimitSafe} from '@app/api/limits/LimitConfigUtils';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import {getSoundboardSoundAccess} from '@app/api/middleware/ServiceSingletons';
import type {GuildChannelOverride} from '@app/api/models/GuildChannelOverride';
import type {User} from '@app/api/models/User';
import {defaultUserGuildSettingsRow, type UserGuildSettings} from '@app/api/models/UserGuildSettings';
import {type UserSettings, withRetiredNagbarsDismissed} from '@app/api/models/UserSettings';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {CustomStatusValidator} from '@app/api/user/services/CustomStatusValidator';
import type {UserAccountUpdatePropagator} from '@app/api/user/services/UserAccountUpdatePropagator';
import {controlUserGuildSettingsView} from '@app/api/user/UserGuildSettingsThreadView';
import {dispatchUserUpdate, mapRelationshipToResponse} from '@app/api/user/UserMappers';
import {dedupeGuildFolders} from '@app/api/user/utils/GuildFolderUtils';
import {canUserAccessNsfwContent} from '@app/api/utils/AgeUtils';
import {isSoundboardJoinSoundScopeActive} from '@app/api/voice/soundboard/SoundboardSwitch';
import {CHANNEL_OVERRIDE_FLAG_MASK} from '@fluxer/constants/src/ThreadConstants';
import {
	DEFAULT_GUILD_FOLDER_ICON,
	GroupDmAddPermissionFlags,
	IncomingCallFlags,
	RelationshipTypes,
	SensitiveMediaFilterLevel,
	UNCATEGORIZED_FOLDER_ID,
	UserFlags,
	VOICE_ACTIVITY_SHARING_COOLDOWN_MS,
} from '@fluxer/constants/src/UserConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MaxGuildsError} from '@fluxer/errors/src/domains/guild/MaxGuildsError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import {SyncedPreferencesConflictError} from '@fluxer/errors/src/domains/user/SyncedPreferencesConflictError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import {ValidationError} from '@fluxer/errors/src/ValidationError';
import {DEFAULT_STOCK_LIMITS} from '@fluxer/limits/src/LimitDefaults';
import {
	decodeSyncedPreferences,
	encodedSyncedPreferencesByteLength,
	encodeSyncedPreferences,
	SYNCED_PREFERENCES_MAX_BYTES,
	type SyncedPreferences,
} from '@fluxer/schema/src/domains/user/SyncedPreferencesCodec';
import type {
	UserGuildSettingsUpdateRequest,
	UserSettingsUpdateRequest,
} from '@fluxer/schema/src/domains/user/UserRequestSchemas';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';

const VOICE_ACTIVITY_SHARING_LOCK_TTL_SECONDS = 60;

interface UserAccountSettingsServiceDeps {
	userAccountRepository: UserRepository;

	updatePropagator: UserAccountUpdatePropagator;
	gatewayService: IGatewayService;
	userCacheService: UserCacheService;
	guildRepository: GuildRepository;
	limitConfigService: LimitConfigService;
	cacheService: ICacheService;
}

export class UserAccountSettingsService {
	private readonly customStatusValidator: CustomStatusValidator;

	constructor(private readonly deps: UserAccountSettingsServiceDeps) {
		this.customStatusValidator = new CustomStatusValidator(
			this.deps.userAccountRepository,
			this.deps.guildRepository,
			this.deps.limitConfigService,
		);
	}

	private async assertGuildListsWithinLimit(user: User, data: UserSettingsUpdateRequest): Promise<void> {
		const folders = data.guild_folders ?? [];
		const folderGuildCount = new Set(folders.flatMap((folder) => folder.guild_ids)).size;
		const largestList = Math.max(
			data.guild_positions?.length ?? 0,
			data.restricted_guilds?.length ?? 0,
			data.bot_restricted_guilds?.length ?? 0,
			folderGuildCount,
			folders.length - 1,
		);
		const maxGuilds = resolveLimitSafe(
			this.deps.limitConfigService.getConfigSnapshot(),
			createLimitMatchContext({user}),
			'max_guilds',
			DEFAULT_STOCK_LIMITS.max_guilds,
		);
		if (largestList <= maxGuilds) return;
		const joinedGuildCount = await this.deps.guildRepository.countUserGuilds(user.id);
		if (largestList > Math.max(maxGuilds, joinedGuildCount)) throw new MaxGuildsError(maxGuilds);
	}

	async findSettings(userId: UserID): Promise<UserSettings> {
		const userSettings = await this.deps.userAccountRepository.findSettings(userId);
		if (!userSettings) throw new UnknownUserError();
		return userSettings;
	}

	async updateSettings(params: {
		userId: UserID;
		data: UserSettingsUpdateRequest;
		user: User;
		flags?: bigint;
	}): Promise<UserSettings> {
		const {userId, data, user, flags = 0n} = params;
		const currentSettings = await this.deps.userAccountRepository.findSettings(userId);
		if (!currentSettings) {
			throw new UnknownUserError();
		}
		await this.assertGuildListsWithinLimit(user, data);
		const updatedRowData = {...currentSettings.toRow(), user_id: userId};
		const localeChanged = data.locale !== undefined && data.locale !== currentSettings.locale;
		const isStaffUser = (flags & UserFlags.STAFF) === UserFlags.STAFF;
		if (data.status !== undefined) updatedRowData.status = data.status;
		if (data.status_resets_at !== undefined) updatedRowData.status_resets_at = data.status_resets_at;
		if (data.status_resets_to !== undefined) updatedRowData.status_resets_to = data.status_resets_to;
		if (data.theme !== undefined) {
			updatedRowData.theme = data.theme;
		}
		if (data.locale !== undefined) updatedRowData.locale = data.locale;
		if (data.custom_status !== undefined) {
			if (data.custom_status === null) {
				updatedRowData.custom_status = null;
			} else {
				const validated = await this.customStatusValidator.validate(userId, data.custom_status);
				updatedRowData.custom_status = {
					text: validated.text,
					expires_at: validated.expiresAt,
					emoji_id: validated.emojiId,
					emoji_name: validated.emojiName,
					emoji_animated: validated.emojiAnimated,
				};
			}
		}
		if (data.flags !== undefined) updatedRowData.friend_source_flags = data.flags;
		if (data.restricted_guilds !== undefined) {
			updatedRowData.restricted_guilds = data.restricted_guilds
				? new Set(data.restricted_guilds.map(createGuildID))
				: null;
		}
		if (data.bot_restricted_guilds !== undefined) {
			updatedRowData.bot_restricted_guilds = data.bot_restricted_guilds
				? new Set(data.bot_restricted_guilds.map(createGuildID))
				: null;
		}
		if (data.default_guilds_restricted !== undefined) {
			updatedRowData.default_guilds_restricted = data.default_guilds_restricted;
		}
		if (data.bot_default_guilds_restricted !== undefined) {
			updatedRowData.bot_default_guilds_restricted = data.bot_default_guilds_restricted;
		}
		if (data.privacy_setup_version !== undefined) {
			updatedRowData.privacy_setup_version = data.privacy_setup_version;
			updatedRowData.privacy_setup_completed_at = new Date();
		}
		if (data.inline_attachment_media !== undefined) {
			updatedRowData.inline_attachment_media = data.inline_attachment_media;
		}
		if (data.inline_embed_media !== undefined) updatedRowData.inline_embed_media = data.inline_embed_media;
		if (data.gif_auto_play !== undefined) updatedRowData.gif_auto_play = data.gif_auto_play;
		if (data.render_embeds !== undefined) updatedRowData.render_embeds = data.render_embeds;
		if (data.render_reactions !== undefined) updatedRowData.render_reactions = data.render_reactions;
		if (data.animate_emoji !== undefined) updatedRowData.animate_emoji = data.animate_emoji;
		if (data.animate_stickers !== undefined) updatedRowData.animate_stickers = data.animate_stickers;
		if (data.render_spoilers !== undefined) updatedRowData.render_spoilers = data.render_spoilers;
		if (data.message_display_compact !== undefined) {
			updatedRowData.message_display_compact = data.message_display_compact;
		}
		if (data.friend_source_flags !== undefined) {
			updatedRowData.friend_source_flags = data.friend_source_flags;
		}
		if (data.incoming_call_flags !== undefined) {
			updatedRowData.incoming_call_flags = this.normalizeIncomingCallFlags(data.incoming_call_flags);
		}
		if (data.group_dm_add_permission_flags !== undefined) {
			updatedRowData.group_dm_add_permission_flags = this.normalizeGroupDmAddPermissionFlags(
				data.group_dm_add_permission_flags,
			);
		}
		if (data.profile_privacy !== undefined) {
			updatedRowData.profile_privacy = data.profile_privacy;
		}
		if (data.guild_folders !== undefined) {
			const mappedFolders = data.guild_folders.map((folder) => ({
				folder_id: folder.id,
				name: folder.name ?? null,
				color: folder.color ?? 0x000000,
				flags: folder.flags ?? 0,
				icon: folder.icon ?? DEFAULT_GUILD_FOLDER_ICON,
				guild_ids: folder.guild_ids.map(createGuildID),
			}));
			const hasUncategorized = mappedFolders.some((folder) => folder.folder_id === UNCATEGORIZED_FOLDER_ID);
			if (!hasUncategorized) {
				mappedFolders.unshift({
					folder_id: UNCATEGORIZED_FOLDER_ID,
					name: null,
					color: 0x000000,
					flags: 0,
					icon: DEFAULT_GUILD_FOLDER_ICON,
					guild_ids: [],
				});
			}
			const {folders: dedupedFolders} = dedupeGuildFolders(mappedFolders);
			updatedRowData.guild_folders = dedupedFolders;
		}
		if (data.afk_timeout !== undefined) updatedRowData.afk_timeout = data.afk_timeout;
		if (data.time_format !== undefined) updatedRowData.time_format = data.time_format;
		if (data.timestamp_format !== undefined) updatedRowData.timestamp_format = data.timestamp_format;
		if (data.regional_format !== undefined) updatedRowData.regional_format = data.regional_format;
		if (data.developer_mode !== undefined) updatedRowData.developer_mode = data.developer_mode;
		if (data.trusted_domains !== undefined) {
			const domainsSet = new Set(data.trusted_domains);
			if (domainsSet.has('*') && domainsSet.size > 1) {
				throw ValidationError.fromPath(
					'trusted_domains',
					'INVALID_TRUSTED_DOMAINS',
					'Cannot combine wildcard (*) with specific domains',
				);
			}
			updatedRowData.trusted_domains = domainsSet.size > 0 ? domainsSet : null;
		}
		if (data.default_hide_muted_channels !== undefined) {
			updatedRowData.default_hide_muted_channels = data.default_hide_muted_channels;
		}
		const userIsAdult = canUserAccessNsfwContent({
			isBot: false,
			dateOfBirth: user.dateOfBirth,
			traits: user.traits,
		});
		if (userIsAdult) {
			if (data.sensitive_content_friend_dm_filter !== undefined) {
				updatedRowData.sensitive_content_friend_dm_filter = data.sensitive_content_friend_dm_filter;
			}
			if (data.sensitive_content_non_friend_dm_filter !== undefined) {
				updatedRowData.sensitive_content_non_friend_dm_filter = data.sensitive_content_non_friend_dm_filter;
			}
			if (data.sensitive_content_guild_filter !== undefined) {
				updatedRowData.sensitive_content_guild_filter = data.sensitive_content_guild_filter;
			}
			if (data.allow_mature_content_on_ios !== undefined) {
				updatedRowData.allow_mature_content_on_ios = data.allow_mature_content_on_ios;
			}
		} else {
			if (data.sensitive_content_friend_dm_filter !== undefined) {
				const allowed =
					data.sensitive_content_friend_dm_filter === SensitiveMediaFilterLevel.BLUR ||
					data.sensitive_content_friend_dm_filter === SensitiveMediaFilterLevel.BLOCK;
				if (!allowed) {
					throw ValidationError.fromPath(
						'sensitive_content_friend_dm_filter',
						'AGE_RESTRICTED',
						'Non-adult users can only set friend DM filter to blur or block',
					);
				}
				updatedRowData.sensitive_content_friend_dm_filter = data.sensitive_content_friend_dm_filter;
			}
			if (data.sensitive_content_non_friend_dm_filter !== undefined) {
				const allowed =
					data.sensitive_content_non_friend_dm_filter === SensitiveMediaFilterLevel.BLUR ||
					data.sensitive_content_non_friend_dm_filter === SensitiveMediaFilterLevel.BLOCK;
				if (!allowed) {
					throw ValidationError.fromPath(
						'sensitive_content_non_friend_dm_filter',
						'AGE_RESTRICTED',
						'Non-adult users can only set non-friend DM filter to blur or block',
					);
				}
				updatedRowData.sensitive_content_non_friend_dm_filter = data.sensitive_content_non_friend_dm_filter;
			}
			if (data.sensitive_content_guild_filter !== undefined) {
				throw ValidationError.fromPath(
					'sensitive_content_guild_filter',
					'AGE_RESTRICTED',
					'Non-adult users cannot modify the guild content filter',
				);
			}
			if (data.allow_mature_content_on_ios === true) {
				throw ValidationError.fromPath(
					'allow_mature_content_on_ios',
					'AGE_RESTRICTED',
					'Non-adult users cannot allow 18+ content on iOS',
				);
			}
			if (data.allow_mature_content_on_ios === false) {
				updatedRowData.allow_mature_content_on_ios = false;
			}
		}
		if (isStaffUser) {
			if (data.staff_dm_access_user_ids !== undefined) {
				updatedRowData.staff_dm_access_user_ids = this.normalizeUserIdSet(data.staff_dm_access_user_ids);
			}
		} else {
			updatedRowData.staff_dm_access_user_ids = null;
		}
		if (data.synced_preferences !== undefined) {
			if (
				data.synced_preferences_base_hash !== undefined &&
				data.synced_preferences_base_hash !== hashSyncedPreferencesSnapshot(currentSettings.syncedPreferences)
			) {
				throw new SyncedPreferencesConflictError();
			}
			updatedRowData.synced_preferences = normalizeSyncedPreferencesSnapshot(data.synced_preferences);
		}
		const updatedSettings = await this.deps.userAccountRepository.upsertSettings(
			updatedRowData,
			currentSettings.toRow(),
		);
		await this.deps.updatePropagator.dispatchUserSettingsUpdate({userId, settings: updatedSettings});
		if (data.synced_preferences !== undefined) {
			await this.applyFavoriteGifChanges(
				userId,
				currentSettings.syncedPreferences,
				updatedSettings.syncedPreferences,
				data.synced_preferences_base_hash !== undefined,
			);
		}
		if (updatedSettings.profilePrivacy !== currentSettings.profilePrivacy) {
			emitProductEvent('user.preferences.changed', {user_id: userId.toString(), fields: ['profile_privacy']});
		}
		if (localeChanged) {
			const user = await this.deps.userAccountRepository.findUnique(userId);
			if (user) {
				const updatedUser = await this.deps.userAccountRepository.patchUpsert(
					userId,
					{locale: data.locale},
					user.toRow(),
				);
				await dispatchUserUpdate(this.deps.gatewayService, updatedUser);
			}
		}
		return updatedSettings;
	}

	private async applyFavoriteGifChanges(
		userId: UserID,
		stored: string,
		next: string,
		allowRemovals: boolean,
	): Promise<void> {
		if (stored === next) return;
		const diff = diffGifEntries(favoriteGifEntries(stored), favoriteGifEntries(next), allowRemovals);
		const changes = diff.added.length + diff.removed.length;
		if (changes === 0) return;
		if (changes > INLINE_GIF_CHANGES) {
			await enqueueFavoritesGifSync(userId, allowRemovals);
			return;
		}
		const user = await this.deps.userAccountRepository.findUnique(userId);
		if (!user) return;
		await getFavorites()
			.gifSync.applyDiff(user, diff)
			.catch((error) =>
				Logger.warn({error, userId: userId.toString()}, 'Failed to apply favourite GIF changes to Favorites'),
			);
	}

	async updateGuildSettings(params: {
		userId: UserID;
		guildId: GuildID | null;
		data: UserGuildSettingsUpdateRequest;
		viewer?: ThreadViewer;
	}): Promise<UserGuildSettings> {
		const {userId, guildId, data} = params;
		const currentSettings = await this.deps.userAccountRepository.findGuildSettings(userId, guildId);
		if (guildId !== null && !currentSettings) {
			if (!(await this.canCreateGuildSettings(userId, guildId))) throw new UnknownGuildError();
			await this.deleteGuildSettingsOutsideCurrentGuilds(userId, guildId);
		}
		const resolvedGuildId = guildId ?? createGuildID(0n);
		const baseRow: UserGuildSettingsRow = currentSettings
			? {
					...currentSettings.toRow(),
					user_id: userId,
					guild_id: resolvedGuildId,
				}
			: defaultUserGuildSettingsRow(userId, resolvedGuildId);
		const updatedRowData: UserGuildSettingsRow = {...baseRow};
		if (data.message_notifications !== undefined) updatedRowData.message_notifications = data.message_notifications;
		if (data.muted !== undefined) updatedRowData.muted = data.muted;
		if (data.mute_config !== undefined) {
			updatedRowData.mute_config = data.mute_config
				? {
						end_time: data.mute_config.end_time ?? null,
						selected_time_window: data.mute_config.selected_time_window,
					}
				: null;
		}
		if (data.mobile_push !== undefined) updatedRowData.mobile_push = data.mobile_push;
		if (data.suppress_everyone !== undefined) updatedRowData.suppress_everyone = data.suppress_everyone;
		if (data.suppress_roles !== undefined) updatedRowData.suppress_roles = data.suppress_roles;
		if (data.hide_muted_channels !== undefined) updatedRowData.hide_muted_channels = data.hide_muted_channels;
		if (data.unread_badges !== undefined) updatedRowData.unread_badges = data.unread_badges ?? null;
		if (data.join_sound !== undefined && (await isSoundboardJoinSoundScopeActive(userId, guildId))) {
			if (data.join_sound !== null) {
				await getSoundboardSoundAccess().assertJoinSoundAllowed({
					user: await this.deps.userAccountRepository.findUnique(userId),
					userId,
					scopeGuildId: guildId,
					joinSound: data.join_sound,
				});
			}
			updatedRowData.join_sound_id = data.join_sound ? createSoundboardSoundID(BigInt(data.join_sound.sound_id)) : null;
			updatedRowData.join_sound_guild_id = data.join_sound ? createGuildID(BigInt(data.join_sound.guild_id)) : null;
		}
		if (data.channel_overrides !== undefined) {
			const flagsWritable = guildId !== null && params.viewer !== undefined && userViewerActive(params.viewer);
			const previousOverrides = currentSettings?.channelOverrides ?? new Map<ChannelID, GuildChannelOverride>();
			const channelOverrides = new Map<ChannelID, ChannelOverride>();
			for (const [channelIdStr, override] of Object.entries(data.channel_overrides ?? {})) {
				const channelId = createChannelID(BigInt(channelIdStr));
				const flags =
					flagsWritable && override.flags !== undefined
						? override.flags & CHANNEL_OVERRIDE_FLAG_MASK
						: previousOverrides.get(channelId)?.flags;
				channelOverrides.set(channelId, {
					collapsed: override.collapsed,
					message_notifications: override.message_notifications,
					muted: override.muted,
					mute_config: override.mute_config
						? {
								end_time: override.mute_config.end_time ?? null,
								selected_time_window: override.mute_config.selected_time_window,
							}
						: null,
					unread_badges: override.unread_badges ?? null,
					...(flags ? {flags} : {}),
				});
			}
			if (!flagsWritable && currentSettings) {
				const hidden = (await controlUserGuildSettingsView(currentSettings))?.hiddenChannelIds;
				for (const [channelId, override] of previousOverrides) {
					if (hidden?.has(channelId.toString())) channelOverrides.set(channelId, override.toChannelOverride());
				}
			}
			updatedRowData.channel_overrides = channelOverrides.size > 0 ? channelOverrides : null;
		}
		const updatedSettings = await this.deps.userAccountRepository.upsertGuildSettings(updatedRowData);
		await this.deps.updatePropagator.dispatchUserGuildSettingsUpdate({userId, settings: updatedSettings});
		return updatedSettings;
	}

	private async canCreateGuildSettings(userId: UserID, guildId: GuildID): Promise<boolean> {
		if (await this.deps.guildRepository.getMember(guildId, userId)) return true;
		return (await guildVisitRepository().get(userId, guildId)) !== null;
	}

	private async deleteGuildSettingsOutsideCurrentGuilds(userId: UserID, guildId: GuildID): Promise<void> {
		const [rows, memberGuildIds, visits] = await Promise.all([
			this.deps.userAccountRepository.findAllGuildSettings(userId),
			this.deps.userAccountRepository.getUserGuildIds(userId),
			guildVisitRepository().list(userId),
		]);
		const keep = new Set<GuildID>([createGuildID(0n), guildId, ...memberGuildIds, ...visits.map((v) => v.guild_id)]);
		await Promise.all(
			rows
				.filter((row) => !keep.has(row.guildId))
				.map((row) => this.deps.userAccountRepository.deleteGuildSettings(userId, row.guildId)),
		);
	}

	private normalizeIncomingCallFlags(flags: number): number {
		let normalizedFlags = flags;
		const modifierFlags = flags & IncomingCallFlags.SILENT_EVERYONE;
		if ((normalizedFlags & IncomingCallFlags.FRIENDS_ONLY) === IncomingCallFlags.FRIENDS_ONLY) {
			normalizedFlags = IncomingCallFlags.FRIENDS_ONLY | modifierFlags;
		}
		if ((normalizedFlags & IncomingCallFlags.NOBODY) === IncomingCallFlags.NOBODY) {
			normalizedFlags = IncomingCallFlags.NOBODY | modifierFlags;
		}
		return normalizedFlags;
	}

	private normalizeGroupDmAddPermissionFlags(flags: number): number {
		let normalizedFlags = flags;
		if ((normalizedFlags & GroupDmAddPermissionFlags.FRIENDS_ONLY) === GroupDmAddPermissionFlags.FRIENDS_ONLY) {
			normalizedFlags = GroupDmAddPermissionFlags.FRIENDS_ONLY;
		}
		if ((normalizedFlags & GroupDmAddPermissionFlags.NOBODY) === GroupDmAddPermissionFlags.NOBODY) {
			normalizedFlags = GroupDmAddPermissionFlags.NOBODY;
		}
		if ((normalizedFlags & GroupDmAddPermissionFlags.EVERYONE) === GroupDmAddPermissionFlags.EVERYONE) {
			normalizedFlags = GroupDmAddPermissionFlags.EVERYONE;
		}
		return normalizedFlags;
	}

	private normalizeUserIdSet(value: ReadonlyArray<bigint> | null | undefined): Set<UserID> | null {
		if (value == null || value.length === 0) {
			return null;
		}
		const normalized = new Set<UserID>();
		for (const userId of value) {
			normalized.add(createUserID(userId));
		}
		return normalized.size > 0 ? normalized : null;
	}

	async updateVoiceActivitySharingDefault(params: {
		userId: UserID;
		shareVoiceActivity: boolean;
		requestCache: RequestCache;
	}): Promise<User> {
		const lockKey = `voice_activity_sharing_change:${params.userId}`;
		const token = await this.deps.cacheService.acquireLock(lockKey, VOICE_ACTIVITY_SHARING_LOCK_TTL_SECONDS);
		if (!token) {
			throw InputValidationError.fromCode(
				'share_voice_activity',
				ValidationErrorCodes.VOICE_ACTIVITY_SHARING_ON_COOLDOWN,
				{retry_after: VOICE_ACTIVITY_SHARING_LOCK_TTL_SECONDS},
			);
		}
		try {
			return await this.applyVoiceActivitySharingDefault(params);
		} finally {
			await this.deps.cacheService.releaseLock(lockKey, token);
		}
	}

	private async applyVoiceActivitySharingDefault(params: {
		userId: UserID;
		shareVoiceActivity: boolean;
		requestCache: RequestCache;
	}): Promise<User> {
		const {userId, shareVoiceActivity, requestCache} = params;
		const user = await this.deps.userAccountRepository.findUniqueAssert(userId);
		const lastChange = user.lastVoiceActivitySharingChangeAt;
		const now = new Date();
		if (lastChange != null) {
			const elapsedMs = now.getTime() - lastChange.getTime();
			if (elapsedMs < VOICE_ACTIVITY_SHARING_COOLDOWN_MS) {
				const retryAfterSeconds = Math.ceil((VOICE_ACTIVITY_SHARING_COOLDOWN_MS - elapsedMs) / 1000);
				throw InputValidationError.fromCode(
					'share_voice_activity',
					ValidationErrorCodes.VOICE_ACTIVITY_SHARING_ON_COOLDOWN,
					{retry_after: retryAfterSeconds},
				);
			}
		}
		const currentSettings = await this.deps.userAccountRepository.findSettings(userId);
		if (!currentSettings) throw new UnknownUserError();
		const settingsUnchanged = currentSettings.defaultShareVoiceActivity === shareVoiceActivity;
		const updatedSettingsRow = {
			...currentSettings.toRow(),
			user_id: userId,
			default_share_voice_activity: shareVoiceActivity,
		};
		const updatedSettings = await this.deps.userAccountRepository.upsertSettings(
			updatedSettingsRow,
			currentSettings.toRow(),
		);
		const updatedFriendRows = await this.deps.userAccountRepository.bulkUpdateFriendShareVoiceActivity(
			userId,
			shareVoiceActivity,
		);
		const userPartialResolver = (id: UserID) => this.deps.userCacheService.getUserPartialResponse(id, requestCache);
		await Promise.all(
			updatedFriendRows.flatMap((friendRel) => {
				const dispatches: Array<Promise<unknown>> = [];
				dispatches.push(
					(async () => {
						const inverse = await this.deps.userAccountRepository.getRelationship(
							friendRel.targetUserId,
							userId,
							RelationshipTypes.FRIEND,
						);
						await this.deps.gatewayService.dispatchPresence({
							userId,
							event: 'RELATIONSHIP_UPDATE',
							data: await mapRelationshipToResponse({
								relationship: friendRel,
								userPartialResolver,
								inverseRelationshipResolver: async () => inverse,
							}),
						});
					})(),
				);
				dispatches.push(
					(async () => {
						const inverseForFriend = await this.deps.userAccountRepository.getRelationship(
							userId,
							friendRel.targetUserId,
							RelationshipTypes.FRIEND,
						);
						const friendOwnRow = await this.deps.userAccountRepository.getRelationship(
							friendRel.targetUserId,
							userId,
							RelationshipTypes.FRIEND,
						);
						if (friendOwnRow == null) return;
						await this.deps.gatewayService.dispatchPresence({
							userId: friendRel.targetUserId,
							event: 'RELATIONSHIP_UPDATE',
							data: await mapRelationshipToResponse({
								relationship: friendOwnRow,
								userPartialResolver,
								inverseRelationshipResolver: async () => inverseForFriend,
							}),
						});
					})(),
				);
				return dispatches;
			}),
		);
		const updatedUser = await this.deps.userAccountRepository.patchUpsert(
			userId,
			{last_voice_activity_sharing_change_at: now},
			user.toRow(),
		);
		const finalUser = updatedUser ?? user;
		await dispatchUserUpdate(this.deps.gatewayService, finalUser);
		if (!settingsUnchanged) {
			await this.deps.updatePropagator.dispatchUserSettingsUpdate({userId, settings: updatedSettings});
		}
		return finalUser;
	}
}

const INLINE_GIF_CHANGES = 50;

function hashSyncedPreferencesSnapshot(stored: string): string {
	return createHash('sha256').update(Buffer.from(stored, 'base64')).digest('hex');
}

function normalizeSyncedPreferencesSnapshot(value: string | null | undefined): string | null {
	if (value == null || value === '') return null;
	if (encodedSyncedPreferencesByteLength(value) > SYNCED_PREFERENCES_MAX_BYTES) {
		throw ValidationError.fromPath(
			'synced_preferences',
			'TOO_LARGE',
			`synced_preferences exceeds ${SYNCED_PREFERENCES_MAX_BYTES} bytes`,
		);
	}
	let decoded: SyncedPreferences;
	try {
		decoded = decodeSyncedPreferences(value);
	} catch (error) {
		throw ValidationError.fromPath(
			'synced_preferences',
			'INVALID_FORMAT',
			error instanceof Error ? error.message : 'invalid synced_preferences encoding',
		);
	}
	return encodeSyncedPreferences(withRetiredNagbarsDismissed(decoded));
}

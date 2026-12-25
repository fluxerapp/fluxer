// SPDX-License-Identifier: AGPL-3.0-or-later

import type {SoundboardSoundID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {mapClientGuildFeatures} from '@app/api/guild/GuildFeatureUtils';
import {
	stripAnimationPrefix,
	stripGuildBannerForFeatures,
	stripGuildIconForFeatures,
	stripGuildSplashForFeatures,
} from '@app/api/infrastructure/AssetEntitlementUtils';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import type {Guild} from '@app/api/models/Guild';
import type {GuildBan} from '@app/api/models/GuildBan';
import type {GuildEmoji} from '@app/api/models/GuildEmoji';
import type {GuildMember} from '@app/api/models/GuildMember';
import type {GuildRole} from '@app/api/models/GuildRole';
import type {GuildSelfAssignableRoleSection} from '@app/api/models/GuildSelfAssignableRoleSection';
import type {GuildSoundboardSound} from '@app/api/models/GuildSoundboardSound';
import type {GuildSticker} from '@app/api/models/GuildSticker';
import {hiddenGuildMember, isHiddenPartial} from '@app/api/user/ProfileVisibility';
import {getEffectiveGuildMfaLevel} from '@fluxer/constants/src/GuildConstants';
import {STAGE_LIMITS} from '@fluxer/constants/src/StageConstants';
import {toLegacyMentionFlags} from '@fluxer/constants/src/UserConstants';
import type {
	GuildEmojiResponse,
	GuildEmojiWithUserResponse,
	GuildStickerResponse,
	GuildStickerWithUserResponse,
} from '@fluxer/schema/src/domains/guild/GuildEmojiSchemas';
import type {GuildBanResponse, GuildMemberResponse} from '@fluxer/schema/src/domains/guild/GuildMemberSchemas';
import type {
	GuildPartialResponse,
	GuildResponse,
	GuildSelfAssignableRoleSectionResponse,
} from '@fluxer/schema/src/domains/guild/GuildResponseSchemas';
import type {GuildRoleResponse} from '@fluxer/schema/src/domains/guild/GuildRoleSchemas';
import type {SoundboardSoundResponse} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';
import type {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {compareSnowflakes} from '@fluxer/snowflake/src/SnowflakeComparison';

export function mapGuildToPartialResponse(guild: Guild): GuildPartialResponse {
	const guildId = guild.id.toString();
	const iconHash = stripGuildIconForFeatures(guild.iconHash, guild.features);
	const bannerHash = stripGuildBannerForFeatures(guild.bannerHash, guild.features);
	const splashHash = stripGuildSplashForFeatures(guild.splashHash, guild.features);
	const embedSplashHash = stripGuildSplashForFeatures(guild.embedSplashHash, guild.features);
	return {
		id: guildId,
		name: guild.name,
		icon: iconHash,
		banner: bannerHash,
		banner_width: bannerHash ? guild.bannerWidth : null,
		banner_height: bannerHash ? guild.bannerHeight : null,
		splash: splashHash,
		splash_width: splashHash ? guild.splashWidth : null,
		splash_height: splashHash ? guild.splashHeight : null,
		embed_splash: embedSplashHash,
		embed_splash_width: embedSplashHash ? guild.embedSplashWidth : null,
		embed_splash_height: embedSplashHash ? guild.embedSplashHeight : null,
		splash_card_alignment: guild.splashCardAlignment,
		features: mapClientGuildFeatures(guild.features),
		badge_ids: Array.from(guild.badgeIds, String),
	};
}

export function mapGuildToGuildResponse(
	guild: Guild,
	options?: {
		permissions?: bigint | null;
	},
): GuildResponse {
	return {
		...mapGuildToPartialResponse(guild),
		vanity_url_code: guild.vanityUrlCode,
		owner_id: guild.ownerId.toString(),
		system_channel_id: guild.systemChannelId ? guild.systemChannelId.toString() : null,
		system_channel_flags: guild.systemChannelFlags,
		rules_channel_id: guild.rulesChannelId ? guild.rulesChannelId.toString() : null,
		afk_channel_id: guild.afkChannelId ? guild.afkChannelId.toString() : null,
		afk_timeout: guild.afkTimeout,
		max_stage_video_channel_users: guild.maxStageVideoChannelUsers ?? STAGE_LIMITS.DEFAULT_MAX_VIDEO_USERS,
		verification_level: guild.verificationLevel,
		mfa_level: getEffectiveGuildMfaLevel(guild.mfaLevel, guild.features, Config.instance.selfHosted),
		nsfw_level: guild.nsfwLevel,
		nsfw: guild.nsfw,
		content_warning_level: guild.contentWarningLevel as 0 | 1,
		content_warning_text: guild.contentWarningText,
		explicit_content_filter: guild.explicitContentFilter,
		default_message_notifications: guild.defaultMessageNotifications,
		disabled_operations: guild.disabledOperations,
		message_history_cutoff: guild.messageHistoryCutoff ? guild.messageHistoryCutoff.toISOString() : null,
		self_assignable_role_sections: guild.selfAssignableRoleSections.map(mapGuildSelfAssignableRoleSectionToResponse),
		permissions: options?.permissions != null ? options.permissions.toString() : undefined,
	};
}

export function mapGuildSelfAssignableRoleSectionToResponse(
	section: GuildSelfAssignableRoleSection,
): GuildSelfAssignableRoleSectionResponse {
	return {
		id: section.id.toString(),
		content: section.content,
		roles: section.roles.map((role) => ({id: role.roleId.toString(), description: role.description})),
		max_roles: section.maxRoles,
		required_role_ids: section.requiredRoleIds.map((roleId) => roleId.toString()),
	};
}

export function mapGuildRoleToResponse(role: GuildRole): GuildRoleResponse {
	return {
		id: role.id.toString(),
		name: role.name,
		color: role.color,
		position: role.position,
		hoist_position: role.hoistPosition,
		permissions: role.permissions.toString(),
		hoist: role.isHoisted,
		mentionable: role.isMentionable,
		icon: role.iconHash,
		unicode_emoji: role.unicodeEmoji,
		managed: role.isManaged,
		...(role.managedBotId !== null ? {tags: {bot_id: role.managedBotId.toString()}} : {}),
	};
}

export function mapGuildEmojiToResponse(emoji: GuildEmoji): GuildEmojiResponse {
	const id = emoji.id.toString();
	return {
		id,
		name: emoji.name,
		animated: emoji.isAnimated,
		nsfw: false,
	};
}

export function mapGuildStickerToResponse(sticker: GuildSticker): GuildStickerResponse {
	const id = sticker.id.toString();
	return {
		id,
		name: sticker.name,
		description: sticker.description ?? '',
		tags: sticker.tags,
		animated: sticker.animated,
		nsfw: false,
	};
}

export function availableSoundboardSoundIds(
	sounds: ReadonlyArray<GuildSoundboardSound>,
	slots: number,
): ReadonlySet<SoundboardSoundID> {
	return new Set(
		[...sounds]
			.sort((a, b) => compareSnowflakes(a.id, b.id))
			.slice(0, slots)
			.map((sound) => sound.id),
	);
}

export function mapGuildSoundboardSoundToResponse(
	sound: GuildSoundboardSound,
	available: boolean,
	user?: UserPartialResponse,
): SoundboardSoundResponse {
	return {
		sound_id: sound.id.toString(),
		name: sound.name,
		volume: sound.volume,
		emoji_id: sound.emojiId === null ? null : sound.emojiId.toString(),
		emoji_name: sound.emojiName,
		guild_id: sound.guildId.toString(),
		available,
		...(user ? {user} : {}),
	};
}

export function mapGuildSoundboardSoundToGatewayResponse(
	sound: GuildSoundboardSound,
	available: boolean,
): SoundboardSoundResponse {
	return {...mapGuildSoundboardSoundToResponse(sound, available), user_id: sound.creatorId.toString()};
}

export function mapSoundboardAvailabilityChanges(params: {
	before: ReadonlyArray<GuildSoundboardSound>;
	beforeSlots: number;
	after: ReadonlyArray<GuildSoundboardSound>;
	afterSlots: number;
}): Array<SoundboardSoundResponse> {
	const wasAvailable = availableSoundboardSoundIds(params.before, params.beforeSlots);
	const isAvailable = availableSoundboardSoundIds(params.after, params.afterSlots);
	return params.after
		.filter((sound) => wasAvailable.has(sound.id) !== isAvailable.has(sound.id))
		.map((sound) => mapGuildSoundboardSoundToGatewayResponse(sound, isAvailable.has(sound.id)));
}

export function mapGuildSoundboardSoundsToGatewayResponse(
	sounds: ReadonlyArray<GuildSoundboardSound>,
	slots: number,
): Array<SoundboardSoundResponse> {
	const available = availableSoundboardSoundIds(sounds, slots);
	return sounds.map((sound) => mapGuildSoundboardSoundToGatewayResponse(sound, available.has(sound.id)));
}

function mapMemberWithUser(member: GuildMember, userPartial: UserPartialResponse): GuildMemberResponse {
	const response = mapMemberFields(member, userPartial);
	return isHiddenPartial(userPartial) ? hiddenGuildMember(response) : response;
}

function mapMemberFields(member: GuildMember, userPartial: UserPartialResponse): GuildMemberResponse {
	const now = Date.now();
	const isTimedOut = member.communicationDisabledUntil != null && member.communicationDisabledUntil.getTime() > now;
	return {
		user: userPartial,
		nick: member.nickname,
		avatar:
			member.isPremiumSanitized && member.avatarHash ? stripAnimationPrefix(member.avatarHash) : member.avatarHash,
		banner: member.isPremiumSanitized ? null : member.bannerHash,
		accent_color: member.accentColor,
		roles: Array.from(member.roleIds).map((id) => id.toString()),
		joined_at: member.joinedAt.toISOString(),
		mute: isTimedOut ? true : member.isMute,
		deaf: member.isDeaf,
		communication_disabled_until: member.communicationDisabledUntil?.toISOString() ?? null,
		profile_flags: member.profileFlags || undefined,
		mention_flags: toLegacyMentionFlags(member.mentionFlags) || undefined,
		mention_reply_flags: member.mentionFlags || undefined,
	};
}

export function isGuildMemberTimedOut(member?: GuildMemberResponse | null): boolean {
	if (!member?.communication_disabled_until) {
		return false;
	}
	const timestamp = Date.parse(member.communication_disabled_until);
	return !Number.isNaN(timestamp) && timestamp > Date.now();
}

export async function mapGuildMemberToResponse(
	member: GuildMember,
	userCacheService: Pick<UserCacheService, 'getUserPartialResponse'>,
	requestCache: RequestCache,
): Promise<GuildMemberResponse> {
	const userPartial = await userCacheService.getUserPartialResponse(member.userId, requestCache);
	return mapMemberWithUser(member, userPartial);
}

function mapEmojiWithUser(emoji: GuildEmoji, userPartial: UserPartialResponse): GuildEmojiWithUserResponse {
	const id = emoji.id.toString();
	return {
		id,
		name: emoji.name,
		animated: emoji.isAnimated,
		nsfw: false,
		user: userPartial,
	};
}

export async function mapGuildEmojisWithUsersToResponse(
	emojis: Array<GuildEmoji>,
	userCacheService: Pick<UserCacheService, 'getUserPartialResponses'>,
	requestCache: RequestCache,
): Promise<Array<GuildEmojiWithUserResponse>> {
	const userIds = [...new Set(emojis.map((emoji) => emoji.creatorId))];
	const userPartials = await userCacheService.getUserPartialResponses(userIds, requestCache);
	return emojis
		.filter((emoji) => userPartials.has(emoji.creatorId))
		.map((emoji) => mapEmojiWithUser(emoji, userPartials.get(emoji.creatorId)!));
}

function mapStickerWithUser(sticker: GuildSticker, userPartial: UserPartialResponse): GuildStickerWithUserResponse {
	return {
		id: sticker.id.toString(),
		name: sticker.name,
		description: sticker.description ?? '',
		tags: sticker.tags,
		animated: sticker.animated,
		nsfw: false,
		user: userPartial,
	};
}

export async function mapGuildStickersWithUsersToResponse(
	stickers: Array<GuildSticker>,
	userCacheService: Pick<UserCacheService, 'getUserPartialResponses'>,
	requestCache: RequestCache,
): Promise<Array<GuildStickerWithUserResponse>> {
	const userIds = [...new Set(stickers.map((sticker) => sticker.creatorId))];
	const userPartials = await userCacheService.getUserPartialResponses(userIds, requestCache);
	return stickers
		.filter((sticker) => userPartials.has(sticker.creatorId))
		.map((sticker) => mapStickerWithUser(sticker, userPartials.get(sticker.creatorId)!));
}

function mapBanWithUser(ban: GuildBan, userPartial: UserPartialResponse): GuildBanResponse {
	return {
		user: userPartial,
		reason: ban.reason,
		moderator_id: ban.moderatorId.toString(),
		banned_at: ban.bannedAt.toISOString(),
		expires_at: ban.expiresAt ? ban.expiresAt.toISOString() : null,
	};
}

export async function mapGuildBansToResponse(
	bans: Array<GuildBan>,
	userCacheService: Pick<UserCacheService, 'getUserPartialResponses'>,
	requestCache: RequestCache,
): Promise<Array<GuildBanResponse>> {
	const userIds = [...new Set(bans.map((ban) => ban.userId))];
	const userPartials = await userCacheService.getUserPartialResponses(userIds, requestCache);
	return bans
		.filter((ban) => userPartials.has(ban.userId))
		.map((ban) => mapBanWithUser(ban, userPartials.get(ban.userId)!));
}

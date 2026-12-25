// SPDX-License-Identifier: AGPL-3.0-or-later

import {formatOwnerFields, mapGuildsToAdminResponse} from '@app/api/admin/models/GuildTypes';
import type {GuildID, UserID} from '@app/api/BrandedTypes';
import {createGuildID, createUserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {mapGuildFeatures} from '@app/api/guild/GuildFeatureUtils';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import {getStageInstanceRepository} from '@app/api/stage/StageSingletons';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {MEDIA_PROXY_ICON_SIZE_DEFAULT} from '@fluxer/constants/src/MediaProxyAssetSizes';
import type {MediaProxyImageSize} from '@fluxer/constants/src/MediaProxyImageSizes';
import {STAGE_LIMITS} from '@fluxer/constants/src/StageConstants';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import type {
	ListGuildMembersRequest,
	ListUserGuildsRequest,
	LookupGuildRequest,
} from '@fluxer/schema/src/domains/admin/AdminGuildSchemas';
import type {
	GuildFluxerVoiceReadinessResponse,
	ListGuildEmojisResponse,
	ListGuildStickersResponse,
} from '@fluxer/schema/src/domains/admin/AdminSchemas';

const ADMIN_STICKER_MEDIA_RUNG: MediaProxyImageSize = 320;

const FLUXER_VOICE_READINESS_MEMBER_SCAN_MAX = 50_000;

const BOT_SCAN_PAGE_SIZE = 100;

async function countGuildBotMembers(
	guildRepository: GuildRepository,
	userRepository: UserRepository,
	guildId: GuildID,
	scanMax: number,
): Promise<{botMemberCount: number; complete: boolean}> {
	let botMemberCount = 0;
	let scanned = 0;
	let afterUserId: UserID | undefined;
	while (scanned < scanMax) {
		const pageSize = Math.min(BOT_SCAN_PAGE_SIZE, scanMax - scanned);
		const members = await guildRepository.listMembersPaginated(guildId, pageSize, afterUserId);
		const users = await userRepository.listUsers(members.map((member) => member.userId));
		botMemberCount += users.filter((user) => user.isBot).length;
		scanned += members.length;
		const lastMember = members.at(-1);
		if (!lastMember || members.length < pageSize) {
			return {botMemberCount, complete: true};
		}
		afterUserId = lastMember.userId;
	}
	const remaining = await guildRepository.listMembersPaginated(guildId, 1, afterUserId);
	return {botMemberCount, complete: remaining.length === 0};
}

interface AdminGuildLookupServiceDeps {
	guildRepository: GuildRepository;
	userRepository: UserRepository;
	channelRepository: ChannelRepository;
	gatewayService: IGatewayService;
}

async function listStageInstancesForAdmin(
	guildId: GuildID,
): Promise<Array<{id: string; channel_id: string; topic: string}>> {
	try {
		const rows = await getStageInstanceRepository().listByGuild(guildId);
		return rows.map((row) => ({id: row.id.toString(), channel_id: row.channel_id.toString(), topic: row.topic}));
	} catch (error) {
		Logger.warn({error, guildId: guildId.toString()}, 'Failed to load stage instances for the admin guild lookup');
		return [];
	}
}

export class AdminGuildLookupService {
	constructor(private readonly deps: AdminGuildLookupServiceDeps) {}

	async lookupGuild(data: LookupGuildRequest) {
		const {guildRepository, channelRepository, userRepository} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const guild = await guildRepository.findUnique(guildId);
		if (!guild) {
			return {guild: null};
		}
		const [channels, roles, ownerUser, stageInstances] = await Promise.all([
			channelRepository.channelData.listGuildChannels(guildId, 'maintenance'),
			guildRepository.listRoles(guildId),
			userRepository.findUnique(guild.ownerId),
			listStageInstancesForAdmin(guildId),
		]);
		return {
			guild: {
				id: guild.id.toString(),
				owner_id: guild.ownerId.toString(),
				...formatOwnerFields(ownerUser),
				name: guild.name,
				vanity_url_code: guild.vanityUrlCode,
				icon: guild.iconHash,
				banner: guild.bannerHash,
				splash: guild.splashHash,
				embed_splash: guild.embedSplashHash,
				features: mapGuildFeatures(guild.features),
				badge_ids: Array.from(guild.badgeIds, String),
				verification_level: guild.verificationLevel,
				mfa_level: guild.mfaLevel,
				nsfw_level: guild.nsfwLevel,
				nsfw: guild.nsfw,
				content_warning_level: guild.contentWarningLevel as 0 | 1,
				content_warning_text: guild.contentWarningText,
				explicit_content_filter: guild.explicitContentFilter,
				default_message_notifications: guild.defaultMessageNotifications,
				afk_channel_id: guild.afkChannelId?.toString() ?? null,
				afk_timeout: guild.afkTimeout,
				max_stage_video_channel_users: guild.maxStageVideoChannelUsers ?? STAGE_LIMITS.DEFAULT_MAX_VIDEO_USERS,
				stage_instances: stageInstances,
				system_channel_id: guild.systemChannelId?.toString() ?? null,
				system_channel_flags: guild.systemChannelFlags,
				rules_channel_id: guild.rulesChannelId?.toString() ?? null,
				disabled_operations: guild.disabledOperations,
				member_count: guild.memberCount,
				planned_join_waves_until: guild.plannedJoinWavesUntil?.toISOString() ?? null,
				channels: channels.map((c) => ({
					id: c.id.toString(),
					name: c.name,
					type: c.type,
					position: c.position,
					parent_id: c.parentId?.toString() ?? null,
					nsfw: c.isNsfw,
					nsfw_override: c.nsfwOverride,
					content_warning_level: c.contentWarningLevel as 0 | 1,
					content_warning_text: c.contentWarningText,
					url: c.url,
				})),
				roles: roles.map((r) => ({
					id: r.id.toString(),
					name: r.name,
					color: r.color,
					position: r.position,
					permissions: r.permissions.toString(),
					hoist: r.isHoisted,
					mentionable: r.isMentionable,
					icon: r.iconHash,
					unicode_emoji: r.unicodeEmoji,
					managed: r.isManaged,
				})),
			},
		};
	}

	async listUserGuilds(data: ListUserGuildsRequest) {
		const {userRepository, guildRepository, gatewayService} = this.deps;
		const userId = createUserID(data.user_id);
		await userRepository.findUniqueAssert(userId);
		let guildIds = await userRepository.getUserGuildIds(userId);
		guildIds.sort((a, b) => {
			if (a < b) return -1;
			if (a > b) return 1;
			return 0;
		});
		if (data.after != null) {
			const afterId = createGuildID(data.after);
			const afterIndex = guildIds.indexOf(afterId);
			if (afterIndex !== -1) {
				guildIds = guildIds.slice(afterIndex + 1);
			}
		}
		if (data.before != null) {
			const beforeId = createGuildID(data.before);
			const beforeIndex = guildIds.indexOf(beforeId);
			if (beforeIndex !== -1) {
				guildIds = guildIds.slice(0, beforeIndex);
			}
		}
		const limit = data.limit ?? 200;
		guildIds = guildIds.slice(0, limit);
		const guilds = await guildRepository.listGuilds(guildIds);
		const ownerIds = [...new Set(guilds.map((g) => g.ownerId))];
		const ownerUsers = await Promise.all(ownerIds.map((id) => userRepository.findUnique(id)));
		const ownerMap = new Map<string, NonNullable<(typeof ownerUsers)[number]>>();
		for (let i = 0; i < ownerIds.length; i++) {
			const owner = ownerUsers[i];
			if (owner) {
				ownerMap.set(ownerIds[i].toString(), owner);
			}
		}
		const result = mapGuildsToAdminResponse(guilds, ownerMap);
		if (data.with_counts) {
			const countsPromises = guilds.map((g) => gatewayService.getGuildCounts(g.id));
			const counts = await Promise.all(countsPromises);
			return {
				guilds: result.guilds.map((g, i) => ({
					...g,
					approximate_member_count: counts[i].memberCount,
					approximate_presence_count: counts[i].presenceCount,
				})),
			};
		}
		return result;
	}

	async listGuildMembers(data: ListGuildMembersRequest) {
		const {gatewayService} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const limit = data.limit ?? 50;
		const offset = data.offset ?? 0;
		const result = await gatewayService.listGuildMembers({
			guildId,
			limit,
			offset,
		});
		return {
			members: result.members,
			total: result.total,
			limit,
			offset,
		};
	}

	async getFluxerVoiceReadiness(guildId: GuildID): Promise<GuildFluxerVoiceReadinessResponse> {
		const {guildRepository, userRepository} = this.deps;
		const guild = await guildRepository.findUnique(guildId);
		if (!guild) {
			throw new UnknownGuildError();
		}
		const {botMemberCount, complete} = await countGuildBotMembers(
			guildRepository,
			userRepository,
			guildId,
			FLUXER_VOICE_READINESS_MEMBER_SCAN_MAX,
		);
		return {
			member_count: guild.memberCount,
			bot_member_count: botMemberCount,
			bot_count_complete: complete,
		};
	}

	async listGuildEmojis(guildId: GuildID): Promise<ListGuildEmojisResponse> {
		const {guildRepository} = this.deps;
		const emojis = await guildRepository.listEmojis(guildId);
		return {
			guild_id: guildId.toString(),
			emojis: emojis.map((emoji) => {
				const emojiId = emoji.id.toString();
				return {
					id: emojiId,
					name: emoji.name,
					animated: emoji.isAnimated,
					creator_id: emoji.creatorId.toString(),
					media_url: this.buildEmojiMediaUrl(emojiId, emoji.isAnimated),
				};
			}),
		};
	}

	async listGuildStickers(guildId: GuildID): Promise<ListGuildStickersResponse> {
		const {guildRepository} = this.deps;
		const stickers = await guildRepository.listStickers(guildId);
		return {
			guild_id: guildId.toString(),
			stickers: stickers.map((sticker) => {
				const stickerId = sticker.id.toString();
				return {
					id: stickerId,
					name: sticker.name,
					animated: sticker.animated,
					creator_id: sticker.creatorId.toString(),
					media_url: this.buildStickerMediaUrl(stickerId, sticker.animated),
				};
			}),
		};
	}

	private buildEmojiMediaUrl(id: string, animated: boolean): string {
		return `${Config.endpoints.media}/emojis/${id}.webp?size=${MEDIA_PROXY_ICON_SIZE_DEFAULT}${animated ? '&animated=true' : ''}`;
	}

	private buildStickerMediaUrl(id: string, animated: boolean): string {
		return `${Config.endpoints.media}/stickers/${id}.webp?size=${ADMIN_STICKER_MEDIA_RUNG}${animated ? '&animated=true' : ''}`;
	}
}

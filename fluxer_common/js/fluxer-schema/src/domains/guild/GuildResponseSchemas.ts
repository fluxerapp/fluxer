// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildSplashCardAlignmentValue} from '@fluxer/constants/src/GuildConstants';
import {
	GuildFeatures,
	GuildOperations,
	GuildOperationsDescriptions,
	MAX_SELF_ASSIGNABLE_ROLE_SECTIONS,
	MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION,
	SystemChannelFlags,
	SystemChannelFlagsDescriptions,
} from '@fluxer/constants/src/GuildConstants';
import {CustomBadgeIdListResponse} from '@fluxer/schema/src/domains/admin/AdminBadgeSchemas';
import {ChannelResponse} from '@fluxer/schema/src/domains/channel/ChannelSchemas';
import {GuildEmojiResponse, GuildStickerResponse} from '@fluxer/schema/src/domains/guild/GuildEmojiSchemas';
import {GuildRoleResponse} from '@fluxer/schema/src/domains/guild/GuildRoleSchemas';
import {
	ContentWarningLevelSchema,
	DefaultMessageNotificationsSchema,
	GuildExplicitContentFilterSchema,
	GuildMFALevelSchema,
	GuildVerificationLevelSchema,
	NSFWLevelSchema,
	SplashCardAlignmentSchema,
} from '@fluxer/schema/src/primitives/GuildValidators';
import {PermissionStringType} from '@fluxer/schema/src/primitives/PermissionValidators';
import {
	coerceNumberFromString,
	createBitflagInt32Type,
	createFlexibleStringLiteralUnion,
	Int32Type,
	SnowflakeStringType,
	withFieldDescription,
	withOpenApiType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {withSchemaMetadata} from '@fluxer/schema/src/SchemaMetadata';
import {z} from 'zod';

function normalizeGuildFeatures(features: Array<string>): Array<string> {
	return Array.from(new Set(features)).sort((first, second) => first.localeCompare(second));
}

export const GuildFeatureSchema = withOpenApiType(
	createFlexibleStringLiteralUnion(
		[
			[GuildFeatures.ANIMATED_ICON, 'ANIMATED_ICON', 'Guild can have an animated icon'],
			[GuildFeatures.ANIMATED_BANNER, 'ANIMATED_BANNER', 'Guild can have an animated banner'],
			[
				GuildFeatures.AUDIO_BITRATE_128_KBPS,
				'AUDIO_BITRATE_128_KBPS',
				'Guild can set a voice channel bitrate of up to 128 kbps',
			],
			[
				GuildFeatures.AUDIO_BITRATE_256_KBPS,
				'AUDIO_BITRATE_256_KBPS',
				'Guild can set a voice channel bitrate of up to 256 kbps',
			],
			[
				GuildFeatures.AUDIO_BITRATE_384_KBPS,
				'AUDIO_BITRATE_384_KBPS',
				'Guild can set a voice channel bitrate of up to 384 kbps',
			],
			[GuildFeatures.BANNER, 'BANNER', 'Guild can have a banner'],
			[
				GuildFeatures.CLONE_EMOJI_DISABLED,
				'CLONE_EMOJI_DISABLED',
				'Deprecated and no longer enforced: emoji cloning is now opt-in through CLONE_EMOJI_ENABLED',
			],
			[
				GuildFeatures.CLONE_EMOJI_ENABLED,
				'CLONE_EMOJI_ENABLED',
				'Guild allows non-members to use the in-app one-click emoji clone shortcut',
			],
			[
				GuildFeatures.CLONE_STICKER_DISABLED,
				'CLONE_STICKER_DISABLED',
				'Deprecated and no longer enforced: sticker cloning is now opt-in through CLONE_STICKER_ENABLED',
			],
			[
				GuildFeatures.CLONE_STICKER_ENABLED,
				'CLONE_STICKER_ENABLED',
				'Guild allows non-members to use the in-app one-click sticker clone shortcut',
			],
			[GuildFeatures.DETACHED_BANNER, 'DETACHED_BANNER', 'Guild banner is detached from splash'],
			[GuildFeatures.INVITE_SPLASH, 'INVITE_SPLASH', 'Guild can have an invite splash'],
			[GuildFeatures.INVITES_DISABLED, 'INVITES_DISABLED', 'Guild has invites disabled'],
			[GuildFeatures.RAID_DETECTED, 'RAID_DETECTED', 'Guild has a detected raid and invites are restricted'],
			[
				GuildFeatures.TEXT_CHANNEL_FLEXIBLE_NAMES,
				'TEXT_CHANNEL_FLEXIBLE_NAMES',
				'Guild allows flexible text channel names',
			],
			[GuildFeatures.HIDE_OWNER_CROWN, 'HIDE_OWNER_CROWN', 'Guild hides the community owner crown icon'],
			[GuildFeatures.MORE_EMOJI, 'MORE_EMOJI', 'Legacy increased emoji slots feature'],
			[GuildFeatures.MORE_STICKERS, 'MORE_STICKERS', 'Legacy increased sticker slots feature'],
			[GuildFeatures.MORE_SOUNDBOARD, 'MORE_SOUNDBOARD', 'Guild has increased soundboard sound slots (96)'],
			[GuildFeatures.SOUNDBOARD, 'SOUNDBOARD', 'Guild has a custom soundboard sound'],
			[GuildFeatures.UNLIMITED_EMOJI, 'UNLIMITED_EMOJI', 'Guild has unlimited emoji slots'],
			[GuildFeatures.UNLIMITED_STICKERS, 'UNLIMITED_STICKERS', 'Guild has unlimited sticker slots'],
			[GuildFeatures.EXPRESSION_PURGE_ALLOWED, 'EXPRESSION_PURGE_ALLOWED', 'Guild allows purging expressions'],
			[GuildFeatures.VANITY_URL, 'VANITY_URL', 'Guild can have a vanity URL'],
			[GuildFeatures.DISCOVERABLE, 'DISCOVERABLE', 'Guild is listed in the public discovery directory'],
			[GuildFeatures.PARTNERED, 'PARTNERED', 'Guild is a partnered guild'],
			[GuildFeatures.VERIFIED, 'VERIFIED', 'Guild is verified'],
			[GuildFeatures.VIP_VOICE, 'VIP_VOICE', 'Guild has VIP voice features'],
			[GuildFeatures.VOICE_E2EE, 'VOICE_E2EE', 'Guild has end-to-end encryption for voice channel calls'],
			[
				GuildFeatures.FLUXER_VOICE,
				'FLUXER_VOICE',
				"Every voice channel in this community runs on Fluxer's new voice system (staff only).",
			],
			[GuildFeatures.UNAVAILABLE_FOR_EVERYONE, 'UNAVAILABLE_FOR_EVERYONE', 'Guild is unavailable for everyone'],
			[
				GuildFeatures.UNAVAILABLE_FOR_EVERYONE_BUT_STAFF,
				'UNAVAILABLE_FOR_EVERYONE_BUT_STAFF',
				'Guild is unavailable except for staff',
			],
			[GuildFeatures.UNAVAILABLE_HIDDEN, 'UNAVAILABLE_HIDDEN', 'Guild is hidden when it is force unavailable'],
			[GuildFeatures.VISIONARY, 'VISIONARY', 'Guild is a visionary guild'],
			[GuildFeatures.LARGE_GUILD_OVERRIDE, 'LARGE_GUILD_OVERRIDE', 'Guild has large guild overrides enabled'],
			[GuildFeatures.VERY_LARGE_GUILD, 'VERY_LARGE_GUILD', 'Guild has increased member capacity enabled'],
			[
				GuildFeatures.ANNOUNCEMENT_CHANNELS_DISABLED,
				'ANNOUNCEMENT_CHANNELS_DISABLED',
				'Guild cannot publish announcement messages or gain new followers',
			],
			[
				GuildFeatures.VISITS_ENABLED,
				'VISITS_ENABLED',
				'People with an invite or a discovery listing can read channels that @everyone can see without joining',
			],
			[
				GuildFeatures.MEMBER_DMS_DISABLED,
				'MEMBER_DMS_DISABLED',
				"Members who aren't friends can't use the guild as a shared guild for direct messages",
			],
			[
				GuildFeatures.PLANNED_JOIN_WAVES,
				'PLANNED_JOIN_WAVES',
				'Guild expects large planned waves of new members. Invites are not paused after a raid',
			],
			[
				GuildFeatures.STAGE_CHANNELS,
				'STAGE_CHANNELS',
				'Deprecated and has no effect: every guild without STAGE_CHANNELS_DISABLED has stage channels',
			],
			[GuildFeatures.STAGE_CHANNELS_DISABLED, 'STAGE_CHANNELS_DISABLED', 'Guild cannot create or run stage channels'],
			[
				GuildFeatures.SELF_ASSIGNABLE_ROLES,
				'SELF_ASSIGNABLE_ROLES',
				'Guild can set up self-assignable role sections and turn on SELF_ASSIGNABLE_ROLES_ENABLED, even when the self_assignable_roles experiment leaves out the member making the change',
			],
			[
				GuildFeatures.SELF_ASSIGNABLE_ROLES_ENABLED,
				'SELF_ASSIGNABLE_ROLES_ENABLED',
				'Members can add and remove the roles in self_assignable_role_sections on themselves',
			],
			[GuildFeatures.POLLS, 'POLLS', 'Deprecated and has no effect: polls are available in every guild'],
		],
		'A guild feature flag',
	),
	'GuildFeature',
);
const GuildFeatureListSchema = z
	.array(GuildFeatureSchema)
	.overwrite(normalizeGuildFeatures)
	.describe('Array of guild feature flags');
export const GuildSelfAssignableRoleResponse = z.object({
	id: SnowflakeStringType.describe('The ID of the role'),
	description: z.string().describe('Plain text shown with the role. Empty when the role has none'),
});

export type GuildSelfAssignableRoleResponse = z.infer<typeof GuildSelfAssignableRoleResponse>;

export const GuildSelfAssignableRoleSectionResponse = z.object({
	id: SnowflakeStringType.describe('The unique identifier for this section'),
	content: z.string().describe('Markdown text shown above the roles. Empty when the section has no text'),
	roles: z
		.array(GuildSelfAssignableRoleResponse)
		.max(MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION)
		.describe('The roles members can add and remove on themselves, in display order'),
	max_roles: z
		.int()
		.nullable()
		.describe(
			'The most roles a member can choose from this section, or null for no limit. With 1, choosing another role swaps it for the one they have',
		),
	required_role_ids: z
		.array(SnowflakeStringType)
		.max(MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION)
		.describe(
			"IDs of roles a member needs one of to add or remove this section's roles. Empty when everyone can. May include a deleted role",
		),
});

export type GuildSelfAssignableRoleSectionResponse = z.infer<typeof GuildSelfAssignableRoleSectionResponse>;

export const GuildSelfAssignableRoleSectionListResponse = z
	.array(GuildSelfAssignableRoleSectionResponse)
	.max(MAX_SELF_ASSIGNABLE_ROLE_SECTIONS)
	.describe('Self-assignable role sections in display order');

export type GuildSelfAssignableRoleSectionListResponse = z.infer<typeof GuildSelfAssignableRoleSectionListResponse>;
export const GuildResponse = z.object({
	id: SnowflakeStringType.describe('The unique identifier for this guild'),
	name: z.string().describe('The name of the guild'),
	icon: z.string().nullish().describe('The hash of the guild icon'),
	banner: z.string().nullish().describe('The hash of the guild banner'),
	banner_width: Int32Type.nullish().describe('The width of the guild banner in pixels'),
	banner_height: Int32Type.nullish().describe('The height of the guild banner in pixels'),
	splash: z.string().nullish().describe('The hash of the guild splash screen'),
	splash_width: Int32Type.nullish().describe('The width of the guild splash in pixels'),
	splash_height: Int32Type.nullish().describe('The height of the guild splash in pixels'),
	splash_card_alignment: SplashCardAlignmentSchema.describe('The alignment of the splash card'),
	embed_splash: z.string().nullish().describe('The hash of the embedded invite splash'),
	embed_splash_width: Int32Type.nullish().describe('The width of the embedded invite splash in pixels'),
	embed_splash_height: Int32Type.nullish().describe('The height of the embedded invite splash in pixels'),
	vanity_url_code: z.string().nullish().describe('The vanity URL code for the guild'),
	owner_id: SnowflakeStringType.describe('The ID of the guild owner'),
	system_channel_id: SnowflakeStringType.nullish().describe('The ID of the channel where system messages are sent'),
	system_channel_flags: createBitflagInt32Type(
		SystemChannelFlags,
		SystemChannelFlagsDescriptions,
		'System channel message flags',
		'SystemChannelFlags',
	),
	rules_channel_id: SnowflakeStringType.nullish().describe('The ID of the rules channel'),
	afk_channel_id: SnowflakeStringType.nullish().describe('The ID of the AFK voice channel'),
	afk_timeout: Int32Type.describe('AFK timeout in seconds before moving users to the AFK channel'),
	max_stage_video_channel_users: Int32Type.optional().describe(
		'Most participants a stage channel can have while speakers use video',
	),
	features: GuildFeatureListSchema,
	badge_ids: CustomBadgeIdListResponse.describe(
		'IDs of the custom badges assigned to the community. Look them up in guild_badges of the instance discovery document. When guild_badges_partial is true, look up the IDs that are not there with GET /instance/badges?ids=...&version=custom_badges_version, and skip IDs that it does not return',
	),
	verification_level: withFieldDescription(
		GuildVerificationLevelSchema,
		'Required verification level for members to participate',
	),
	mfa_level: withFieldDescription(GuildMFALevelSchema, 'Required MFA level for moderation actions'),
	nsfw_level: withFieldDescription(NSFWLevelSchema, 'The NSFW level of the guild (legacy; derived from nsfw)'),
	nsfw: z.boolean().describe('Whether the guild is marked as adult (18+) content'),
	content_warning_level: withFieldDescription(
		ContentWarningLevelSchema,
		'Whether the guild displays a content warning before entering',
	),
	content_warning_text: z
		.string()
		.nullish()
		.describe('Custom guild-wide content warning text; null falls back to a localized default'),
	explicit_content_filter: withFieldDescription(
		GuildExplicitContentFilterSchema,
		'Level of content filtering for explicit media',
	),
	default_message_notifications: withFieldDescription(
		DefaultMessageNotificationsSchema,
		'Default notification level for new members',
	),
	disabled_operations: coerceNumberFromString(
		createBitflagInt32Type(
			GuildOperations,
			GuildOperationsDescriptions,
			'Bitfield of disabled operations in the guild',
			'GuildOperations',
		),
	),
	message_history_cutoff: z.iso
		.datetime()
		.nullish()
		.describe(
			'ISO8601 timestamp controlling how far back members without Read Message History can access messages. When null, no historical access is allowed.',
		),
	self_assignable_role_sections: z
		.array(GuildSelfAssignableRoleSectionResponse)
		.max(MAX_SELF_ASSIGNABLE_ROLE_SECTIONS)
		.describe(
			'Sections of roles that members can add and remove on themselves, in display order. Members can only use them while the guild has the SELF_ASSIGNABLE_ROLES_ENABLED feature',
		),
	permissions: PermissionStringType.optional().describe('The current user permissions in this guild when available'),
	roles: z.array(GuildRoleResponse).optional().describe('Roles in the guild from gateway state'),
	emojis: z.array(GuildEmojiResponse).optional().describe('Emojis in the guild from gateway state'),
	stickers: z.array(GuildStickerResponse).optional().describe('Stickers in the guild from gateway state'),
	channels: z.array(ChannelResponse).optional().describe('Channels visible to the requesting user from gateway state'),
	member_count: Int32Type.optional().describe('Total number of members in the guild'),
	online_count: Int32Type.optional().describe('Number of online members visible in the guild'),
	approximate_member_count: Int32Type.optional().describe(
		'Approximate total member count (only when with_counts is true)',
	),
	approximate_presence_count: Int32Type.optional().describe(
		'Approximate online member count (only when with_counts is true)',
	),
	threads_active: withSchemaMetadata(
		z
			.literal(true)
			.describe(
				'Present and true when threads, forum and media channels are active in this guild for the requesting client. Only set on the current user guild list',
			),
		{experiment: 'channel_threads'},
	).optional(),
	visiting: withSchemaMetadata(
		z.literal(true).describe('Present and true when the requesting user is visiting the guild without being a member'),
		{experiment: 'guild_visits'},
	).optional(),
});

export type GuildResponse = z.infer<typeof GuildResponse>;

export const GuildPartialResponse = GuildResponse.pick({
	id: true,
	name: true,
	icon: true,
	banner: true,
	banner_width: true,
	banner_height: true,
	splash: true,
	splash_width: true,
	splash_height: true,
	splash_card_alignment: true,
	embed_splash: true,
	embed_splash_width: true,
	embed_splash_height: true,
	features: true,
	badge_ids: true,
}).extend({
	visits_enabled: withSchemaMetadata(
		z
			.boolean()
			.describe(
				'Whether opening this invite starts a visit instead of a join for the requesting user. Omitted for a caller outside the guild visits experiment',
			),
		{experiment: 'guild_visits'},
	).optional(),
});

export type GuildPartialResponse = z.infer<typeof GuildPartialResponse>;

export const GuildVanityURLResponse = z.object({
	code: z.string().nullish().describe('The vanity URL code for the guild'),
	uses: Int32Type.describe('The number of times this vanity URL has been used'),
});

export type GuildVanityURLResponse = z.infer<typeof GuildVanityURLResponse>;

export interface Guild {
	readonly id: string;
	readonly name: string;
	readonly icon: string | null;
	readonly banner?: string | null;
	readonly banner_width?: number | null;
	readonly banner_height?: number | null;
	readonly splash?: string | null;
	readonly splash_width?: number | null;
	readonly splash_height?: number | null;
	readonly splash_card_alignment?: GuildSplashCardAlignmentValue;
	readonly embed_splash?: string | null;
	readonly embed_splash_width?: number | null;
	readonly embed_splash_height?: number | null;
	readonly vanity_url_code: string | null;
	readonly owner_id: string;
	readonly system_channel_id: string | null;
	readonly system_channel_flags?: number;
	readonly rules_channel_id?: string | null;
	readonly afk_channel_id?: string | null;
	readonly afk_timeout?: number;
	readonly max_stage_video_channel_users?: number;
	readonly features: ReadonlyArray<string>;
	readonly badge_ids?: ReadonlyArray<string>;
	readonly verification_level?: number;
	readonly mfa_level?: number;
	readonly nsfw_level?: number;
	readonly nsfw?: boolean;
	readonly content_warning_level?: number;
	readonly content_warning_text?: string | null;
	readonly explicit_content_filter?: number;
	readonly default_message_notifications?: number;
	readonly disabled_operations?: number;
	readonly message_history_cutoff?: string | null;
	readonly self_assignable_role_sections?: ReadonlyArray<GuildSelfAssignableRoleSectionResponse>;
	readonly joined_at?: string;
	readonly unavailable?: boolean;
	readonly visiting?: boolean;
	readonly unavailable_hidden?: boolean;
	readonly member_count?: number;
	readonly online_count?: number;
	readonly approximate_member_count?: number;
	readonly approximate_presence_count?: number;
	readonly roles?: ReadonlyArray<GuildRoleResponse>;
	readonly emojis?: ReadonlyArray<GuildEmojiResponse>;
	readonly stickers?: ReadonlyArray<GuildStickerResponse>;
	readonly channels?: ReadonlyArray<ChannelResponse>;
}

export const GuildListResponse = z.array(GuildResponse);

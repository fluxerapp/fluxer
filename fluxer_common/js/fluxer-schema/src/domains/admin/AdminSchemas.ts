// SPDX-License-Identifier: AGPL-3.0-or-later

import {MAX_CONNECTION_PROVIDERS} from '@fluxer/constants/src/ConnectionConstants';
import {
	GIFT_CODE_DURATION_TYPE_DEFINITIONS,
	MAX_GIFT_CODES_PER_REQUEST,
	MAX_GIFT_DURATION_QUANTITY,
} from '@fluxer/constants/src/GiftCodeConstants';
import {
	CONTENT_WARNING_TEXT_MAX_LENGTH,
	SystemChannelFlags,
	SystemChannelFlagsDescriptions,
} from '@fluxer/constants/src/GuildConstants';
import {LIMIT_KEY_METADATA, LIMIT_KEYS} from '@fluxer/constants/src/LimitConfigMetadata';
import {SmtpTlsModes} from '@fluxer/constants/src/SmtpConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {
	EmailDeliveryModeSchema,
	EmailDeliveryStateSchema,
	InstantAccountAvailabilitySchema,
} from '@fluxer/schema/src/domains/account/AccountTierSchemas';
import {
	AccountsConfigSchema,
	AccountsConfigUpdateRequest,
	AuthConfigSchema,
	AuthConfigUpdateRequest,
} from '@fluxer/schema/src/domains/admin/AccountsConfigSchemas';
import {ADMIN_ACL_COUNT, AdminAclType} from '@fluxer/schema/src/domains/admin/AdminAclType';
import {AdminArchiveResponseSchema} from '@fluxer/schema/src/domains/admin/AdminArchiveSchemas';
import {CustomBadgeIdListResponse} from '@fluxer/schema/src/domains/admin/AdminBadgeSchemas';
import {GuildAdminResponse} from '@fluxer/schema/src/domains/admin/AdminGuildSchemas';
import {ReportNoteResponse} from '@fluxer/schema/src/domains/admin/AdminReportNoteSchemas';
import {UserAdminResponseSchema} from '@fluxer/schema/src/domains/admin/AdminUserSchemas';
import {CaptchaConfigResponse, CaptchaConfigUpdateRequest} from '@fluxer/schema/src/domains/admin/CaptchaSchemas';
import {
	DomainMigrationConfigResponse,
	DomainMigrationConfigUpdateRequest,
} from '@fluxer/schema/src/domains/admin/DomainMigrationSchemas';
import {
	FluxerVoiceConfigResponse,
	FluxerVoiceConfigUpdateRequest,
} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';
import {
	GatewayRolloutConfigResponse,
	GatewayRolloutConfigUpdateRequest,
} from '@fluxer/schema/src/domains/admin/GatewayRolloutSchemas';
import {
	GuildVisitsConfigResponse,
	GuildVisitsConfigUpdateRequest,
} from '@fluxer/schema/src/domains/admin/GuildVisitsSchemas';
import {
	InstanceBillingResponse,
	InstanceBillingUpdateRequest,
} from '@fluxer/schema/src/domains/admin/InstanceBillingSchemas';
import {
	DistributionPricingConfigResponse,
	DistributionPricingUpdateRequest,
} from '@fluxer/schema/src/domains/admin/InstanceDistributionPricingSchemas';
import {
	PublicStatsConfigResponse,
	PublicStatsConfigUpdateRequest,
} from '@fluxer/schema/src/domains/admin/PublicStatsSchemas';
import {PushRelayConfigResponse, PushRelayConfigUpdateRequest} from '@fluxer/schema/src/domains/admin/PushRelaySchemas';
import {
	SelfAssignableRolesConfigResponse,
	SelfAssignableRolesConfigUpdateRequest,
} from '@fluxer/schema/src/domains/admin/SelfAssignableRolesSchemas';
import {
	StageChannelsConfigResponse,
	StageChannelsConfigUpdateRequest,
} from '@fluxer/schema/src/domains/admin/StageChannelsSchemas';
import {VoiceP2pConfigResponse, VoiceP2pConfigUpdateRequest} from '@fluxer/schema/src/domains/admin/VoiceP2pSchemas';
import {ConnectionProviderIdType} from '@fluxer/schema/src/domains/connection/OAuthConnectionSchemas';
import {
	ExperimentDeliveryConfigResponse,
	ExperimentDeliveryConfigUpdateRequest,
} from '@fluxer/schema/src/domains/experiment/ExperimentSchemas';
import {GuildMemberResponse} from '@fluxer/schema/src/domains/guild/GuildMemberSchemas';
import {
	AccountIdentityLockReasonSchema,
	AccountIdentityModeSchema,
	InstanceNoticeSchema,
	InstanceRegistrationModeSchema,
	TagStyleSchema,
} from '@fluxer/schema/src/domains/instance/InstanceSchemas';
import {MessageEmbedResponse} from '@fluxer/schema/src/domains/message/EmbedSchemas';
import {MessageResponseSchema} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import {MessagePollResponse} from '@fluxer/schema/src/domains/message/PollSchemas';
import {withBase64Binary} from '@fluxer/schema/src/primitives/Base64BinaryFields';
import {ChannelTypeSchema} from '@fluxer/schema/src/primitives/ChannelValidators';
import {
	ContentWarningLevelSchema,
	DefaultMessageNotificationsSchema,
	GuildExplicitContentFilterSchema,
	GuildMFALevelSchema,
	GuildVerificationLevelSchema,
	NSFWLevelSchema,
} from '@fluxer/schema/src/primitives/GuildValidators';
import {PermissionStringType} from '@fluxer/schema/src/primitives/PermissionValidators';
import {createQueryIntegerType, QueryBooleanType} from '@fluxer/schema/src/primitives/QueryValidators';
import {
	createBitflagInt32Type,
	createInt32EnumType,
	createNamedStringLiteralUnion,
	createStringType,
	Int32Type,
	Int64StringType,
	NonNegativeSafeIntegerType,
	SnowflakeStringType,
	SnowflakeType,
	withOpenApiType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {EmailBlocklistEntryType, EmailType} from '@fluxer/schema/src/primitives/UserValidators';
import {WebhookTypeSchema} from '@fluxer/schema/src/primitives/WebhookValidators';
import {schemaMetadata} from '@fluxer/schema/src/SchemaMetadata';
import {z} from 'zod';

const ReportStatusSchema = withOpenApiType(
	createInt32EnumType(
		[
			[0, 'PENDING', 'Report is pending review'],
			[1, 'RESOLVED', 'Report has been resolved'],
		],
		'The status of the report',
		'ReportStatus',
	),
	'ReportStatus',
);
const ReportTypeSchema = withOpenApiType(
	createInt32EnumType(
		[
			[0, 'MESSAGE', 'Report of a message'],
			[1, 'USER', 'Report of a user'],
			[2, 'GUILD', 'Report of a guild'],
		],
		'The type of entity being reported',
		'ReportType',
	),
	'ReportType',
);
const SortOrderEnum = createNamedStringLiteralUnion(
	[
		['asc', 'asc', 'Ascending order (oldest first)'],
		['desc', 'desc', 'Descending order (newest first)'],
	],
	'Sort order direction',
);
const AuditLogSortByEnum = createNamedStringLiteralUnion(
	[
		['createdAt', 'createdAt', 'Sort by creation timestamp'],
		['relevance', 'relevance', 'Sort by search relevance score'],
	],
	'Field to sort audit logs by',
);
const AdminAuditAccessEnum = createNamedStringLiteralUnion(
	[
		['read', 'read', 'An entry recorded by an operation that only reads data'],
		['write', 'write', 'An entry recorded by an operation that changes data or triggers work'],
	],
	'Whether the recorded operation read data or changed it',
);
export type AdminAuditAccess = z.infer<typeof AdminAuditAccessEnum>;
const ReportSortByEnum = createNamedStringLiteralUnion(
	[
		['createdAt', 'createdAt', 'Sort by creation timestamp'],
		['reportedAt', 'reportedAt', 'Sort by report submission timestamp'],
		['resolvedAt', 'resolvedAt', 'Sort by resolution timestamp'],
	],
	'Field to sort reports by',
);
const ArchiveListSubjectTypeEnum = createNamedStringLiteralUnion(
	[
		['user', 'user', 'List user archives'],
		['guild', 'guild', 'List guild archives'],
		['all', 'all', 'List all archives'],
	],
	'Type of archives to list',
);
const SearchIndexTypeEnum = createNamedStringLiteralUnion(
	[
		['guilds', 'guilds', 'Guild search index'],
		['users', 'users', 'User search index'],
		['reports', 'reports', 'Report search index'],
		['audit_logs', 'audit_logs', 'Audit log search index'],
		['channel_messages', 'channel_messages', 'Channel message search index'],
		['guild_members', 'guild_members', 'Guild member search index'],
		['discovery', 'discovery', 'Discovery guild search index'],
		['threads', 'threads', 'Thread search index'],
		['all', 'all', 'Every search index, with messages in every channel and DM'],
	],
	'Type of search index to refresh',
);
export const AuditLogIdParam = z.object({
	log_id: SnowflakeType.describe('The ID of the audit log entry'),
});

export type AuditLogIdParam = z.infer<typeof AuditLogIdParam>;

export const ListAdminAuditLogsQuery = z.object({
	q: createStringType(1, 1024).optional().describe('Free-text query run against the audit log search index'),
	admin_user_id: SnowflakeType.optional().describe('Filter by admin user who performed the action'),
	target_type: createStringType(1, 64).optional().describe('Filter by target entity type'),
	target_id: z.string().optional().describe('Filter by target entity ID (user, channel, role, invite code, etc.)'),
	access: AdminAuditAccessEnum.optional().describe(
		'Only return entries recorded by reads or only entries recorded by writes',
	),
	sort_by: AuditLogSortByEnum.default('createdAt'),
	sort_order: SortOrderEnum.default('desc'),
	limit: createQueryIntegerType({defaultValue: 50, minValue: 1, maxValue: 200}).describe(
		'Maximum number of entries to return',
	),
	offset: createQueryIntegerType({defaultValue: 0, minValue: 0}).describe('Number of entries to skip'),
});

export type ListAdminAuditLogsQuery = z.infer<typeof ListAdminAuditLogsQuery>;

const ReportTargetKeyType = z
	.string()
	.regex(/^(user|webhook|guild|message|report):[0-9]{1,20}$/)
	.describe(
		'Only return reports about this target: user:<id> for an account and the messages it sent, webhook:<id> for messages sent by a webhook, guild:<id> for a community, message:<id> for a message whose author is unknown, report:<id> for a report with no other target',
	);

export const SearchReportsRequest = z.object({
	query: createStringType(1, 1024).optional().describe('Search query string'),
	limit: z.number().int().min(1).max(200).default(50).describe('Maximum number of entries to return'),
	offset: z.number().int().min(0).default(0).describe('Number of entries to skip'),
	reporter_id: SnowflakeType.optional().describe('Filter by user who submitted the report'),
	status: ReportStatusSchema.optional(),
	report_type: ReportTypeSchema.optional(),
	category: createStringType(1, 128).optional().describe('Filter by report category'),
	reason: createStringType(1, 64).optional().describe('Filter by report reason key'),
	reported_user_id: SnowflakeType.optional().describe('Filter by reported user ID'),
	reported_webhook_id: SnowflakeType.optional().describe('Filter by the webhook that sent the reported message'),
	reported_guild_id: SnowflakeType.optional().describe('Filter by reported guild ID'),
	reported_channel_id: SnowflakeType.optional().describe('Filter by reported channel ID'),
	guild_context_id: SnowflakeType.optional().describe('Filter by guild context where report was made'),
	resolved_by_admin_id: SnowflakeType.optional().describe('Filter by admin who resolved the report'),
	target_key: ReportTargetKeyType.optional(),
	sort_by: ReportSortByEnum.default('reportedAt'),
	sort_order: SortOrderEnum.default('desc'),
});

export type SearchReportsRequest = z.infer<typeof SearchReportsRequest>;

const ReportStatusFilterEnum = createNamedStringLiteralUnion(
	[
		['pending', 'pending', 'Only reports that are waiting to be reviewed'],
		['resolved', 'resolved', 'Only reports that have been resolved'],
	],
	'Only return reports with this status',
);

const ReportTypeFilterEnum = createNamedStringLiteralUnion(
	[
		['message', 'message', 'Only reports about a message'],
		['user', 'user', 'Only reports about a user'],
		['guild', 'guild', 'Only reports about a community'],
	],
	'Only return reports about this kind of entity',
);

const ReportSortByQueryEnum = createNamedStringLiteralUnion(
	[
		['created_at', 'created_at', 'Sort by the time the report was created'],
		['reported_at', 'reported_at', 'Sort by the time the report was submitted'],
		['resolved_at', 'resolved_at', 'Sort by the time the report was resolved'],
	],
	'The field to sort the reports by',
);

export const ListReportsQuery = z.object({
	q: createStringType(1, 1024).optional().describe('Free-text query matched against the searchable report fields'),
	status: ReportStatusFilterEnum.optional().describe('Only return reports with this status'),
	report_type: ReportTypeFilterEnum.optional().describe('Only return reports about this kind of entity'),
	category: createStringType(1, 128).optional().describe('Only return reports filed under this category'),
	reason: createStringType(1, 64).optional().describe('Only return reports filed with this report reason key'),
	reporter_id: SnowflakeType.optional().describe('Only return reports submitted by this user'),
	reported_user_id: SnowflakeType.optional().describe('Only return reports about this user'),
	reported_webhook_id: SnowflakeType.optional().describe('Only return reports about messages sent by this webhook'),
	reported_guild_id: SnowflakeType.optional().describe('Only return reports about this community'),
	reported_channel_id: SnowflakeType.optional().describe('Only return reports about content in this channel'),
	guild_context_id: SnowflakeType.optional().describe('Only return reports filed from within this community'),
	resolved_by_admin_id: SnowflakeType.optional().describe('Only return reports resolved by this admin'),
	target_key: ReportTargetKeyType.optional(),
	sort_by: ReportSortByQueryEnum.default('reported_at').describe('The field to sort the reports by'),
	sort_order: SortOrderEnum.default('desc').describe('The direction to sort the reports in'),
	limit: createQueryIntegerType({defaultValue: 50, minValue: 1, maxValue: 200}).describe(
		'Maximum number of reports to return (1-200, default 50)',
	),
	offset: createQueryIntegerType({defaultValue: 0, minValue: 0, maxValue: 10000}).describe('Number of reports to skip'),
});

export type ListReportsQuery = z.infer<typeof ListReportsQuery>;

const MAX_REPORT_GROUP_WINDOW = 1000;

export const ListReportGroupsQuery = ListReportsQuery.omit({sort_by: true, limit: true, offset: true}).extend({
	sort_order: SortOrderEnum.default('asc').describe(
		'asc puts the group with the oldest report first, desc puts the group with the newest report first',
	),
	limit: createQueryIntegerType({defaultValue: 25, minValue: 1, maxValue: 100}).describe(
		'Maximum number of groups to return (1-100, default 25)',
	),
	offset: createQueryIntegerType({defaultValue: 0, minValue: 0, maxValue: MAX_REPORT_GROUP_WINDOW}).describe(
		'Number of groups to skip',
	),
});

export type ListReportGroupsQuery = z.infer<typeof ListReportGroupsQuery>;

const ReportResolutionEnum = createNamedStringLiteralUnion(
	[
		['actioned', 'actioned', 'The report was valid and action was taken'],
		['no_violation', 'no_violation', 'The report was reviewed and no violation was found'],
		['duplicate', 'duplicate', 'The report repeats one that was already handled'],
	],
	'How the report was resolved',
);

const ReportItemOutcomeEnum = createNamedStringLiteralUnion(
	[
		['removed', 'removed', 'The reported content, profile field or community was removed'],
		['warned', 'warned', 'The account responsible for the reported item was warned'],
		['restricted', 'restricted', 'The reported account was restricted and the content was left up'],
		['action_taken', 'action_taken', 'Action was taken under the rules, and the reporter is not told which'],
		['no_violation', 'no_violation', 'The reported content or account does not break the rules and was left as it is'],
		['support_offered', 'support_offered', 'The team sent the person support resources and left the content as it is'],
	],
	'What happened to the reported item',
);

export type ReportItemOutcome = z.infer<typeof ReportItemOutcomeEnum>;

export const UpdateReportRequest = z.object({
	status: z.literal('resolved').describe('The status to move the report to'),
	public_comment: createStringType(0, 512).optional().describe('Public comment to include with the resolution'),
	notify_reporter: z
		.boolean()
		.default(true)
		.describe(
			'Whether to include the public comment in the notice sent to the reporter. The reporter is notified either way',
		),
	resolution: ReportResolutionEnum.describe('How the report was resolved'),
	outcome: ReportItemOutcomeEnum.optional().describe(
		'What happened to the reported content or account. Required for actioned, where no_violation and support_offered are refused. Optional for no_violation, where it can be no_violation or support_offered. Refused for duplicate. The reporter is told it',
	),
	duplicate_of: SnowflakeType.optional().describe(
		'The report this one repeats. Required for duplicate and refused otherwise. The reporter is told the outcome of that report, or nothing while it has none',
	),
});

export type UpdateReportRequest = z.infer<typeof UpdateReportRequest>;

const MAX_REPORTS_PER_RESOLVE = 100;

export const ResolveReportsRequest = UpdateReportRequest.omit({status: true}).extend({
	report_ids: z
		.array(SnowflakeType)
		.min(1)
		.max(MAX_REPORTS_PER_RESOLVE)
		.describe('The reports to resolve, at most 100. Each one is resolved on its own with the same resolution'),
});

export const SearchIndexNameParam = z.object({
	index_name: SearchIndexTypeEnum.describe('The name of the search index'),
});

export type SearchIndexNameParam = z.infer<typeof SearchIndexNameParam>;

export const RefreshSearchIndexRequest = z.object({
	guild_id: SnowflakeType.optional().describe('Specific guild ID to reindex'),
});

export type RefreshSearchIndexRequest = z.infer<typeof RefreshSearchIndexRequest>;

export const SearchIndexRefreshIdParam = z.object({
	job_id: createStringType(1, 128).describe('ID of the index refresh to read'),
});

export type SearchIndexRefreshIdParam = z.infer<typeof SearchIndexRefreshIdParam>;

export const PurgeGuildAssetsRequest = z.object({
	ids: z.array(createStringType(1, 64)).max(100).describe('List of asset IDs to purge'),
});

export type PurgeGuildAssetsRequest = z.infer<typeof PurgeGuildAssetsRequest>;

export const AdminArchiveCreateRequest = z.object({
	include_attachments: z.boolean().default(false).describe('Whether to include attachment binaries in the archive'),
});

export type AdminArchiveCreateRequest = z.infer<typeof AdminArchiveCreateRequest>;

export const ListArchivesQuery = z
	.object({
		subject_type: ArchiveListSubjectTypeEnum.default('all'),
		subject_id: SnowflakeType.optional().describe('Filter by specific subject ID'),
		requested_by: SnowflakeType.optional().describe('Filter by user who requested the archive'),
		limit: createQueryIntegerType({defaultValue: 50, minValue: 1, maxValue: 200}).describe(
			'Maximum number of archives to return (1-200, default 50)',
		),
		include_expired: QueryBooleanType.describe('Whether to include archives past their expires_at'),
	})
	.superRefine((value, ctx) => {
		if (value.subject_id !== undefined && value.subject_type === 'all') {
			ctx.addIssue({
				code: 'custom',
				message: 'subject_type must name user or guild when subject_id is supplied',
				path: ['subject_type'],
			});
		}
	});

export type ListArchivesQuery = z.infer<typeof ListArchivesQuery>;

export const IP_BAN_MAX_HOURS = 8760;

const IpOrCidrType = z.union([z.ipv4(), z.ipv6(), z.cidrv4(), z.cidrv6()]);
export const BanIpRequest = z.object({
	ip: createStringType(1, 45)
		.refine((value) => IpOrCidrType.safeParse(value).success, 'Must be a valid IPv4/IPv6 address or CIDR range')
		.describe(
			'IPv4/IPv6 address or CIDR range to ban. Email addresses whose mail servers run on it are refused at sign-up and email change',
		),
	duration_hours: z
		.number()
		.int()
		.min(0)
		.max(IP_BAN_MAX_HOURS)
		.optional()
		.describe(
			'Hours until the ban expires and its entry is removed, at most 8760 (one year). Omit it or use 0 for the longest ban, one year.',
		),
});

export type BanIpRequest = z.infer<typeof BanIpRequest>;

export const BanEmailRequest = z.object({
	email: EmailBlocklistEntryType.describe(
		'Email address to ban, or a domain written as @example.com to ban every address at it and its subdomains, and every address whose mail servers are on it',
	),
});

export type BanEmailRequest = z.infer<typeof BanEmailRequest>;

export const TrustedEmailDomainType = z
	.string()
	.trim()
	.toLowerCase()
	.min(1)
	.max(253)
	.regex(/^[a-z0-9]([a-z0-9-]*[a-z0-9])?(\.[a-z0-9]([a-z0-9-]*[a-z0-9])?)*$/, 'Must be a domain without the @');

export const TrustedEmailDomainRequest = z.object({
	domain: TrustedEmailDomainType.describe(
		'Email domain whose signed-in accounts skip the captcha, written without the @. Subdomains are not included',
	),
});

export type TrustedEmailDomainRequest = z.infer<typeof TrustedEmailDomainRequest>;

export const IpBlockExemptEmailRequest = z.object({
	exempt_email: EmailType.describe(
		'Email address whose account may sign up, sign in and connect from networks on an automated network list. Staff blocks of an address or range still apply.',
	),
	duration_hours: z
		.number()
		.int()
		.min(0)
		.max(8760)
		.optional()
		.describe('Hours until the exemption expires and its entry is removed. Omit it or use 0 for no expiry.'),
});

export type IpBlockExemptEmailRequest = z.infer<typeof IpBlockExemptEmailRequest>;

export const BanPhraseRequest = z.object({
	phrase: createStringType(1, 500).describe(
		'Phrase to ban. Matching is case-insensitive and also normalizes common bypass tricks such as inserted whitespace, punctuation, invisible characters, and compatibility glyphs.',
	),
});

export type BanPhraseRequest = z.infer<typeof BanPhraseRequest>;

const BanSeverityType = z
	.number()
	.int()
	.min(0)
	.max(3)
	.optional()
	.describe(
		'Stored severity label: 0 allow, 1 warn, 2 block, 3 block and report (default 2). The label is informational and every row blocks whatever its severity.',
	);

export const BanUrlRequest = z.object({
	url: createStringType(1, 2048)
		.refine((v) => /^https?:\/\//i.test(v), 'Must be an absolute http(s) URL')
		.describe('Absolute URL to ban. Canonicalized before storage.'),
	category: createStringType(1, 64).optional().describe('Category / source slug (defaults to "manual")'),
	severity: BanSeverityType,
	source_url: createStringType(1, 2048).optional().describe('Upstream source URL if imported from a feed'),
	notes: createStringType(1, 1024).optional().describe('Internal notes for audit trail'),
});

export type BanUrlRequest = z.infer<typeof BanUrlRequest>;

export const BanUrlDomainRequest = z.object({
	domain: createStringType(1, 253).describe(
		'Domain to ban (e.g. example.com), or a pattern whose leftmost label contains * under a registrable domain (e.g. *shop*.example.com). Internationalized names are stored in ASCII form.',
	),
	match_subdomains: z
		.boolean()
		.default(true)
		.describe('If true, any subdomain rooted at this domain, or at a host the pattern matches, is also banned'),
	category: createStringType(1, 64).optional().describe('Category / source slug (defaults to "manual")'),
	severity: BanSeverityType,
	source_url: createStringType(1, 2048).optional().describe('Upstream source URL if imported from a feed'),
	notes: createStringType(1, 1024).optional().describe('Internal notes for audit trail'),
});

export type BanUrlDomainRequest = z.infer<typeof BanUrlDomainRequest>;

export const BanFileShaRequest = z.object({
	sha256_hex: createStringType(64, 64)
		.refine((v) => /^[0-9a-fA-F]{64}$/.test(v), 'Must be a 64-character hex SHA-256')
		.describe('SHA-256 in hex'),
	category: createStringType(1, 64).optional(),
	severity: BanSeverityType,
	content_type: createStringType(1, 128).optional().describe('Optional MIME type hint for observability'),
	source_url: createStringType(1, 2048).optional(),
	notes: createStringType(1, 1024).optional(),
});

export type BanFileShaRequest = z.infer<typeof BanFileShaRequest>;

const AvatarHashShortType = createStringType(8, 10).refine(
	(v) => /^(a_)?[0-9a-fA-F]{8}$/.test(v),
	'Must be an 8-character MD5 prefix (with optional "a_" prefix)',
);
export const BanAvatarHashRequest = z.object({
	hashes: z.array(AvatarHashShortType).min(1).max(1000),
	category: createStringType(1, 64).optional(),
	severity: BanSeverityType,
	source_url: createStringType(1, 2048).optional(),
	reason: createStringType(1, 1024).optional(),
	notes: createStringType(1, 1024).optional(),
});

export type BanAvatarHashRequest = z.infer<typeof BanAvatarHashRequest>;

export const CheckAvatarHashRequest = z.object({
	hashes: z.array(AvatarHashShortType).min(1).max(1000),
});

export type CheckAvatarHashRequest = z.infer<typeof CheckAvatarHashRequest>;

const ProfileSubstringScopeSchema = z.enum(['username', 'global_name', 'nickname', 'bio', 'pronouns']);

export const BanUserAvatarRequest = z.object({
	reason: createStringType(1, 1024).optional(),
	notes: createStringType(1, 1024).optional(),
});

export type BanUserAvatarRequest = z.infer<typeof BanUserAvatarRequest>;

export const BanUserAvatarResponseSchema = z.object({
	hash_short: createStringType(1, 16),
});
export const BanProfileSubstringRequest = z.object({
	scope: ProfileSubstringScopeSchema,
	substrings: z.array(createStringType(1, 500)).min(1).max(1000),
	reason: createStringType(1, 1024).optional(),
	notes: createStringType(1, 1024).optional(),
});

export type BanProfileSubstringRequest = z.infer<typeof BanProfileSubstringRequest>;

const GenerateGiftCodeDurationTypeSchema = createNamedStringLiteralUnion(
	[
		...GIFT_CODE_DURATION_TYPE_DEFINITIONS,
		['lifetime', 'lifetime', 'Lifetime premium that never ends. duration_quantity is ignored'],
	],
	'Gift code duration unit, or lifetime',
);

export const GenerateGiftCodesRequest = z.object({
	count: z.number().int().min(1).max(MAX_GIFT_CODES_PER_REQUEST).describe('Number of gift codes to generate'),
	duration_type: GenerateGiftCodeDurationTypeSchema.describe('Duration unit for the generated gift codes'),
	duration_quantity: z
		.number()
		.int()
		.min(1)
		.max(MAX_GIFT_DURATION_QUANTITY)
		.describe('Duration quantity for the selected unit. Ignored for lifetime gifts.'),
});

export type GenerateGiftCodesRequest = z.infer<typeof GenerateGiftCodesRequest>;

const SsoAllowedDomainsSchema = z.array(z.string()).max(100, ValidationErrorCodes.TOO_MANY_ALLOWED_DOMAINS);

const RegistrationAllowedEmailDomainsSchema = z
	.array(z.string())
	.max(1000, ValidationErrorCodes.TOO_MANY_ALLOWED_DOMAINS);

const SSO_BUTTON_LABEL_MAX_LENGTH = 64;

const SSO_GROUP_ROLE_MAPPINGS_MAX = 100;

const SsoGroupRoleMappingSchema = z.object({
	group: z
		.string()
		.trim()
		.min(1)
		.max(256)
		.describe(
			'A group name exactly as the provider sends it in the groups claim, such as `staff` or `/engineering/devs`',
		),
	role_id: SnowflakeStringType.describe('The role in the single community that members of the group get'),
});

const SsoGroupRoleMappingsSchema = z
	.array(SsoGroupRoleMappingSchema)
	.max(SSO_GROUP_ROLE_MAPPINGS_MAX)
	.describe(
		'Groups whose members get a role in the single community, where single sign-on adds or removes each listed role to match the groups at every sign-in',
	);

const SsoGroupsClaimSchema = z
	.string()
	.trim()
	.max(128)
	.describe("The claim that lists a member's groups, with groups used when it is empty");

const SsoSessionLifetimeModeSchema = z
	.enum(['inactivity', 'fixed', 'never'])
	.describe(
		'When single sign-on sessions end: after the set number of days without use, that many days after sign-in, or never',
	);

const SsoSessionLifetimeDaysSchema = z
	.number()
	.int()
	.min(1)
	.max(3650)
	.describe(
		'Days before a single sign-on session ends, counted as the lifetime mode says, and unused when it is never',
	);

const SsoConfigResponse = z.object({
	enabled: z.boolean(),
	enforced: z.boolean(),
	display_name: z.string().nullable(),
	button_label: z.string().nullable(),
	issuer: z.string().nullable(),
	authorization_url: z.string().nullable(),
	token_url: z.string().nullable(),
	userinfo_url: z.string().nullable(),
	jwks_url: z.string().nullable(),
	client_id: z.string().nullable(),
	client_secret_set: z.boolean(),
	scope: z.string().nullable(),
	allowed_domains: SsoAllowedDomainsSchema,
	auto_provision: z.boolean(),
	username_from_provider: z
		.boolean()
		.describe(
			"On username instances, each SSO sign-in sets the username from the provider and people can't change it in Fluxer",
		),
	redirect_uri: z.string().nullable(),
	groups_claim: SsoGroupsClaimSchema.nullable(),
	group_role_mappings: SsoGroupRoleMappingsSchema,
	session_lifetime_mode: SsoSessionLifetimeModeSchema,
	session_lifetime_days: SsoSessionLifetimeDaysSchema,
});

const InstanceRegistrationConfigResponse = z.object({
	mode: InstanceRegistrationModeSchema,
	admin_registration_urls_enabled: z.boolean(),
	pending_approval_message: z.string().nullable(),
	allowed_email_domains: RegistrationAllowedEmailDomainsSchema.describe(
		'Email domains that public sign-ups and email changes must use, where an empty list allows any domain',
	),
});

const RegistrationUrlResponse = z.object({
	id: createStringType(1, 128),
	label: z.string().nullable(),
	created_by_user_id: SnowflakeStringType,
	created_at: z.iso.datetime(),
	expires_at: z.iso.datetime().nullable(),
	max_uses: z.number().int().min(1).nullable(),
	use_count: z.number().int().min(0),
	revoked_at: z.iso.datetime().nullable(),
	approval_required: z.boolean(),
	last_used_at: z.iso.datetime().nullable(),
	last_used_by_user_id: SnowflakeStringType.nullable(),
	invite_code: z.string().max(64).nullable().describe('Invite that people who sign up through the link accept'),
});
export type RegistrationUrlResponse = z.infer<typeof RegistrationUrlResponse>;

export const PendingRegistrationResponse = z.object({
	user_id: SnowflakeStringType,
	username: z.string(),
	discriminator: z.number().int().min(0).max(9999),
	global_name: z.string().nullable(),
	email: z.string().nullable(),
	requested_at: z.iso.datetime(),
	registration_url_id: createStringType(1, 128).nullable(),
	client_ip: z.string().nullable(),
	invite_code: createStringType(0, 256).nullable(),
});
export type PendingRegistrationResponse = z.infer<typeof PendingRegistrationResponse>;

export const PendingRegistrationListResponse = z.object({
	pending_registrations: z.array(PendingRegistrationResponse),
});
export type PendingRegistrationListResponse = z.infer<typeof PendingRegistrationListResponse>;

const InstanceRegistrationResponse = InstanceRegistrationConfigResponse.extend({
	urls: z.array(RegistrationUrlResponse),
});

const AppPublicConfigResponse = z.object({
	branding: z.object({
		product_name: z.string(),
		icon_url: z.string().nullable(),
		symbol_url: z.string().nullable(),
		logo_url: z.string().nullable(),
		wordmark_url: z.string().nullable(),
		favicon_url: z.string().nullable(),
		favicon_dark_url: z.string().nullable(),
		theme_color: z.string().nullable(),
		status_page_url: z.string().nullable(),
		status_page_incident_history_url: z.string().nullable(),
		premium_product_name: z.string(),
		premium_info_url: z.string().nullable(),
		sign_in_backdrop_url: z.string().nullable(),
		premium_page_color: z.string().nullable(),
		premium_showcase_expressions_url: z.string().nullable(),
		premium_showcase_profile_url: z.string().nullable(),
		premium_showcase_stream_url: z.string().nullable(),
		premium_showcase_upload_url: z.string().nullable(),
		custom_css: z.string().nullable(),
		upload_limit_message: z.string().nullable(),
		trusted_domains: z.array(z.string()),
	}),
	setup: z.object({
		configured: z.boolean(),
	}),
	legal: z.object({
		terms_url: z.string().nullable(),
		privacy_url: z.string().nullable(),
		guidelines_url: z.string().nullable(),
	}),
	registration: z.object({
		collect_date_of_birth: z.boolean().describe('Deprecated, derived from accounts.date_of_birth not being off'),
	}),
});

function isAbsoluteHttpUrl(value: string): boolean {
	try {
		const url = new URL(value);
		return (url.protocol === 'http:' || url.protocol === 'https:') && url.hostname.length > 0;
	} catch {
		return false;
	}
}

export const UPLOAD_LIMIT_MESSAGE_MAX_LENGTH = 500;

const PENDING_APPROVAL_MESSAGE_MAX_LENGTH = 500;

export const TRUSTED_DOMAINS_MAX = 50;

const HEX_THEME_COLOR_PATTERN = /^(?:#?(?:[0-9a-fA-F]{3}|[0-9a-fA-F]{6}))?$/;

const AppPublicConfigUpdateRequest = z.object({
	branding: z
		.object({
			product_name: z
				.string()
				.trim()
				.min(1)
				.max(80)
				.optional()
				.describe('Name of your instance in the apps, on the sign-in page and in the browser tab'),
			icon_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe(
					'Square app icon for the home screen when someone adds the web app, which also fills in for an empty logo, symbol or favicon',
				),
			symbol_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe('Small square mark next to the instance name in the account switcher and the instance list'),
			logo_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe('Large image in light colours next to the sign-in form, or empty to use the app icon or symbol'),
			wordmark_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe(
					'Your name in your own lettering, which shows under the logo on the sign-in page and in the desktop app title bar',
				),
			favicon_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe('Small image in the browser tab, or empty to use the app icon'),
			favicon_dark_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe('Favicon for browsers with a dark theme, or empty to show the same favicon in both themes'),
			theme_color: z
				.string()
				.trim()
				.regex(HEX_THEME_COLOR_PATTERN)
				.nullish()
				.describe(
					"Hex colour for buttons and highlights in the apps and for the toolbar of phone browsers, or empty for Fluxer's indigo",
				),
			status_page_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe('Link to your status page, which the apps show when they cannot connect'),
			status_page_incident_history_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe('Link to the list of past incidents on your status page'),
			premium_product_name: z
				.string()
				.trim()
				.min(1)
				.max(40)
				.nullable()
				.optional()
				.describe('Name of the paid tier in the apps, which is Premium while unset'),
			premium_info_url: z
				.string()
				.trim()
				.max(2048)
				.refine(isAbsoluteHttpUrl)
				.nullish()
				.describe('Link to a page about the paid tier, which shows on the premium page'),
			sign_in_backdrop_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe('Landscape image that fills the sign-in page behind the form, or empty for the starry background'),
			premium_page_color: z
				.string()
				.trim()
				.regex(HEX_THEME_COLOR_PATTERN)
				.nullish()
				.describe('Hex colour for the premium page, or empty for its usual colours'),
			custom_css: z
				.string()
				.trim()
				.max(32_768)
				.nullish()
				.describe('CSS that the web and desktop apps add to every page, including the sign-in pages'),
			upload_limit_message: z
				.string()
				.trim()
				.max(UPLOAD_LIMIT_MESSAGE_MAX_LENGTH)
				.nullish()
				.describe('Your own text in the message people see when a file is over the upload limit'),
			trusted_domains: z
				.array(z.string().max(255))
				.max(TRUSTED_DOMAINS_MAX)
				.nullish()
				.describe('Domains whose links open without the warning about leaving the app'),
		})
		.register(schemaMetadata, {preserveNullFields: true})
		.nullish(),
	setup: z
		.object({
			configured: z.boolean().optional(),
		})
		.nullish(),
	legal: z
		.object({
			terms_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe('Link to your terms of service, which people agree to when they sign up'),
			privacy_url: z
				.string()
				.trim()
				.max(2048)
				.nullish()
				.describe('Link to your privacy policy, which people agree to when they sign up'),
			guidelines_url: z
				.string()
				.trim()
				.max(2048)
				.refine(isAbsoluteHttpUrl)
				.nullish()
				.describe('Link to your community guidelines from the app, the report form and enforcement emails'),
		})
		.register(schemaMetadata, {preserveNullFields: true})
		.nullish(),
	registration: z
		.object({
			collect_date_of_birth: z
				.boolean()
				.optional()
				.describe('Deprecated, use accounts.date_of_birth. false sets it to off'),
		})
		.nullish(),
});

const InstancePolicyResponse = z.object({
	single_community_enabled: z.boolean(),
	single_community_guild_id: z.string().nullable(),
	direct_messages_disabled: z.boolean(),
	direct_messages_locked: z.boolean(),
	friends_disabled: z.boolean().describe('Whether friend requests are disabled instance-wide'),
	personal_notes_enabled: z.boolean().describe('Whether people can use personal notes'),
	guild_create_access: z.boolean(),
	premium_mode: z.enum(['mirror', 'everyone']),
	services: z.object({
		gif_enabled: z.boolean().nullable(),
		youtube_enabled: z.boolean().nullable(),
		bluesky_enabled: z.boolean().nullable(),
	}),
	services_resolved: z.object({
		gif_enabled: z.boolean(),
		youtube_enabled: z.boolean(),
		bluesky_enabled: z.boolean(),
	}),
	services_available: z.object({
		gif: z.boolean(),
		youtube: z.boolean(),
		bluesky: z.boolean(),
	}),
});

const EmailProviderSchema = z.enum(['smtp', 'none']).describe('Deprecated, use delivery');

const SmtpTlsModeSchema = createNamedStringLiteralUnion(
	[
		[SmtpTlsModes.IMPLICIT, 'IMPLICIT', 'TLS from the first byte, usually on port 465'],
		[SmtpTlsModes.STARTTLS, 'STARTTLS', 'Plain connection that must upgrade with STARTTLS, usually on port 587'],
		[SmtpTlsModes.OPPORTUNISTIC, 'OPPORTUNISTIC', 'Plain connection upgraded with STARTTLS when the server offers it'],
		[SmtpTlsModes.NONE, 'NONE', 'No TLS, even when the server offers STARTTLS'],
	],
	'How the SMTP connection is encrypted',
);

const AttachmentDecayEffectiveResponse = z.object({
	enabled: z.boolean(),
	min_size_mb: z.number().positive(),
	max_size_mb: z.number().positive(),
	max_eligible_size_mb: z.number().positive(),
	min_lifetime_days: z.number().int().positive(),
	max_lifetime_days: z.number().int().positive(),
	curve: z.number().min(0).max(1),
	renew_threshold_days: z.number().int().positive(),
	renew_window_days: z.number().int().positive(),
});

const InstanceMediaResponse = z.object({
	attachment_decay: z.object({
		enabled: z.boolean().nullable(),
		min_size_mb: z.number().positive().nullable(),
		max_size_mb: z.number().positive().nullable(),
		max_eligible_size_mb: z.number().positive().nullable(),
		min_lifetime_days: z.number().int().positive().nullable(),
		max_lifetime_days: z.number().int().positive().nullable(),
		curve: z.number().min(0).max(1).nullable(),
		renew_threshold_days: z.number().int().positive().nullable(),
		renew_window_days: z.number().int().positive().nullable(),
		effective: AttachmentDecayEffectiveResponse,
	}),
	proxy_attachments_through_api: z.boolean(),
});

const ConnectionProviderKindSchema = createNamedStringLiteralUnion(
	[
		['oidc', 'OIDC', 'OpenID Connect provider found through its issuer'],
		['oauth2', 'OAUTH2', 'OAuth 2.0 provider with a JSON user endpoint'],
	] as const,
	'How Fluxer signs in to a connection provider',
);

const ConnectionProviderPathType = z
	.string()
	.trim()
	.regex(/^[A-Za-z0-9_-]+(?:\.[A-Za-z0-9_-]+){0,7}$/)
	.describe('Dot path into the JSON user object, for example data.0.login');

const ConnectionProviderUrlType = z.string().trim().max(2048);

const ConnectionProviderBaseFields = {
	id: ConnectionProviderIdType,
	name: z.string().trim().min(1).max(32).describe('Name shown to people'),
	enabled: z.boolean(),
	kind: ConnectionProviderKindSchema,
	client_id: z.string().trim().min(1).max(256),
	scope: z.string().trim().min(1).max(512).describe('Space-separated scopes. OpenID Connect providers need openid'),
};

export const ConnectionProviderConfigResponse = z.object({
	...ConnectionProviderBaseFields,
	issuer: z.string().nullable().describe('Issuer URL, required for oidc'),
	authorization_url: z.string().nullable(),
	token_url: z.string().nullable(),
	userinfo_url: z.string().nullable(),
	name_claim: z.string().nullable().describe('oidc claim with the account name, preferred_username when null'),
	id_path: z.string().nullable().describe('oauth2 path to the account id in the user object'),
	name_path: z.string().nullable().describe('oauth2 path to the account name in the user object'),
	profile_url_template: z
		.string()
		.nullable()
		.describe('HTTPS link to the account with {id} and {name} placeholders after the host'),
	icon_url: z.string().nullable(),
	client_secret_set: z.boolean(),
	callback_url: z.string().describe('Redirect URL to register at the provider'),
});

export type ConnectionProviderConfigResponse = z.infer<typeof ConnectionProviderConfigResponse>;

export const ConnectionProviderUpdate = z.object({
	...ConnectionProviderBaseFields,
	issuer: ConnectionProviderUrlType.nullish(),
	authorization_url: ConnectionProviderUrlType.nullish(),
	token_url: ConnectionProviderUrlType.nullish(),
	userinfo_url: ConnectionProviderUrlType.nullish(),
	name_claim: ConnectionProviderPathType.nullish(),
	id_path: ConnectionProviderPathType.nullish(),
	name_path: ConnectionProviderPathType.nullish(),
	profile_url_template: ConnectionProviderUrlType.nullish(),
	icon_url: ConnectionProviderUrlType.nullish(),
	client_secret: z
		.string()
		.min(1)
		.max(512)
		.optional()
		.describe('Leave out to keep the saved secret of the provider with the same id'),
});

export type ConnectionProviderUpdate = z.infer<typeof ConnectionProviderUpdate>;

const InstanceIntegrationsResponse = z.object({
	gif: z.object({
		klipy_api_key_set: z.boolean(),
		effective_available: z.boolean(),
	}),
	youtube: z.object({
		api_key_set: z.boolean(),
		effective_available: z.boolean(),
	}),
	email: z.object({
		delivery: EmailDeliveryModeSchema.nullable().describe('Saved delivery mode, or null to use the environment'),
		effective_delivery: EmailDeliveryModeSchema,
		delivery_state: EmailDeliveryStateSchema,
		enabled: z.boolean().nullable().describe('Deprecated, use delivery'),
		effective_enabled: z.boolean().describe('Whether the instance sends email, same as delivery_state being on'),
		provider: EmailProviderSchema.nullable(),
		effective_provider: EmailProviderSchema,
		from_email: z.string().nullable(),
		from_name: z.string().nullable(),
		smtp: z.object({
			host: z.string().nullable(),
			port: z.number().int().min(1).max(65535).nullable(),
			username: z.string().nullable(),
			password_set: z.boolean(),
			tls_mode: SmtpTlsModeSchema.nullable().describe('Saved TLS mode, or null to pick one from the port'),
			effective_tls_mode: SmtpTlsModeSchema.nullable(),
		}),
		disable_new_ip_authorization: z.boolean(),
		effective_disable_new_ip_authorization: z.boolean(),
	}),
	bluesky: z.object({
		enabled: z.boolean().nullable(),
		effective_enabled: z.boolean(),
		client_name: z.string().nullable(),
		client_uri: z.string().nullable(),
		logo_uri: z.string().nullable(),
		tos_uri: z.string().nullable(),
		policy_uri: z.string().nullable(),
		key_count: z.number().int().min(0),
	}),
	connection_providers: z
		.array(ConnectionProviderConfigResponse)
		.describe('Profile connection providers. Always empty outside self-hosted instances'),
});

const TagStyleMigrationResponse = z.object({
	job_id: SnowflakeStringType.nullable().describe(
		'The job that moves accounts to the new tag style, or null before it is queued',
	),
	to: TagStyleSchema.describe('The tag style accounts are moving to'),
	started_at: z.string().describe('When the change started'),
});

const InstanceAccountIdentityConfigResponse = z.object({
	mode: AccountIdentityModeSchema.describe('Sign-in method in effect on this instance'),
	locked: z.boolean().describe('Whether the sign-in method can no longer change'),
	tag_style: TagStyleSchema.describe('How usernames are tagged'),
	lock_reason: AccountIdentityLockReasonSchema.nullable().describe(
		'Why the sign-in method can no longer change, or null while it still can',
	),
	tag_style_migration: TagStyleMigrationResponse.nullable().describe(
		'The tag style change that has not finished, or null when there is none',
	),
});

export const TagStyleChangeRequest = z.object({
	tag_style: TagStyleSchema.describe('The tag style to move every account to'),
	dry_run: z.boolean().describe('Whether to only count and sample the accounts that would change'),
	preview_job_id: SnowflakeStringType.optional().describe(
		'A finished preview for the same tag style, used as the progress total of the change',
	),
});

export const TagStyleChangeResponse = z.object({
	job_id: SnowflakeStringType.describe('The job that previews or applies the change'),
});

export const InstanceConfigResponse = z.object({
	sso: SsoConfigResponse,
	gateway_rollout: GatewayRolloutConfigResponse,
	push_relay: PushRelayConfigResponse,
	domain_migration: DomainMigrationConfigResponse,
	voice_p2p: VoiceP2pConfigResponse,
	fluxer_voice: FluxerVoiceConfigResponse,
	captcha: CaptchaConfigResponse,
	auth: AuthConfigSchema.extend({
		instant_account_availability: InstantAccountAvailabilitySchema.describe(
			'Whether accounts can be created from just a display name through public sign-up right now, and why not',
		),
	}),
	accounts: AccountsConfigSchema,
	guild_visits: GuildVisitsConfigResponse,
	self_assignable_roles: SelfAssignableRolesConfigResponse,
	stage_channels: StageChannelsConfigResponse,
	public_stats: PublicStatsConfigResponse,
	experiment_delivery: ExperimentDeliveryConfigResponse,
	registration: InstanceRegistrationResponse,
	self_hosted: z.boolean(),
	account_identity: InstanceAccountIdentityConfigResponse,
	app_public: AppPublicConfigResponse,
	policy: InstancePolicyResponse,
	integrations: InstanceIntegrationsResponse,
	media: InstanceMediaResponse,
	billing: InstanceBillingResponse,
	distribution_pricing: DistributionPricingConfigResponse,
	notice: InstanceNoticeSchema.nullable().describe('Notice shown to everyone on the instance, or null'),
	warnings: z
		.array(z.string())
		.describe('Problems the save found that did not stop it. Always empty outside a save response'),
});

export type InstanceConfigResponse = z.infer<typeof InstanceConfigResponse>;

const InstancePolicyUpdateSchema = z.object({
	single_community_enabled: z
		.boolean()
		.optional()
		.describe('Whether everyone who signs up joins one community that you own, with nobody able to create others'),
	single_community_name: z
		.string()
		.trim()
		.min(1)
		.max(100)
		.optional()
		.describe(
			'Name of the community created when this change turns on single_community_enabled, or the product name when left out',
		),
	single_community_guild_id: SnowflakeStringType.optional().describe(
		'ID of an existing community to use as the single community, which turns the mode on or moves it there',
	),
	single_community_add_members: z
		.boolean()
		.optional()
		.describe('Also add every existing account to the single community in the background'),
	direct_messages_disabled: z
		.boolean()
		.optional()
		.describe('Whether direct messages are off and people can only talk in communities'),
	direct_messages_locked: z
		.literal(false)
		.optional()
		.describe('Set to false to let direct messages be turned off again after they were locked on'),
	friends_disabled: z
		.boolean()
		.optional()
		.describe(
			'Whether friend requests are off instance-wide, which follows direct_messages_disabled when that changes and this is left out',
		),
	personal_notes_enabled: z
		.boolean()
		.optional()
		.describe('Whether people can use personal notes, which are off by default on self-hosted instances'),
	premium_mode: z
		.enum(['mirror', 'everyone'])
		.optional()
		.describe(
			'Whether every account has the paid tier (everyone) or only accounts with a subscription have it (mirror)',
		),
	guild_create_access: z
		.boolean()
		.optional()
		.describe(
			'Whether everyone can create communities, or only admins and accounts with the feature_guild_create limit',
		),
	services: z
		.object({
			gif_enabled: z
				.boolean()
				.nullish()
				.describe('Whether the GIF picker is on, where leaving it unset turns it on while a KLIPY API key is set'),
			youtube_enabled: z
				.boolean()
				.nullish()
				.describe(
					'Whether YouTube features are on, where leaving it unset turns them on while a YouTube API key is set',
				),
			bluesky_enabled: z
				.boolean()
				.nullish()
				.describe(
					'Whether people can connect a Bluesky account, where leaving it unset follows integrations.bluesky.enabled',
				),
		})
		.nullish(),
});

export const InstanceConfigUpdateRequest = z.object({
	gateway_rollout: GatewayRolloutConfigUpdateRequest.nullish(),
	push_relay: PushRelayConfigUpdateRequest.nullish(),
	domain_migration: DomainMigrationConfigUpdateRequest.nullish(),
	voice_p2p: VoiceP2pConfigUpdateRequest.nullish(),
	fluxer_voice: FluxerVoiceConfigUpdateRequest.nullish(),
	captcha: CaptchaConfigUpdateRequest.nullish(),
	auth: AuthConfigUpdateRequest.nullish(),
	accounts: AccountsConfigUpdateRequest.nullish(),
	guild_visits: GuildVisitsConfigUpdateRequest.nullish(),
	self_assignable_roles: SelfAssignableRolesConfigUpdateRequest.nullish(),
	stage_channels: StageChannelsConfigUpdateRequest.nullish(),
	public_stats: PublicStatsConfigUpdateRequest.nullish(),
	experiment_delivery: ExperimentDeliveryConfigUpdateRequest.nullish(),
	registration: z
		.object({
			mode: InstanceRegistrationModeSchema.optional().describe(
				'How people sign up, open for anyone, approval where an admin approves each new account, or closed where only registration links create accounts',
			),
			admin_registration_urls_enabled: z
				.boolean()
				.optional()
				.describe('Whether registration links that admins made still create accounts'),
			pending_approval_message: z
				.string()
				.trim()
				.max(PENDING_APPROVAL_MESSAGE_MAX_LENGTH)
				.nullish()
				.describe(
					`Plain text on one line, up to ${PENDING_APPROVAL_MESSAGE_MAX_LENGTH} characters, that people see when their new account waits for an admin to approve it, or empty for the default text`,
				),
			allowed_email_domains: RegistrationAllowedEmailDomainsSchema.optional(),
		})
		.register(schemaMetadata, {preserveNullFields: true})
		.nullish(),
	sso: z
		.object({
			enabled: z.boolean().optional().describe('Whether people can sign in with your single sign-on provider'),
			enforced: z
				.boolean()
				.optional()
				.describe('Whether single sign-on is the only way to sign in, with password sign-in turned off'),
			display_name: z
				.string()
				.nullish()
				.describe('Provider name for the sign-in button, which then says "Continue with" and this name'),
			button_label: z
				.string()
				.trim()
				.max(SSO_BUTTON_LABEL_MAX_LENGTH)
				.nullish()
				.describe(
					`Text on the sign-in button, up to ${SSO_BUTTON_LABEL_MAX_LENGTH} characters on one line, or empty for the default label`,
				),
			issuer: z
				.string()
				.nullish()
				.describe('OpenID Connect issuer URL of your provider, used to look up any endpoint left empty'),
			authorization_url: z
				.string()
				.nullish()
				.describe('Provider page where people sign in, or empty to look it up from the issuer'),
			token_url: z
				.string()
				.nullish()
				.describe('Provider endpoint that Fluxer gets tokens from, or empty to look it up from the issuer'),
			userinfo_url: z
				.string()
				.nullish()
				.describe('Provider endpoint that Fluxer gets account details from, or empty to look it up from the issuer'),
			jwks_url: z
				.string()
				.nullish()
				.describe('Provider endpoint with the keys that sign its tokens, or empty to look it up from the issuer'),
			client_id: z.string().nullish().describe('Client ID that your provider gave Fluxer'),
			client_secret: z.string().nullish().describe('Client secret that your provider gave Fluxer'),
			scope: z
				.string()
				.nullish()
				.describe('Space-separated scopes that Fluxer asks the provider for, or empty for openid email profile'),
			allowed_domains: SsoAllowedDomainsSchema.optional().describe(
				'Email domains whose accounts can sign in with single sign-on, or empty for any domain',
			),
			auto_provision: z
				.boolean()
				.optional()
				.describe('Whether the first single sign-on sign-in makes an account for someone who has none'),
			username_from_provider: z
				.boolean()
				.optional()
				.describe(
					"On username instances, each SSO sign-in sets the username from the provider and people can't change it in Fluxer",
				),
			groups_claim: SsoGroupsClaimSchema.nullish(),
			group_role_mappings: SsoGroupRoleMappingsSchema.optional(),
			session_lifetime_mode: SsoSessionLifetimeModeSchema.optional(),
			session_lifetime_days: SsoSessionLifetimeDaysSchema.optional(),
			migrate_identities: z
				.boolean()
				.optional()
				.describe(
					'Only for a save that changes the issuer while accounts are linked to the old one. True moves those links to the new issuer, false leaves them on the old one. Applies to this save only and is never stored',
				),
		})
		.nullish(),
	app_public: AppPublicConfigUpdateRequest.nullish(),
	integrations: z
		.object({
			gif: z
				.object({
					klipy_api_key: z
						.string()
						.trim()
						.max(4096)
						.nullish()
						.describe('KLIPY API key for the GIF picker and GIF link previews'),
				})
				.nullish(),
			youtube: z
				.object({
					api_key: z
						.string()
						.trim()
						.max(4096)
						.nullish()
						.describe('YouTube Data API key that link previews use for details of YouTube videos'),
				})
				.nullish(),
			email: z
				.object({
					delivery: EmailDeliveryModeSchema.nullish().describe(
						'How the instance sends email, or null to use the environment',
					),
					enabled: z.boolean().nullish().describe('Deprecated, use delivery'),
					provider: EmailProviderSchema.nullish(),
					from_email: z
						.string()
						.trim()
						.max(320)
						.nullish()
						.describe('Address that email from your instance is sent from'),
					from_name: z
						.string()
						.trim()
						.max(120)
						.nullish()
						.describe('Sender name on email from your instance, or empty for the product name'),
					smtp: z
						.object({
							host: z
								.string()
								.trim()
								.max(255)
								.nullish()
								.describe("Host of the SMTP server that sends your instance's email"),
							port: z
								.number()
								.int()
								.min(1)
								.max(65535)
								.nullish()
								.describe('Port of the SMTP server, usually 587 or 465'),
							username: z.string().trim().max(320).nullish().describe('User name for signing in to the SMTP server'),
							password: z.string().trim().max(4096).nullish().describe('Password for signing in to the SMTP server'),
							tls_mode: SmtpTlsModeSchema.nullish(),
							secure: z.boolean().nullish().describe('Deprecated, use tls_mode'),
						})
						.register(schemaMetadata, {preserveNullFields: true})
						.nullish(),
					disable_new_ip_authorization: z
						.boolean()
						.nullish()
						.describe('Whether people can sign in from a new IP address without confirming it from an email first'),
				})
				.nullish(),
			bluesky: z
				.object({
					enabled: z
						.boolean()
						.nullish()
						.describe('Whether people can connect a Bluesky account to their profile, which also needs a signing key'),
					client_name: z
						.string()
						.trim()
						.max(120)
						.nullish()
						.describe('Name that Bluesky shows people when they connect their account'),
					client_uri: z
						.string()
						.trim()
						.max(2048)
						.nullish()
						.describe('Home page link that Bluesky shows people when they connect their account'),
					logo_uri: z
						.string()
						.trim()
						.max(2048)
						.nullish()
						.describe('Logo that Bluesky shows people when they connect their account'),
					tos_uri: z
						.string()
						.trim()
						.max(2048)
						.nullish()
						.describe('Link to your terms that Bluesky shows people when they connect their account'),
					policy_uri: z
						.string()
						.trim()
						.max(2048)
						.nullish()
						.describe('Link to your privacy policy that Bluesky shows people when they connect their account'),
					keys: z
						.array(
							z.object({
								kid: z.string().trim().min(1).max(255),
								private_key: z.string().trim().max(10000).nullish(),
							}),
						)
						.max(8)
						.optional()
						.describe('Private keys, each with a key ID, that Fluxer signs its Bluesky sign-in requests with'),
				})
				.register(schemaMetadata, {preserveNullFields: true})
				.nullish(),
			connection_providers: z
				.array(ConnectionProviderUpdate)
				.max(MAX_CONNECTION_PROVIDERS)
				.optional()
				.describe(
					'Services people can connect to their profile on a self-hosted instance, where a save replaces the whole list',
				),
		})
		.nullish(),
	media: z
		.object({
			attachment_decay: z
				.object({
					enabled: z
						.boolean()
						.nullish()
						.describe('Whether files in messages are deleted after a while, with smaller files kept longer'),
					min_size_mb: z
						.number()
						.positive()
						.nullish()
						.describe('Size in MB up to which a file is kept for max_lifetime_days'),
					max_size_mb: z
						.number()
						.positive()
						.nullish()
						.describe('Size in MB from which a file is kept for only min_lifetime_days'),
					max_eligible_size_mb: z
						.number()
						.positive()
						.nullish()
						.describe('Size in MB above which a file is never deleted'),
					min_lifetime_days: z.number().int().positive().nullish().describe('Days that the largest files are kept'),
					max_lifetime_days: z.number().int().positive().nullish().describe('Days that the smallest files are kept'),
					curve: z
						.number()
						.min(0)
						.max(1)
						.nullish()
						.describe(
							'How the time a file is kept falls between the two sizes, from 0 for an even fall to 1 for a steep fall just above min_size_mb',
						),
					renew_threshold_days: z
						.number()
						.int()
						.positive()
						.nullish()
						.describe(
							"Days before a file's deletion within which loading its message keeps the file for renew_window_days from then",
						),
					renew_window_days: z
						.number()
						.int()
						.positive()
						.nullish()
						.describe(
							'Days a file is kept from the moment its message is loaded, when that is within renew_threshold_days of its deletion',
						),
				})
				.register(schemaMetadata, {preserveNullFields: true})
				.nullish(),
			proxy_attachments_through_api: z
				.boolean()
				.optional()
				.describe(
					'Whether attachment links point at the API, which checks that the viewer can read the message before it hands over the file',
				),
		})
		.nullish(),
	policy: InstancePolicyUpdateSchema.nullish(),
	billing: InstanceBillingUpdateRequest.nullish(),
	distribution_pricing: DistributionPricingUpdateRequest.nullish().describe(
		"Higher Stripe prices for app builds from a store such as an iOS app marketplace, to pay the store's share",
	),
	notice: z
		.object({
			message: z
				.string()
				.trim()
				.max(1000)
				.nullable()
				.describe('Notice text. Empty or null removes the notice and ignores the other fields'),
			url: z
				.url({protocol: /^https?$/})
				.max(2048)
				.nullish()
				.describe('Optional http or https link'),
			starts_at: z.iso.datetime().nullish().describe('When clients start showing the notice'),
			ends_at: z.iso.datetime().nullish().describe('When clients stop showing the notice'),
		})
		.refine(
			(notice) => !notice.starts_at || !notice.ends_at || Date.parse(notice.ends_at) > Date.parse(notice.starts_at),
			{
				path: ['ends_at'],
				message: 'The end time must be after the start time',
			},
		)
		.register(schemaMetadata, {preserveNullFields: true})
		.nullish()
		.describe('Notice shown to everyone on the instance, such as planned maintenance'),
});

export type InstanceConfigUpdateRequest = z.infer<typeof InstanceConfigUpdateRequest>;

export const BrandingAssetUploadRequest = z.object({
	kind: z.enum([
		'icon',
		'symbol',
		'logo',
		'wordmark',
		'favicon',
		'favicon_dark',
		'sign_in_backdrop',
		'premium_showcase_expressions',
		'premium_showcase_profile',
		'premium_showcase_stream',
		'premium_showcase_upload',
	]),
	image: withBase64Binary(z.string().max(16_000_000)).nullish(),
});

export type BrandingAssetUploadRequest = z.infer<typeof BrandingAssetUploadRequest>;

export const InstanceEmailSmtpTestRequest = z.object({
	host: z.string().trim().min(1).max(255).nullish(),
	port: z.number().int().min(1).max(65535).nullish(),
	username: z.string().trim().min(1).max(320).nullish(),
	password: z.string().trim().min(1).max(4096).nullish(),
	tls_mode: SmtpTlsModeSchema.nullish(),
	from_email: EmailType.nullish().describe('The from address for the test message, in place of the saved one'),
	from_name: z
		.string()
		.trim()
		.min(1)
		.max(120)
		.nullish()
		.describe('The from name for the test message, in place of the saved one'),
	send_to: EmailType.nullish().describe(
		'When set, the test also sends a short message to this address and reports what the server answered',
	),
});

export type InstanceEmailSmtpTestRequest = z.infer<typeof InstanceEmailSmtpTestRequest>;

export const InstanceEmailSmtpTestResponse = z.object({
	ok: z.boolean(),
	error: z.string().nullable(),
	server_response: z
		.string()
		.nullable()
		.optional()
		.describe('What the server answered when it accepted the test message, present only when send_to was set'),
});

export type InstanceEmailSmtpTestResponse = z.infer<typeof InstanceEmailSmtpTestResponse>;

export const CreateRegistrationUrlRequest = z.object({
	label: z.string().trim().min(1).max(120).nullish(),
	expires_at: z.iso.datetime().nullish(),
	max_uses: z.number().int().min(1).max(1000000).nullish(),
	approval_required: z.boolean().default(false),
	invite_code: z
		.string()
		.trim()
		.min(1)
		.max(64)
		.regex(/^[A-Za-z0-9-]+$/)
		.nullish()
		.describe('Code of an invite that people who sign up through the link accept once their account exists'),
});

export type CreateRegistrationUrlRequest = z.infer<typeof CreateRegistrationUrlRequest>;

export const CreateRegistrationUrlResponse = z.object({
	registration_url: RegistrationUrlResponse,
	code: createStringType(1, 128),
	url: z.string(),
});

export type CreateRegistrationUrlResponse = z.infer<typeof CreateRegistrationUrlResponse>;

export const UpdateRegistrationUrlRequest = z.object({
	label: z.string().trim().max(120).nullable().describe('New label, or null or empty to clear it'),
});

export type UpdateRegistrationUrlRequest = z.infer<typeof UpdateRegistrationUrlRequest>;

export const AdminSignedDownloadParam = z.object({
	filename: createStringType(1, 512).describe('File name to save the download as'),
});

export type AdminSignedDownloadParam = z.infer<typeof AdminSignedDownloadParam>;

export const AdminSignedDownloadResponse = z.file().describe('The archive or report evidence file');

export const RegistrationUrlIdParam = z.object({
	registration_url_id: createStringType(1, 128).describe('The ID of the registration URL'),
});

export type RegistrationUrlIdParam = z.infer<typeof RegistrationUrlIdParam>;

const PendingRegistrationStatusSchema = createNamedStringLiteralUnion(
	[
		['approved', 'approved', 'The account may log in'],
		['rejected', 'rejected', 'The account is blocked from logging in'],
	],
	'Pending registration decision',
);

export const PendingRegistrationActionRequest = z.object({
	status: PendingRegistrationStatusSchema,
});

export type PendingRegistrationActionRequest = z.infer<typeof PendingRegistrationActionRequest>;

const LimitKeySchema = z.enum(LIMIT_KEYS);
const LimitFilterSchema = z.object({
	traits: z.array(z.string()).optional().describe('Trait filters that must match for the rule to apply'),
	guildFeatures: z.array(z.string()).optional().describe('Guild feature flags required for the rule to apply'),
});
const LimitRuleSchema = z.object({
	id: z.string().min(1).describe('Unique rule identifier'),
	filters: LimitFilterSchema.optional().describe('Optional filters that scope the rule'),
	limits: z
		.record(z.string(), NonNegativeSafeIntegerType)
		.superRefine((limits, ctx) => {
			for (const key of Object.keys(limits)) {
				if (!(LIMIT_KEYS as ReadonlyArray<string>).includes(key)) {
					ctx.addIssue({code: 'custom', message: ValidationErrorCodes.INVALID_FORMAT, path: [key]});
				}
			}
			for (const key of LIMIT_KEYS) {
				const value = limits[key];
				const {min = 0, max} = LIMIT_KEY_METADATA[key];
				if (value !== undefined && max !== undefined && (value < min || value > max)) {
					ctx.addIssue({
						code: 'custom',
						message: ValidationErrorCodes.VALUE_MUST_BE_INTEGER_IN_RANGE,
						params: {minValue: min, maxValue: max},
						path: [key],
					});
				}
			}
		})
		.describe('Per-limit key values'),
});
const LimitConfigSchema = z.object({
	traitDefinitions: z.array(z.string()).optional().describe('Trait definitions used by rules'),
	rules: z.array(LimitRuleSchema).describe('Limit rules'),
});
export const LimitConfigUpdateRequest = z.object({
	limit_config: LimitConfigSchema.describe('New limit configuration snapshot'),
});

export type LimitConfigUpdateRequest = z.infer<typeof LimitConfigUpdateRequest>;

export const SendSystemDmRequest = z
	.object({
		content: z.string().min(1).max(4000).describe('Message content to send to each recipient'),
		user_ids: z
			.array(SnowflakeType)
			.min(1)
			.max(10000)
			.optional()
			.describe('Recipient user IDs. Each receives the same content as a system DM.'),
		all_users: z
			.boolean()
			.optional()
			.describe('Send to every user account, skipping bots, system accounts, and deleted or disabled accounts'),
	})
	.refine((value) => (value.all_users === true) !== (value.user_ids !== undefined), {
		error: 'Provide either user_ids or all_users, not both',
		path: ['user_ids'],
	});

export type SendSystemDmRequest = z.infer<typeof SendSystemDmRequest>;

export const SendSystemDmResponse = z.object({
	recipient_count: Int32Type.nullable().describe(
		'Number of recipients the worker job was queued to deliver to, or null when sending to all users',
	),
});

export type SendSystemDmResponse = z.infer<typeof SendSystemDmResponse>;

export const CreateAdminApiKeyRequest = z.object({
	name: z
		.string()
		.min(1)
		.max(100)
		.refine((value) => value.trim().length > 0, 'Name cannot be empty')
		.describe('Display name for the API key'),
	expires_in_days: z.number().int().min(1).max(365).optional().describe('Number of days until the key expires'),
	service: z
		.boolean()
		.optional()
		.describe(
			'Create a service key that never expires. It authenticates only once its ID is in the service key IDs of the instance',
		),
	acls: z.array(AdminAclType).max(ADMIN_ACL_COUNT).describe('List of access control permissions for the key'),
});

export type CreateAdminApiKeyRequest = z.infer<typeof CreateAdminApiKeyRequest>;

export const CreateAdminApiKeyResponse = z.object({
	key_id: z.string().describe('Unique identifier for the API key'),
	key: z.string().describe('The generated API key secret (only shown once)'),
	name: z.string().describe('Display name for the API key'),
	created_at: z.string().describe('ISO 8601 timestamp when the key was created'),
	expires_at: z.string().nullable().describe('ISO 8601 timestamp when the key expires, or null if no expiration'),
	acls: z.array(z.string()).max(ADMIN_ACL_COUNT).describe('List of access control permissions for the key'),
});

export type CreateAdminApiKeyResponse = z.infer<typeof CreateAdminApiKeyResponse>;

export const ListAdminApiKeyResponse = CreateAdminApiKeyResponse.omit({key: true}).extend({
	last_used_at: z.string().nullable().describe('ISO 8601 timestamp when the key was last used, or null if never used'),
	created_by_user_id: SnowflakeStringType.describe('User ID of the admin who created this key'),
});

export type ListAdminApiKeyResponse = z.infer<typeof ListAdminApiKeyResponse>;

export const UpdateAdminApiKeyRequest = z.object({
	name: CreateAdminApiKeyRequest.shape.name.optional().describe('New display name for the API key'),
	acls: CreateAdminApiKeyRequest.shape.acls
		.optional()
		.describe('Replacement list of access control permissions for the key'),
});

export type UpdateAdminApiKeyRequest = z.infer<typeof UpdateAdminApiKeyRequest>;

export const SearchGuildsResponse = z.object({
	guilds: z.array(GuildAdminResponse),
	total: z.number(),
});

export type SearchGuildsResponse = z.infer<typeof SearchGuildsResponse>;

export const SearchUsersResponse = z.object({
	users: z.array(UserAdminResponseSchema),
	total: z.number(),
});

export type SearchUsersResponse = z.infer<typeof SearchUsersResponse>;

export const RefreshSearchIndexResponse = z.object({
	success: z.literal(true),
	job_id: z.string(),
});

export type RefreshSearchIndexResponse = z.infer<typeof RefreshSearchIndexResponse>;

const IndexRefreshStatusEnum = createNamedStringLiteralUnion(
	[
		['in_progress', 'in_progress', 'Index refresh is currently in progress'],
		['completed', 'completed', 'Index refresh completed successfully'],
		['failed', 'failed', 'Index refresh failed'],
	],
	'Current status of the index refresh job',
);
export const IndexRefreshStatusResponse = z.union([
	z.object({
		status: z.literal('not_found').describe('Job was not found'),
	}),
	z.object({
		status: IndexRefreshStatusEnum,
		index_type: z.string().describe('Type of index being refreshed'),
		phase: z.string().optional().describe('The index an `all` rebuild is working on, or queued before it starts'),
		total: z.number().optional().describe('Total number of items to index'),
		indexed: z.number().optional().describe('Number of items indexed so far'),
		started_at: z.string().optional().describe('ISO 8601 timestamp when the job started'),
		completed_at: z.string().optional().describe('ISO 8601 timestamp when the job completed'),
		failed_at: z.string().optional().describe('ISO 8601 timestamp when the job failed'),
		error: z.string().optional().describe('Error message if the job failed'),
	}),
]);

export type IndexRefreshStatusResponse = z.infer<typeof IndexRefreshStatusResponse>;

export const ListArchivesResponseSchema = z.object({
	archives: z.array(AdminArchiveResponseSchema),
});
export const GetArchiveResponseSchema = z.object({
	archive: AdminArchiveResponseSchema.nullable(),
});
export const DownloadUrlResponseSchema = z.object({
	downloadUrl: createStringType(1, 2048),
	expiresAt: z.string(),
});
const GuildAssetTypeEnum = createNamedStringLiteralUnion(
	[
		['emoji', 'emoji', 'Custom emoji asset'],
		['sticker', 'sticker', 'Custom sticker asset'],
		['unknown', 'unknown', 'Unknown asset type'],
	],
	'Type of guild asset',
);
export const PurgeGuildAssetResultSchema = z.object({
	id: SnowflakeStringType.describe('Unique identifier of the asset'),
	asset_type: GuildAssetTypeEnum,
	found_in_db: z.boolean().describe('Whether the asset was found in the database'),
	guild_id: SnowflakeStringType.nullable().describe('ID of the guild the asset belongs to'),
	guild_nsfw_level: NSFWLevelSchema.nullable().describe('NSFW level of the guild the asset belongs to'),
});

export type PurgeGuildAssetResult = z.infer<typeof PurgeGuildAssetResultSchema>;

export const PurgeGuildAssetErrorSchema = z.object({
	id: SnowflakeStringType,
	error: createStringType(1, 4000),
});

export type PurgeGuildAssetError = z.infer<typeof PurgeGuildAssetErrorSchema>;

export const PurgeGuildAssetsResponseSchema = z.object({
	processed: z.array(PurgeGuildAssetResultSchema),
	errors: z.array(PurgeGuildAssetErrorSchema),
});

export type PurgeGuildAssetsResponse = z.infer<typeof PurgeGuildAssetsResponseSchema>;

const AdminAuditLogUserSummarySchema = z.object({
	id: SnowflakeStringType,
	username: z.string(),
	discriminator: z.string(),
	global_name: z.string().nullable(),
});
export type AdminAuditLogUserSummary = z.infer<typeof AdminAuditLogUserSummarySchema>;
const AdminAuditLogGuildSummarySchema = z.object({
	id: SnowflakeStringType,
	name: z.string(),
});
export type AdminAuditLogGuildSummary = z.infer<typeof AdminAuditLogGuildSummarySchema>;
const AdminAuditLogChannelSummarySchema = z.object({
	id: SnowflakeStringType,
	name: z.string().nullable(),
	type: ChannelTypeSchema,
	guild_id: SnowflakeStringType.nullable(),
});
export type AdminAuditLogChannelSummary = z.infer<typeof AdminAuditLogChannelSummarySchema>;
export const AdminAuditLogResponseSchema = z.object({
	log_id: SnowflakeStringType,
	admin_user_id: SnowflakeStringType,
	admin_user: AdminAuditLogUserSummarySchema.nullable(),
	target_type: createStringType(1, 256),
	target_id: z.string().describe('The ID of the affected entity (user, channel, role, invite code, etc.)'),
	target_user: AdminAuditLogUserSummarySchema.nullable(),
	target_guild: AdminAuditLogGuildSummarySchema.nullable(),
	target_channel: AdminAuditLogChannelSummarySchema.nullable(),
	related_users: z.record(SnowflakeStringType, AdminAuditLogUserSummarySchema),
	related_guilds: z.record(SnowflakeStringType, AdminAuditLogGuildSummarySchema),
	related_channels: z.record(SnowflakeStringType, AdminAuditLogChannelSummarySchema),
	action: createStringType(1, 256),
	access: AdminAuditAccessEnum,
	audit_log_reason: createStringType(1, 4000).nullable(),
	metadata: z.record(createStringType(1, 256), createStringType(0, 4000)),
	created_at: z.string(),
});
export type AdminAuditLogResponse = z.infer<typeof AdminAuditLogResponseSchema>;
export const AuditLogsListResponseSchema = z.object({
	logs: z.array(AdminAuditLogResponseSchema),
	total: z.number(),
});
export type AuditLogsListResponse = z.infer<typeof AuditLogsListResponseSchema>;
export const BanCheckResponseSchema = z.object({
	banned: z.boolean(),
	expires_at: z
		.string()
		.nullable()
		.describe(
			'ISO 8601 timestamp when the matching entry expires. Null when the entry has no expiry, when nothing matches, and on every blocklist other than ip, email and ip-block-exempt-email.',
		),
	decision_id: SnowflakeStringType.nullable().describe(
		'Enforcement decision the matching ip block belongs to. Null for a block added through the blocklist, when nothing matches, and on every blocklist other than ip.',
	),
});
export const BulkJobResponse = z.object({
	job_id: SnowflakeStringType,
});
export const BulkBanFileShasRequest = z.object({
	sha256_list: z.array(createStringType(64, 64)).min(1).max(10000).describe('Array of SHA-256 hex strings to ban'),
});

export type BulkBanFileShasRequest = z.infer<typeof BulkBanFileShasRequest>;

export const CodesResponse = z.object({
	codes: z.array(z.string()),
});
export const GuildMemoryStatsResponse = z.object({
	guilds: z
		.array(
			z.object({
				node_id: createStringType(1, 256),
				guild_id: SnowflakeStringType.nullable(),
				guild_name: createStringType(1, 100),
				guild_icon: createStringType(1, 256).nullable(),
				nsfw_level: NSFWLevelSchema.nullable(),
				memory: Int64StringType,
				member_count: Int32Type,
				session_count: Int32Type,
				presence_count: Int32Type,
			}),
		)
		.max(1000),
});

export type GuildMemoryStatsResponse = z.infer<typeof GuildMemoryStatsResponse>;

export const ReloadGuildsRequest = z.object({
	guild_ids: z.array(SnowflakeType).max(1000).describe('List of guild IDs to reload'),
});

export type ReloadGuildsRequest = z.infer<typeof ReloadGuildsRequest>;

export const ReloadAllGuildsResponse = z.object({
	count: Int32Type,
});

export type ReloadAllGuildsResponse = z.infer<typeof ReloadAllGuildsResponse>;

export const NodeStatsResponse = z.object({
	status: createStringType(1, 256),
	sessions: Int32Type,
	session_resumes_total: z.number().int().min(0).max(Number.MAX_SAFE_INTEGER),
	websocket_dispatches_total: z.number().int().min(0).max(Number.MAX_SAFE_INTEGER),
	websocket_dispatch_drops_total: z.number().int().min(0).max(Number.MAX_SAFE_INTEGER),
	guilds: Int32Type,
	presences: Int32Type,
	calls: Int32Type,
	memory: z.object({
		total: Int64StringType,
		processes: Int64StringType,
		system: Int64StringType,
	}),
	process_count: Int32Type,
	process_limit: Int32Type,
	uptime_seconds: Int32Type,
	node_count: Int32Type,
	nodes: z
		.array(
			z.object({
				node_id: createStringType(1, 256),
				status: createStringType(1, 256),
				sessions: Int32Type.nullable(),
				session_resumes_total: z.number().int().min(0).max(Number.MAX_SAFE_INTEGER).nullable(),
				websocket_dispatches_total: z.number().int().min(0).max(Number.MAX_SAFE_INTEGER).nullable(),
				websocket_dispatch_drops_total: z.number().int().min(0).max(Number.MAX_SAFE_INTEGER).nullable(),
				guilds: Int32Type.nullable(),
				presences: Int32Type.nullable(),
				calls: Int32Type.nullable(),
				memory: z.object({
					total: Int64StringType.nullable(),
					processes: Int64StringType.nullable(),
					system: Int64StringType.nullable(),
				}),
				process_count: Int32Type.nullable(),
				process_limit: Int32Type.nullable(),
				uptime_seconds: Int32Type.nullable(),
				cluster_metrics: z
					.object({
						gateway_cluster_member_count: Int32Type,
						gateway_cluster_discovery_resolve_failures_total: Int32Type,
						gateway_cluster_membership_transitions_total: z.object({
							up: Int32Type,
							down: Int32Type,
						}),
						gateway_node_router_owner_resolutions_total: z.object({
							self: Int32Type,
							peer: Int32Type,
						}),
					})
					.optional(),
			}),
		)
		.max(1000),
});

export type NodeStatsResponse = z.infer<typeof NodeStatsResponse>;

export const GatewayVoiceStateCountsResponse = z.object({
	total_voice_states: Int32Type,
	regions: z
		.array(
			z.object({
				region_id: createStringType(1, 64),
				voice_state_count: Int32Type,
			}),
		)
		.max(1000),
	servers: z
		.array(
			z.object({
				server_id: createStringType(1, 128),
				voice_state_count: Int32Type,
			}),
		)
		.max(5000),
});

export type GatewayVoiceStateCountsResponse = z.infer<typeof GatewayVoiceStateCountsResponse>;

const AdminGuildResponseSchema = z.object({
	id: SnowflakeStringType,
	name: createStringType(1, 100),
	features: z.array(createStringType(1, 256)).max(100),
	owner_id: SnowflakeStringType,
	icon: createStringType(1, 256).nullable(),
	banner: createStringType(1, 256).nullable(),
	member_count: Int32Type,
	nsfw_level: NSFWLevelSchema.optional(),
});
const AdminGuildChannelSummarySchema = z.object({
	id: SnowflakeStringType,
	name: z.string().max(100).nullable(),
	type: ChannelTypeSchema,
	position: Int32Type,
	parent_id: SnowflakeStringType.nullable(),
	nsfw: z.boolean().nullable(),
	nsfw_override: z.boolean().nullable().optional(),
	content_warning_level: ContentWarningLevelSchema.optional(),
	content_warning_text: createStringType(0, CONTENT_WARNING_TEXT_MAX_LENGTH).nullable().optional(),
	url: createStringType(1, 2048).nullable(),
});
const AdminGuildRoleSummarySchema = z.object({
	id: SnowflakeStringType,
	name: z.string().max(100),
	color: Int32Type,
	position: Int32Type,
	permissions: PermissionStringType.describe('The role permissions bitfield'),
	hoist: z.boolean(),
	mentionable: z.boolean(),
	icon: z.string().nullable().describe('The hash of the role icon image, or null'),
	unicode_emoji: z.string().nullable().describe('The Unicode emoji used as the role icon, or null'),
	managed: z.boolean().describe('Whether this role belongs to a bot'),
});
const AdminLookupGuildSchema = z.object({
	id: SnowflakeStringType,
	owner_id: SnowflakeStringType,
	owner_username: z.string().nullable(),
	owner_global_name: z.string().nullable(),
	owner_discriminator: z.string().nullable(),
	name: z.string().max(100),
	vanity_url_code: createStringType(1, 256).nullable(),
	icon: createStringType(1, 256).nullable(),
	banner: createStringType(1, 256).nullable(),
	splash: createStringType(1, 256).nullable(),
	embed_splash: createStringType(1, 256).nullable(),
	features: z.array(createStringType(1, 256)).max(100),
	badge_ids: CustomBadgeIdListResponse,
	verification_level: GuildVerificationLevelSchema,
	mfa_level: GuildMFALevelSchema,
	nsfw_level: NSFWLevelSchema,
	nsfw: z.boolean().optional(),
	content_warning_level: ContentWarningLevelSchema.optional(),
	content_warning_text: createStringType(0, CONTENT_WARNING_TEXT_MAX_LENGTH).nullable().optional(),
	explicit_content_filter: GuildExplicitContentFilterSchema,
	default_message_notifications: DefaultMessageNotificationsSchema,
	afk_channel_id: SnowflakeStringType.nullable(),
	afk_timeout: Int32Type,
	max_stage_video_channel_users: Int32Type.describe(
		'Most participants a stage channel can have while speakers use video',
	),
	stage_instances: z
		.array(
			z.object({
				id: SnowflakeStringType,
				channel_id: SnowflakeStringType,
				topic: z.string(),
			}),
		)
		.describe('Live stages in the guild'),
	system_channel_id: SnowflakeStringType.nullable(),
	system_channel_flags: createBitflagInt32Type(
		SystemChannelFlags,
		SystemChannelFlagsDescriptions,
		'System channel message flags',
		'SystemChannelFlags',
	),
	rules_channel_id: SnowflakeStringType.nullable(),
	disabled_operations: Int32Type,
	member_count: Int32Type,
	planned_join_waves_until: z.iso
		.datetime()
		.nullable()
		.describe('When PLANNED_JOIN_WAVES ends, or null when it has no end or is off'),
	channels: z.array(AdminGuildChannelSummarySchema),
	roles: z.array(AdminGuildRoleSummarySchema),
});
export const LookupGuildResponse = z.object({
	guild: AdminLookupGuildSchema.nullable(),
});
export const ListGuildMembersResponse = z.object({
	members: z.array(z.lazy(() => GuildMemberResponse)),
	total: Int32Type,
	limit: Int32Type,
	offset: Int32Type,
});
export const GuildFluxerVoiceReadinessResponse = z.object({
	member_count: Int32Type.describe('Members of the guild'),
	bot_member_count: Int32Type.describe('Bot members found by the scan'),
	bot_count_complete: z
		.boolean()
		.describe('Whether the scan read every member, false when it stopped at 50,000 members'),
});
export type GuildFluxerVoiceReadinessResponse = z.infer<typeof GuildFluxerVoiceReadinessResponse>;
const GuildAssetItemSchema = z.object({
	id: SnowflakeStringType,
	name: z.string().max(100),
	animated: z.boolean(),
	creator_id: SnowflakeStringType,
	media_url: createStringType(1, 2048),
});

export const ListGuildEmojisResponse = z.object({
	guild_id: SnowflakeStringType,
	emojis: z.array(GuildAssetItemSchema),
});

export type ListGuildEmojisResponse = z.infer<typeof ListGuildEmojisResponse>;

export const ListGuildStickersResponse = z.object({
	guild_id: SnowflakeStringType,
	stickers: z.array(GuildAssetItemSchema),
});

export type ListGuildStickersResponse = z.infer<typeof ListGuildStickersResponse>;

export const GuildUpdateResponse = z.object({
	guild: AdminGuildResponseSchema,
});
const AdminMessageAttachmentSchema = z.object({
	id: SnowflakeStringType,
	filename: createStringType(1, 256),
	url: createStringType(1, 2048),
	nsfw: z.boolean().nullable(),
	content_type: z.string().nullable(),
	width: Int32Type.nullable(),
	height: Int32Type.nullable(),
	size: NonNegativeSafeIntegerType.nullable().optional(),
});
const AdminMessageUserSchema = z.object({
	id: SnowflakeStringType,
	username: z.string().nullable(),
	global_name: z.string().nullable(),
});
const AdminMessageStickerSchema = z.object({
	id: SnowflakeStringType,
	name: z.string(),
});
const AdminMessageSystemFields = {
	type: Int32Type.optional().describe('The message type, 0 for a default message'),
	flags: Int32Type.optional().describe('The message flags'),
	mention_everyone: z.boolean().optional().describe('Whether the message mentions everyone'),
	mentions: z
		.array(AdminMessageUserSchema)
		.optional()
		.describe('The users the message mentions, such as the person added to or removed from a group'),
	stickers: z.array(AdminMessageStickerSchema).optional().describe('The stickers sent with the message'),
};
export const AdminMessageSchema = z.object({
	id: SnowflakeStringType,
	channel_id: SnowflakeStringType,
	channel_name: z.string().nullable(),
	channel_nsfw: z.boolean().nullable(),
	channel_content_warning_level: ContentWarningLevelSchema.nullable().optional(),
	channel_content_warning_text: createStringType(0, CONTENT_WARNING_TEXT_MAX_LENGTH).nullable().optional(),
	guild_id: SnowflakeStringType.nullable(),
	guild_name: z.string().nullable(),
	guild_nsfw_level: NSFWLevelSchema.nullable(),
	guild_nsfw: z.boolean().nullable().optional(),
	guild_content_warning_level: ContentWarningLevelSchema.nullable().optional(),
	guild_content_warning_text: createStringType(0, CONTENT_WARNING_TEXT_MAX_LENGTH).nullable().optional(),
	author_id: SnowflakeStringType,
	author_username: createStringType(1, 100),
	author_global_name: z.string().nullable(),
	author_discriminator: createStringType(1, 10),
	author_avatar: z.string().nullable(),
	author_bot: z.boolean().optional(),
	webhook_id: SnowflakeStringType.nullable().optional(),
	content: z.string(),
	timestamp: z.string(),
	attachments: z.array(AdminMessageAttachmentSchema).max(10),
	embeds: z.array(MessageEmbedResponse).optional(),
	poll: MessagePollResponse.optional(),
	...AdminMessageSystemFields,
	call: z
		.object({
			participants: z.array(AdminMessageUserSchema).describe('The people who joined the call'),
			ended_timestamp: z.string().nullable().describe('When the call ended, null while it is ongoing'),
		})
		.nullable()
		.optional()
		.describe('Call details when the message is a call message'),
});
export const LookupMessageResponse = z.object({
	messages: z.array(AdminMessageSchema).max(100),
	message_responses: z.array(MessageResponseSchema).max(100).optional(),
	message_id: SnowflakeStringType.nullable(),
});
export const DeleteMessageResponse = z.object({
	success: z.literal(true),
});
const MessageShredStatusNotFoundResponse = z.object({
	status: z.literal('not_found'),
});
const MessageShredStatusProgressResponse = z.object({
	status: createNamedStringLiteralUnion(
		[
			['in_progress', 'in_progress', 'Shredding is currently running'],
			['completed', 'completed', 'Shredding completed successfully'],
			['failed', 'failed', 'Shredding failed'],
		],
		'Current message shred job status',
	),
	requested: Int32Type,
	total: Int32Type,
	processed: Int32Type,
	skipped: Int32Type,
	started_at: z.string().optional(),
	completed_at: z.string().optional(),
	failed_at: z.string().optional(),
	error: createStringType(1, 4000).optional(),
});
export const MessageShredStatusResponse = z.union([
	MessageShredStatusNotFoundResponse,
	MessageShredStatusProgressResponse,
]);
const ReportMissingAttachmentSchema = z.object({
	id: SnowflakeStringType,
	filename: createStringType(1, 256),
	nsfw: z.boolean().nullable(),
	content_type: z.string().nullable(),
	width: Int32Type.nullable(),
	height: Int32Type.nullable(),
	size: NonNegativeSafeIntegerType.nullable(),
});
const ReportMessageContextSchema = z.object({
	id: SnowflakeStringType,
	channel_id: SnowflakeStringType,
	channel_nsfw: z.boolean().nullable(),
	channel_content_warning_level: ContentWarningLevelSchema.nullable().optional(),
	channel_content_warning_text: createStringType(0, CONTENT_WARNING_TEXT_MAX_LENGTH).nullable().optional(),
	guild_id: SnowflakeStringType.nullable(),
	guild_nsfw_level: NSFWLevelSchema.nullable(),
	guild_nsfw: z.boolean().nullable().optional(),
	guild_content_warning_level: ContentWarningLevelSchema.nullable().optional(),
	guild_content_warning_text: createStringType(0, CONTENT_WARNING_TEXT_MAX_LENGTH).nullable().optional(),
	content: z.string(),
	timestamp: z.string(),
	attachments: z.array(AdminMessageAttachmentSchema),
	author_id: SnowflakeStringType,
	author_username: z.string(),
	author_global_name: z.string().nullable(),
	author_discriminator: z.string(),
	author_avatar: z.string().nullable(),
	webhook_id: SnowflakeStringType.nullable().optional(),
	author_bot: z
		.boolean()
		.nullable()
		.optional()
		.describe('Whether the author is a bot account. Null for a webhook message or an account that no longer resolves.'),
	missing_attachments: z
		.array(ReportMissingAttachmentSchema)
		.optional()
		.describe('Attachments of the message that could not be copied into the report when it was filed'),
	embeds: z
		.array(
			z.object({
				title: z.string().nullable(),
				url: z.string().nullable(),
				description: z.string().nullable(),
				author: z.object({name: z.string().nullable()}).nullable(),
				footer: z.object({text: z.string().nullable()}).nullable(),
				fields: z.array(z.object({name: z.string().nullable(), value: z.string().nullable(), inline: z.boolean()})),
			}),
		)
		.optional()
		.describe('The text of the embeds in the message, without their images or videos'),
	...AdminMessageSystemFields,
});
const ReportProfileSnapshotAssetSchema = z.object({
	hash: z.string().describe('The asset hash at the time the report was filed'),
	url: createStringType(1, 2048)
		.nullable()
		.describe(
			'A download URL valid for 5 minutes. Null when the asset could not be copied into the report or no download URL could be made.',
		),
});
const ReportProfileSnapshotUserSchema = z.object({
	id: SnowflakeStringType,
	username: z.string().nullable(),
	discriminator: z.string().nullable(),
	global_name: z.string().nullable(),
	bio: z.string().nullable(),
	pronouns: z.string().nullable(),
	custom_status: z.string().nullable(),
	avatar: ReportProfileSnapshotAssetSchema.nullable(),
	banner: ReportProfileSnapshotAssetSchema.nullable(),
});
const ReportProfileSnapshotMemberSchema = z.object({
	guild_id: SnowflakeStringType,
	nick: z.string().nullable(),
	bio: z.string().nullable(),
	pronouns: z.string().nullable(),
	joined_at: z.string().nullable(),
	avatar: ReportProfileSnapshotAssetSchema.nullable(),
	banner: ReportProfileSnapshotAssetSchema.nullable(),
});
const ReportProfileSnapshotGuildSchema = z.object({
	id: SnowflakeStringType,
	name: z.string().nullable(),
	vanity_url_code: z.string().nullable(),
	icon: ReportProfileSnapshotAssetSchema.nullable(),
	banner: ReportProfileSnapshotAssetSchema.nullable(),
	splash: ReportProfileSnapshotAssetSchema.nullable(),
});
const ReportProfileSnapshotAdminSchema = z.object({
	captured_at: z.string().describe('When the snapshot was taken'),
	user: ReportProfileSnapshotUserSchema.nullable().describe('The reported account as it was when the report was filed'),
	member: ReportProfileSnapshotMemberSchema.nullable().describe(
		'The community profile of the reported account when the report was filed from within a community',
	),
	guild: ReportProfileSnapshotGuildSchema.nullable().describe(
		'The reported community as it was when the report was filed',
	),
});
const ReportFlowAnswerItemSchema = z.object({id: z.string(), label: z.string()});
const ReportFlowAnswerStepSchema = z.object({
	screen_id: z.string(),
	screen_title: z.string(),
	option_id: z.string().nullable(),
	option_label: z.string().nullable(),
	items: z.array(ReportFlowAnswerItemSchema),
});
const ReportFlowAnswersSchema = z.object({
	revision_hash: z.string(),
	surface: z.string(),
	locale: z.string().nullable(),
	steps: z.array(ReportFlowAnswerStepSchema),
});
export const ReportReviewClaimResponse = z.object({
	admin_user_id: SnowflakeStringType.describe('The staff member reviewing the report'),
	admin_tag: z.string().describe('The username of the staff member reviewing the report'),
	claimed_at: z.string().describe('When the staff member started reviewing the report'),
	expires_at: z.string().describe('When the review claim lapses unless it is renewed'),
});
export type ReportReviewClaimResponse = z.infer<typeof ReportReviewClaimResponse>;
export const ReportAdminResponseSchema = z.object({
	report_id: SnowflakeStringType,
	reporter_id: SnowflakeStringType.nullable(),
	reporter_tag: z.string().nullable(),
	reporter_username: z.string().nullable(),
	reporter_global_name: z.string().nullable(),
	reporter_discriminator: z.string().nullable(),
	reporter_email: z.string().nullable(),
	reporter_full_legal_name: z.string().nullable(),
	reporter_country_of_residence: z.string().nullable(),
	reported_at: z.string(),
	status: ReportStatusSchema,
	report_type: ReportTypeSchema,
	category: z.string().nullable(),
	additional_info: z.string().nullable(),
	reported_user_id: SnowflakeStringType.nullable(),
	reported_user_tag: z.string().nullable(),
	reported_user_username: z.string().nullable(),
	reported_user_global_name: z.string().nullable(),
	reported_user_discriminator: z.string().nullable(),
	reported_user_avatar_hash: z.string().nullable(),
	reported_user_bot: z
		.boolean()
		.nullable()
		.optional()
		.describe(
			'Whether the reported account is a bot. Null when there is no reported account or it no longer resolves.',
		),
	reported_webhook_id: SnowflakeStringType.nullable().optional(),
	reported_webhook_name: z.string().nullable().optional(),
	reported_webhook_avatar_hash: z.string().nullable().optional(),
	reported_webhook_default_name: z.string().nullable().optional(),
	reported_webhook_default_avatar_hash: z.string().nullable().optional(),
	reported_webhook_type: WebhookTypeSchema.nullable().optional(),
	reported_webhook_application_id: SnowflakeStringType.nullable().optional(),
	reported_webhook_channel_id: SnowflakeStringType.nullable().optional(),
	reported_webhook_guild_id: SnowflakeStringType.nullable().optional(),
	reported_webhook_created_at: z.string().nullable().optional(),
	reported_webhook_creator_id: SnowflakeStringType.nullable().optional(),
	reported_webhook_creator_tag: z.string().nullable().optional(),
	reported_webhook_creator_username: z.string().nullable().optional(),
	reported_webhook_creator_global_name: z.string().nullable().optional(),
	reported_webhook_creator_discriminator: z.string().nullable().optional(),
	reported_webhook_creator_avatar_hash: z.string().nullable().optional(),
	reported_guild_id: SnowflakeStringType.nullable(),
	reported_guild_name: z.string().nullable(),
	reported_guild_icon_hash: z.string().nullable(),
	reported_message_id: SnowflakeStringType.nullable(),
	reported_channel_id: SnowflakeStringType.nullable(),
	reported_channel_name: z.string().nullable(),
	reported_channel_nsfw: z.boolean().nullable(),
	reported_guild_invite_code: z.string().nullable(),
	reported_guild_nsfw_level: NSFWLevelSchema.nullable(),
	reported_guild_nsfw: z.boolean().nullable().optional(),
	reported_guild_content_warning_level: ContentWarningLevelSchema.nullable().optional(),
	reported_guild_content_warning_text: createStringType(0, CONTENT_WARNING_TEXT_MAX_LENGTH).nullable().optional(),
	reported_channel_nsfw_override: z.boolean().nullable().optional(),
	reported_channel_content_warning_level: ContentWarningLevelSchema.nullable().optional(),
	reported_channel_content_warning_text: createStringType(0, CONTENT_WARNING_TEXT_MAX_LENGTH).nullable().optional(),
	reported_channel_effective_nsfw: z.boolean().nullable().optional(),
	reported_channel_effective_content_warning_level: ContentWarningLevelSchema.nullable().optional(),
	reported_channel_effective_content_warning_text: createStringType(0, CONTENT_WARNING_TEXT_MAX_LENGTH)
		.nullable()
		.optional(),
	resolved_at: z.string().nullable(),
	resolved_by_admin_id: SnowflakeStringType.nullable(),
	public_comment: z.string().nullable(),
	reporter_outcome: ReportItemOutcomeEnum.nullable()
		.optional()
		.describe(
			'What happened to the reported item, as recorded when the report was resolved. Null while the report is open, and for a duplicate of a report that had no outcome yet',
		),
	mutual_dm_channel_id: SnowflakeStringType.nullable().optional(),
	message_context: z.array(ReportMessageContextSchema).optional(),
	message_responses: z.array(MessageResponseSchema).optional(),
	reported_profile_snapshot: ReportProfileSnapshotAdminSchema.nullable()
		.optional()
		.describe(
			'The reported profile as it was when the report was filed. Returned by the report detail only. Null for a report filed before snapshots were stored.',
		),
	legal_hold_until: z
		.string()
		.nullable()
		.optional()
		.describe(
			'When the legal hold on the report ends. The report is kept past its retention period until then. Returned by the report detail only. Null when the report has no hold.',
		),
	legal_hold_reason: z
		.string()
		.nullable()
		.optional()
		.describe('Why the report is held. Returned by the report detail only. Null when the report has no hold.'),
	notes: z
		.array(ReportNoteResponse)
		.optional()
		.describe('Internal staff notes on the report, oldest first. Returned by the report detail only.'),
	reason: z.string().nullable().optional(),
	reason_label: z.string().nullable().optional(),
	reason_highest_priority: z.boolean().nullable().optional(),
	flow: ReportFlowAnswersSchema.nullable().optional(),
	reporter_good_faith_confirmed: z.boolean().nullable().optional(),
	review_claim: ReportReviewClaimResponse.nullable()
		.optional()
		.describe('The staff member reviewing the report right now. Null when nobody has opened it in the report queue.'),
});
export const ResolveReportResponse = z.object({
	report_id: SnowflakeStringType,
	status: ReportStatusSchema,
	resolved_at: z.string().nullable(),
	public_comment: z.string().nullable(),
});
const SearchReportsResponse = z.object({
	reports: z.array(ReportAdminResponseSchema),
	total: z.number().describe('Number of reports in the search index that match the filters'),
	offset: z.number().describe('The offset this page was read from'),
	limit: z.number().describe('The limit this page was read with'),
});
export const AdminReportListResponse = SearchReportsResponse;
const ReportTargetTypeEnum = createNamedStringLiteralUnion(
	[
		['user', 'user', 'An account, with the reports about it and about the messages it sent'],
		['webhook', 'webhook', 'A webhook, with the reports about the messages it sent'],
		['guild', 'guild', 'A community'],
		['message', 'message', 'A message whose author is unknown'],
		['report', 'report', 'A single report with no other target'],
	],
	'What the reports in a group are about',
);
const ReportGroupCountSchema = z.object({
	value: z.string().describe('The category key, reason key or message ID'),
	count: z.number().describe('Number of reports in the group with this value'),
});
const ReportGroupReasonSchema = ReportGroupCountSchema.extend({
	label: z.string(),
	highest_priority: z.boolean(),
});
const ReportGroupSchema = z.object({
	target_key: z.string().describe('The key that the reports in this group share. Pass it as target_key to list them'),
	target_type: ReportTargetTypeEnum,
	target_id: SnowflakeStringType,
	report_count: z.number().describe('Number of reports in the group that match the filters'),
	reporter_count: z.number().describe('Number of different reporters among them'),
	oldest_reported_at: z.string(),
	newest_reported_at: z.string(),
	categories: z.array(ReportGroupCountSchema).describe('Report categories, most reports first'),
	reasons: z.array(ReportGroupReasonSchema).describe('Report reasons, most reports first'),
	messages: z
		.array(ReportGroupCountSchema)
		.describe('The reported messages with the most reports first, up to 20. value is the message ID'),
	message_count: z.number().describe('Number of different reported messages in the group'),
	sample_report: ReportAdminResponseSchema.nullable().describe(
		'The first report of the group in the requested order, to show who or what the group is about. Null when it is no longer stored',
	),
});
export const AdminReportGroupListResponse = z.object({
	groups: z.array(ReportGroupSchema),
	total: z.number().describe('Number of groups that match the filters'),
	ungrouped_count: z
		.number()
		.describe(
			'Number of reports that match the filters but are in no group yet, because the report search index has not been refreshed since grouping was added',
		),
	offset: z.number(),
	limit: z.number(),
});
const ResolveReportsResultEnum = createNamedStringLiteralUnion(
	[
		['resolved', 'resolved', 'The report was resolved'],
		['already_resolved', 'already_resolved', 'The report was already resolved and was left as it was'],
		['not_found', 'not_found', 'No report has this ID'],
		['failed', 'failed', 'Resolving the report failed. It is still open'],
	],
	'What happened to the report',
);
export const ResolveReportsResponse = z.object({
	results: z.array(
		z.object({
			report_id: SnowflakeStringType,
			result: ResolveReportsResultEnum,
		}),
	),
});
export type ResolveReportsResponse = z.infer<typeof ResolveReportsResponse>;
const ReportReasonSchema = z.object({
	key: z.string(),
	label: z.string(),
	highest_priority: z.boolean(),
	legacy_category_message: z.string(),
	legacy_category_user: z.string(),
	legacy_category_guild: z.string(),
});
export const AdminReportReasonsResponse = z.object({
	reasons: z.array(ReportReasonSchema),
});
export type AdminReportReasonsResponse = z.infer<typeof AdminReportReasonsResponse>;
const LimitKeyMetadataSchema = z.object({
	key: z.string(),
	label: z.string(),
	description: z.string(),
	category: z.string(),
	scope: z.string(),
	isToggle: z.boolean(),
	unit: z.enum(['bytes', 'count', 'bps']).optional(),
	min: z.number().optional(),
	max: z.number().optional(),
});
export const LimitConfigGetResponse = z.object({
	limit_config: LimitConfigSchema.extend({
		traitDefinitions: z.array(z.string()),
		rules: z.array(
			LimitRuleSchema.extend({
				modifiedFields: z.array(z.string()).optional(),
			}),
		),
	}),
	limit_config_json: z.string(),
	self_hosted: z.boolean(),
	defaults: z.record(z.string(), z.partialRecord(LimitKeySchema, z.number())),
	metadata: z.record(LimitKeySchema, LimitKeyMetadataSchema),
	categories: z.record(z.string(), z.string()),
	limit_keys: z.array(z.string()),
	bounds: z.record(z.string(), z.object({min: z.number(), max: z.number()})).optional(),
});
export const DeleteApiKeyResponse = z.object({
	success: z.literal(true),
});

export const AdminApiKeyListResponse = z.array(ListAdminApiKeyResponse);

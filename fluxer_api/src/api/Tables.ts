// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AttachmentID, ChannelID, GuildID, MemeID, PasswordResetToken, UserID} from '@app/api/BrandedTypes';
import {defineTable} from '@app/api/database/CassandraTableDsl';
import {
	ADMIN_ARCHIVE_COLUMNS,
	ADMIN_ARCHIVE_INDEX_COLUMNS,
	ADMIN_AUDIT_LOG_COLUMNS,
	type AdminArchiveIndexRow,
	type AdminArchiveRow,
	type AdminAuditLogRow,
	BANNED_AVATAR_HASH_COLUMNS,
	BANNED_EMAIL_COLUMNS,
	BANNED_EMAIL_HASH_COLUMNS,
	BANNED_EMAIL_HASH_TTL_SECONDS,
	BANNED_FILE_SHA_COLUMNS,
	BANNED_IP_COLUMNS,
	BANNED_PHRASE_COLUMNS,
	BANNED_PROFILE_SUBSTRING_COLUMNS,
	BANNED_URL_COLUMNS,
	BANNED_URL_DOMAIN_COLUMNS,
	type BannedAvatarHashRow,
	type BannedEmailHashRow,
	type BannedEmailRow,
	type BannedFileShaRow,
	type BannedIpRow,
	type BannedPhraseRow,
	type BannedProfileSubstringRow,
	type BannedUrlDomainRow,
	type BannedUrlRow,
	BLOCKLIST_ENTRY_COLUMNS,
	type BlocklistEntryRow,
	IP_BLOCK_EXEMPT_EMAIL_COLUMNS,
	type IpBlockExemptEmailRow,
} from '@app/api/database/types/AdminArchiveTypes';
import {
	ADMIN_API_KEY_BY_CREATOR_COLUMNS,
	ADMIN_API_KEY_COLUMNS,
	type AdminApiKeyByCreatorRow,
	type AdminApiKeyRow,
} from '@app/api/database/types/AdminAuthTypes';
import {
	ATTACHMENT_UPLOAD_TRACE_BY_ATTACHMENT_COLUMNS,
	ATTACHMENT_UPLOAD_TRACE_BY_KEY_COLUMNS,
	type AttachmentUploadTraceByAttachmentRow,
	type AttachmentUploadTraceByKeyRow,
} from '@app/api/database/types/AttachmentUploadTypes';
import {
	AUTH_SESSION_BY_APP_CHANNEL_COLUMNS,
	AUTH_SESSION_COLUMNS,
	AUTH_SESSION_TOMBSTONE_COLUMNS,
	AUTHORIZED_NETWORK_COLUMNS,
	type AuthorizedNetworkRow,
	type AuthSessionByAppChannelRow,
	type AuthSessionRow,
	type AuthSessionTombstoneRow,
	EMAIL_CHANGE_TICKET_COLUMNS,
	EMAIL_CHANGE_TOKEN_COLUMNS,
	EMAIL_REVERT_TOKEN_COLUMNS,
	EMAIL_VERIFICATION_TOKEN_COLUMNS,
	type EmailChangeTicketRow,
	type EmailChangeTokenRow,
	type EmailRevertTokenRow,
	type EmailVerificationTokenRow,
	IP_AUTHORIZATION_TOKEN_COLUMNS,
	type IpAuthorizationTokenRow,
	MFA_BACKUP_CODE_COLUMNS,
	type MfaBackupCodeRow,
	PASSWORD_CHANGE_TICKET_COLUMNS,
	PASSWORD_RESET_TOKEN_COLUMNS,
	type PasswordChangeTicketRow,
	type PasswordResetTokenRow,
	USER_RECOVERY_KIT_COLUMNS,
	USER_SSO_IDENTITY_COLUMNS,
	type UserRecoveryKitRow,
	type UserSsoIdentityRow,
	WEBAUTHN_CREDENTIAL_COLUMNS,
	type WebAuthnCredentialRow,
} from '@app/api/database/types/AuthTypes';
import {
	BILLING_CHARGE_COLUMNS,
	BILLING_CUSTOMER_BY_USER_ID_COLUMNS,
	BILLING_CUSTOMER_COLUMNS,
	BILLING_INVOICE_BY_CUSTOMER_COLUMNS,
	BILLING_INVOICE_COLUMNS,
	BILLING_PAYMENT_BY_INVOICE_COLUMNS,
	BILLING_PAYMENT_COLUMNS,
	BILLING_PAYMENT_INTENT_COLUMNS,
	BILLING_PAYMENT_METHOD_BY_CUSTOMER_COLUMNS,
	BILLING_PAYMENT_METHOD_COLUMNS,
	BILLING_PRICE_COLUMNS,
	BILLING_REFUND_BY_CHARGE_COLUMNS,
	BILLING_REFUND_BY_INVOICE_COLUMNS,
	BILLING_REFUND_BY_PAYMENT_INTENT_COLUMNS,
	BILLING_REFUND_COLUMNS,
	BILLING_SUBSCRIPTION_BY_CUSTOMER_COLUMNS,
	BILLING_SUBSCRIPTION_BY_USER_COLUMNS,
	BILLING_SUBSCRIPTION_COLUMNS,
	type BillingChargeRow,
	type BillingCustomerByUserIdRow,
	type BillingCustomerRow,
	type BillingInvoiceByCustomerRow,
	type BillingInvoiceRow,
	type BillingPaymentByInvoiceRow,
	type BillingPaymentIntentRow,
	type BillingPaymentMethodByCustomerRow,
	type BillingPaymentMethodRow,
	type BillingPaymentRow,
	type BillingPriceRow,
	type BillingRefundByChargeRow,
	type BillingRefundByInvoiceRow,
	type BillingRefundByPaymentIntentRow,
	type BillingRefundRow,
	type BillingSubscriptionByCustomerRow,
	type BillingSubscriptionByUserRow,
	type BillingSubscriptionRow,
} from '@app/api/database/types/BillingTypes';
import {
	CHANNEL_COLUMNS,
	CHANNELS_BY_GUILD_COLUMNS,
	type ChannelRow,
	type ChannelsByGuildRow,
	CROSSPOST_SOURCE_BY_CHANNEL_COLUMNS,
	CROSSPOSTED_MESSAGE_COLUMNS,
	type CrosspostedMessageRow,
	type CrosspostSourceByChannelRow,
	DM_STATE_COLUMNS,
	type DmStateRow,
	INVITE_COLUMNS,
	type InviteRow,
	PRIVATE_CHANNEL_COLUMNS,
	type PrivateChannelRow,
	READ_STATE_COLUMNS,
	type ReadStateRow,
	WEBHOOK_COLUMNS,
	WEBHOOKS_BY_SOURCE_CHANNEL_COLUMNS,
	type WebhookRow,
	type WebhooksBySourceChannelRow,
} from '@app/api/database/types/ChannelTypes';
import {USER_CONNECTION_STORAGE_COLUMNS, type UserConnectionStorageRow} from '@app/api/database/types/ConnectionTypes';
import {CUSTOM_BADGE_COLUMNS, type CustomBadgeRow} from '@app/api/database/types/CustomBadgeTypes';
import {
	ENFORCEMENT_DECISION_BY_SUBJECT_COLUMNS,
	ENFORCEMENT_DECISION_COLUMNS,
	ENFORCEMENT_DECISION_EVIDENCE_COLUMNS,
	ENFORCEMENT_DECISION_NOTE_COLUMNS,
	ENFORCEMENT_REVIEW_QUEUE_COLUMNS,
	type EnforcementDecisionBySubjectRow,
	type EnforcementDecisionEvidenceRow,
	type EnforcementDecisionNoteRow,
	type EnforcementDecisionRow,
	type EnforcementReviewQueueRow,
} from '@app/api/database/types/EnforcementTypes';
import {
	PREMIUM_SOURCE_COLUMNS,
	type PremiumSourceRow,
	USER_BADGE_SOURCE_COLUMNS,
	USER_EXTENSION_DATA_COLUMNS,
	type UserBadgeSourceRow,
	type UserExtensionDataRow,
} from '@app/api/database/types/ExtensionTypes';
import {
	FAVORITE_ITEM_COLUMNS,
	FAVORITES_BUCKET_COLUMNS,
	FAVORITES_FILE_COLUMNS,
	FAVORITES_KEY_COLUMNS,
	FAVORITES_SOURCE_COLUMNS,
	FAVORITES_STATE_COLUMNS,
	type FavoriteItemRow,
	type FavoritesBucketRow,
	type FavoritesFileRow,
	type FavoritesKeyRow,
	type FavoritesSourceRow,
	type FavoritesStateRow,
} from '@app/api/database/types/FavoritesTypes';
import {
	GUILD_DISCOVERY_BY_STATUS_COLUMNS,
	GUILD_DISCOVERY_COLUMNS,
	type GuildDiscoveryByStatusRow,
	type GuildDiscoveryRow,
} from '@app/api/database/types/GuildDiscoveryTypes';
import {
	GUILD_AUDIT_LOG_COLUMNS,
	GUILD_BAN_BY_EMAIL_HASH_COLUMNS,
	GUILD_BAN_BY_USER_ID_COLUMNS,
	GUILD_BAN_COLUMNS,
	GUILD_BAN_IP_COLUMNS,
	GUILD_BAN_IP_TTL_SECONDS,
	GUILD_COLUMNS,
	GUILD_EMOJI_BY_EMOJI_ID_COLUMNS,
	GUILD_EMOJI_COLUMNS,
	GUILD_MEMBER_BY_USER_ID_COLUMNS,
	GUILD_MEMBER_COLUMNS,
	GUILD_MEMBERSHIP_METADATA_COLUMNS,
	GUILD_ROLE_COLUMNS,
	GUILD_SOUNDBOARD_SOUND_BY_SOUND_ID_COLUMNS,
	GUILD_SOUNDBOARD_SOUND_COLUMNS,
	GUILD_STICKER_BY_STICKER_ID_COLUMNS,
	GUILD_STICKER_COLUMNS,
	type GuildAuditLogRow,
	type GuildBanByEmailHashRow,
	type GuildBanByUserIdRow,
	type GuildBanIpRow,
	type GuildBanRow,
	type GuildEmojiRow,
	type GuildMemberByUserIdRow,
	type GuildMemberRow,
	type GuildMembershipMetadataRow,
	type GuildRoleRow,
	type GuildRow,
	type GuildSoundboardSoundBySoundIdRow,
	type GuildSoundboardSoundRow,
	type GuildStickerRow,
} from '@app/api/database/types/GuildTypes';
import {GUILD_VISIT_COLUMNS, type GuildVisitRow} from '@app/api/database/types/GuildVisitTypes';
import {
	INSTANCE_CONFIGURATION_COLUMNS,
	type InstanceConfigurationRow,
} from '@app/api/database/types/InstanceConfigTypes';
import {
	JOB_ACTIVE_COLUMNS,
	JOB_BY_DAY_BUCKET_COLUMNS,
	JOB_BY_ID_COLUMNS,
	type JobActiveRow,
	type JobByDayBucketRow,
	type JobByIdRow,
} from '@app/api/database/types/JobLedgerTypes';
import {
	ATTACHMENT_LOOKUP_COLUMNS,
	type AttachmentLookupRow,
	CHANNEL_EMPTY_BUCKET_COLUMNS,
	CHANNEL_MESSAGE_BUCKET_COLUMNS,
	CHANNEL_PIN_COLUMNS,
	CHANNEL_STATE_COLUMNS,
	type ChannelEmptyBucketRow,
	type ChannelMessageBucketRow,
	type ChannelPinRow,
	type ChannelStateRow,
	MESSAGE_BY_AUTHOR_COLUMNS,
	MESSAGE_COLUMNS,
	MESSAGE_POLL_STATE_COLUMNS,
	MESSAGE_POLL_VOTE_COLUMNS,
	MESSAGE_POLL_VOTE_COUNT_COLUMNS,
	MESSAGE_REACTION_COLUMNS,
	MESSAGE_REACTION_COUNT_COLUMNS,
	MESSAGE_REACTION_COUNT_STATE_COLUMNS,
	MESSAGE_REACTION_EMOJI_COLUMNS,
	type MessageByAuthorRow,
	type MessagePollStateRow,
	type MessagePollVoteCountRow,
	type MessagePollVoteRow,
	type MessageReactionCountRow,
	type MessageReactionCountStateRow,
	type MessageReactionEmojiRow,
	type MessageReactionRow,
	type MessageRow,
	POLL_EXPIRY_COLUMNS,
	POLL_VOTE_BY_USER_COLUMNS,
	type PollExpiryRow,
	type PollVoteByUserRow,
	REPLY_BY_REFERENCED_MESSAGE_COLUMNS,
	type ReplyByReferencedMessageRow,
} from '@app/api/database/types/MessageTypes';
import {
	APPLICATION_COLUMNS,
	type ApplicationByOwnerRow,
	type ApplicationRow,
	OAUTH2_ACCESS_TOKEN_COLUMNS,
	OAUTH2_AUTHORIZATION_CODE_COLUMNS,
	OAUTH2_REFRESH_TOKEN_COLUMNS,
	type OAuth2AccessTokenByUserRow,
	type OAuth2AccessTokenRow,
	type OAuth2AuthorizationCodeRow,
	type OAuth2RefreshTokenByUserRow,
	type OAuth2RefreshTokenRow,
} from '@app/api/database/types/OAuth2Types';
import {
	PAYMENT_DISPUTE_REVIEW_BY_PURCHASER_COLUMNS,
	PAYMENT_DISPUTE_REVIEW_COLUMNS,
	type PaymentDisputeReviewByPurchaserRow,
	type PaymentDisputeReviewRow,
} from '@app/api/database/types/PaymentDisputeTypes';
import {
	GIFT_CODE_BY_CREATOR_COLUMNS,
	GIFT_CODE_BY_LINK_CODE_COLUMNS,
	GIFT_CODE_BY_PAYMENT_INTENT_COLUMNS,
	GIFT_CODE_BY_REDEEMER_COLUMNS,
	GIFT_CODE_COLUMNS,
	type GiftCodeByCreatorRow,
	type GiftCodeByLinkCodeRow,
	type GiftCodeByPaymentIntentRow,
	type GiftCodeByRedeemerRow,
	type GiftCodeRow,
	PAYMENT_BY_PAYMENT_INTENT_COLUMNS,
	PAYMENT_BY_SUBSCRIPTION_COLUMNS,
	PAYMENT_BY_USER_COLUMNS,
	PAYMENT_COLUMNS,
	type PaymentByPaymentIntentRow,
	type PaymentBySubscriptionRow,
	type PaymentByUserRow,
	type PaymentRow,
} from '@app/api/database/types/PaymentTypes';
import {
	DSA_REPORT_EMAIL_VERIFICATION_COLUMNS,
	DSA_REPORT_TICKET_COLUMNS,
	type DSAReportEmailVerificationRow,
	type DSAReportTicketRow,
	GUILD_REPORT_SUBMISSION_BY_REPORTER_COLUMNS,
	type GuildReportSubmissionByReporterRow,
	IAR_REPORT_NOTE_COLUMNS,
	IAR_SUBMISSION_COLUMNS,
	type IARReportNoteRow,
	type IARSubmissionRow,
	MESSAGE_REPORT_SUBMISSION_BY_REPORTER_COLUMNS,
	type MessageReportSubmissionByReporterRow,
	USER_REPORT_SUBMISSION_BY_REPORTER_COLUMNS,
	type UserReportSubmissionByReporterRow,
} from '@app/api/database/types/ReportTypes';
import {
	SAVED_MESSAGE_ITEM_BUCKET_COLUMNS,
	SAVED_MESSAGE_ITEM_COLUMNS,
	SAVED_MESSAGE_SNAPSHOT_COLUMNS,
	type SavedMessageItemBucketRow,
	type SavedMessageItemRow,
	type SavedMessageSnapshotRow,
} from '@app/api/database/types/SavedMessageItemTypes';
import {STAGE_INSTANCE_COLUMNS, type StageInstanceRow} from '@app/api/database/types/StageTypes';
import {
	ACTIVE_THREADS_BY_GUILD_COLUMNS,
	type ActiveThreadsByGuildRow,
	ARCHIVED_THREADS_BY_PARENT_COLUMNS,
	type ArchivedThreadsByParentRow,
	FORUM_PINNED_THREAD_COLUMNS,
	type ForumPinnedThreadRow,
	GUILD_THREAD_STATE_COLUMNS,
	type GuildThreadStateRow,
	THREAD_MEMBER_COLUMNS,
	THREAD_MEMBERS_BY_USER_COLUMNS,
	THREAD_ONLY_CHANNELS_BY_GUILD_COLUMNS,
	THREAD_PARENT_CONFIG_COLUMNS,
	THREAD_STATE_COLUMNS,
	THREAD_STATS_COLUMNS,
	THREADS_BY_PARENT_COLUMNS,
	type ThreadMemberRow,
	type ThreadMembersByUserRow,
	type ThreadOnlyChannelsByGuildRow,
	type ThreadParentConfigRow,
	type ThreadStateRow,
	type ThreadStatsRow,
	type ThreadsByParentRow,
} from '@app/api/database/types/ThreadTypes';
import {
	FAVORITE_MEME_COLUMNS,
	type FavoriteMemeRow,
	LEGACY_SOUND_COLUMNS,
	LEGACY_SOUND_SELECTION_COLUMNS,
	type LegacySoundRow,
	type LegacySoundSelectionRow,
	NOTE_COLUMNS,
	type NoteRow,
	PUSH_SUBSCRIPTION_COLUMNS,
	type PushSubscriptionRow,
	RECENT_MENTION_COLUMNS,
	RELATIONSHIP_COLUMNS,
	type RecentMentionRow,
	type RelationshipRow,
	SAVED_MESSAGE_COLUMNS,
	type SavedMessageRow,
	USER_BY_ACL_COLUMNS,
	USER_BY_EMAIL_COLUMNS,
	USER_BY_LAST_ACTIVE_IP_COLUMNS,
	USER_BY_LAST_ACTIVE_IP_TRUST_KEY_COLUMNS,
	USER_BY_STRIPE_CUSTOMER_ID_COLUMNS,
	USER_BY_STRIPE_SUBSCRIPTION_ID_COLUMNS,
	USER_BY_USERNAME_COLUMNS,
	USER_COLUMNS,
	USER_CONTACT_CHANGE_LOG_COLUMNS,
	USER_DM_HISTORY_COLUMNS,
	USER_EMAIL_OWNER_COLUMNS,
	USER_GUILD_SETTINGS_COLUMNS,
	USER_HARVEST_COLUMNS,
	USER_SETTINGS_COLUMNS,
	type UserByAclRow,
	type UserByEmailRow,
	type UserByLastActiveIpRow,
	type UserByLastActiveIpTrustKeyRow,
	type UserByStripeCustomerIdRow,
	type UserByStripeSubscriptionIdRow,
	type UserByUsernameRow,
	type UserContactChangeLogRow,
	type UserDmHistoryRow,
	type UserEmailOwnerRow,
	type UserGuildSettingsRow,
	type UserHarvestRow,
	type UserRow,
	type UserSettingsRow,
} from '@app/api/database/types/UserTypes';
import {
	VOICE_IDENTITY_KEY_COLUMNS,
	VOICE_OPS_DRAIN_BY_NODE_COLUMNS,
	VOICE_OPS_JOB_ACTION_COLUMNS,
	VOICE_OPS_JOB_COLUMNS,
	VOICE_OPS_JOB_ROOM_COLUMNS,
	VOICE_PLACEMENT_RULE_COLUMNS,
	VOICE_QOS_EVENT_BY_SCOPE_COLUMNS,
	VOICE_QOS_EVENT_BY_USER_COLUMNS,
	VOICE_QOS_RULE_COLUMNS,
	type VoiceIdentityKeyRow,
	type VoiceOpsDrainByNodeRow,
	type VoiceOpsJobActionRow,
	type VoiceOpsJobRoomRow,
	type VoiceOpsJobRow,
	type VoicePlacementRuleRow,
	type VoiceQosEventByScopeRow,
	type VoiceQosEventByUserRow,
	type VoiceQosRuleRow,
} from '@app/api/database/types/VoiceTypes';
import {ATTACHMENT_DECAY_COLUMNS, type AttachmentDecayRow} from '@app/api/types/AttachmentDecayTypes';
import {GUILD_VISIT_TTL_SECONDS} from '@fluxer/constants/src/GuildVisitConstants';
import {seconds} from 'itty-time';

export const Users = defineTable<UserRow, 'user_id'>({
	name: 'users',
	columns: USER_COLUMNS,
	primaryKey: ['user_id'],
});

export const UserDmHistory = defineTable<UserDmHistoryRow, 'user_id' | 'channel_id'>({
	name: 'user_dm_history',
	columns: USER_DM_HISTORY_COLUMNS,
	primaryKey: ['user_id', 'channel_id'],
});
export const UserByUsername = defineTable<UserByUsernameRow, 'username' | 'discriminator' | 'user_id'>({
	name: 'users_by_username',
	columns: USER_BY_USERNAME_COLUMNS,
	primaryKey: ['username', 'discriminator', 'user_id'],
});
export const UserByEmail = defineTable<UserByEmailRow, 'email_lower' | 'user_id'>({
	name: 'users_by_email',
	columns: USER_BY_EMAIL_COLUMNS,
	primaryKey: ['email_lower', 'user_id'],
});
export const UserEmailOwners = defineTable<UserEmailOwnerRow, 'email_lower'>({
	name: 'user_email_owners',
	columns: USER_EMAIL_OWNER_COLUMNS,
	primaryKey: ['email_lower'],
});
export const UserSsoIdentities = defineTable<UserSsoIdentityRow, 'provider_id' | 'subject', 'provider_id'>({
	name: 'user_sso_identities',
	columns: USER_SSO_IDENTITY_COLUMNS,
	primaryKey: ['provider_id', 'subject'],
	partitionKey: ['provider_id'],
});
export const UserSsoIdentitiesByUser = defineTable<
	UserSsoIdentityRow,
	'user_id' | 'provider_id' | 'subject',
	'user_id'
>({
	name: 'user_sso_identities_by_user',
	columns: USER_SSO_IDENTITY_COLUMNS,
	primaryKey: ['user_id', 'provider_id', 'subject'],
	partitionKey: ['user_id'],
});
export const UserByAcl = defineTable<UserByAclRow, 'acl' | 'user_id', 'acl'>({
	name: 'users_by_acl',
	columns: USER_BY_ACL_COLUMNS,
	primaryKey: ['acl', 'user_id'],
	partitionKey: ['acl'],
});
export const UserByStripeCustomerId = defineTable<UserByStripeCustomerIdRow, 'stripe_customer_id' | 'user_id'>({
	name: 'users_by_stripe_customer_id',
	columns: USER_BY_STRIPE_CUSTOMER_ID_COLUMNS,
	primaryKey: ['stripe_customer_id', 'user_id'],
});
export const UserByStripeSubscriptionId = defineTable<
	UserByStripeSubscriptionIdRow,
	'stripe_subscription_id' | 'user_id'
>({
	name: 'users_by_stripe_subscription_id',
	columns: USER_BY_STRIPE_SUBSCRIPTION_ID_COLUMNS,
	primaryKey: ['stripe_subscription_id', 'user_id'],
});
export const UserByLastActiveIp = defineTable<UserByLastActiveIpRow, 'last_active_ip' | 'user_id'>({
	name: 'users_by_last_active_ip',
	columns: USER_BY_LAST_ACTIVE_IP_COLUMNS,
	primaryKey: ['last_active_ip', 'user_id'],
});
export const UserByLastActiveIpTrustKey = defineTable<
	UserByLastActiveIpTrustKeyRow,
	'last_active_ip_trust_key' | 'user_id'
>({
	name: 'users_by_last_active_ip_trust_key_v1',
	columns: USER_BY_LAST_ACTIVE_IP_TRUST_KEY_COLUMNS,
	primaryKey: ['last_active_ip_trust_key', 'user_id'],
});
export const UserSettings = defineTable<UserSettingsRow, 'user_id'>({
	name: 'user_settings',
	columns: USER_SETTINGS_COLUMNS,
	primaryKey: ['user_id'],
});
export const LegacySounds = defineTable<LegacySoundRow, 'user_id' | 'sound_id'>({
	name: 'user_entrance_sound',
	columns: LEGACY_SOUND_COLUMNS,
	primaryKey: ['user_id', 'sound_id'],
});
export const LegacySoundSelections = defineTable<LegacySoundSelectionRow, 'user_id' | 'scope_id'>({
	name: 'user_entrance_sound_selection',
	columns: LEGACY_SOUND_SELECTION_COLUMNS,
	primaryKey: ['user_id', 'scope_id'],
});
export const UserGuildSettings = defineTable<UserGuildSettingsRow, 'user_id' | 'guild_id'>({
	name: 'user_guild_settings',
	columns: USER_GUILD_SETTINGS_COLUMNS,
	primaryKey: ['user_id', 'guild_id'],
});
export const UserContactChangeLogs = defineTable<UserContactChangeLogRow, 'user_id' | 'event_id'>({
	name: 'user_contact_change_logs',
	columns: USER_CONTACT_CHANGE_LOG_COLUMNS,
	primaryKey: ['user_id', 'event_id'],
	defaultTtlSeconds: seconds('90 days'),
});
export const UserConnections = defineTable<UserConnectionStorageRow, 'user_id' | 'connection_type' | 'connection_id'>({
	name: 'user_connections',
	columns: USER_CONNECTION_STORAGE_COLUMNS,
	primaryKey: ['user_id', 'connection_type', 'connection_id'],
	partitionKey: ['user_id'],
});
export const Notes = defineTable<NoteRow, 'source_user_id' | 'target_user_id'>({
	name: 'notes',
	columns: NOTE_COLUMNS,
	primaryKey: ['source_user_id', 'target_user_id'],
});
export const Relationships = defineTable<RelationshipRow, 'source_user_id' | 'target_user_id' | 'type'>({
	name: 'relationships',
	columns: RELATIONSHIP_COLUMNS,
	primaryKey: ['source_user_id', 'target_user_id', 'type'],
});
export const RelationshipsByTarget = defineTable<RelationshipRow, 'target_user_id' | 'source_user_id' | 'type'>({
	name: 'relationships_by_target',
	columns: RELATIONSHIP_COLUMNS,
	primaryKey: ['target_user_id', 'source_user_id', 'type'],
});
export const UserHarvests = defineTable<UserHarvestRow, 'user_id' | 'harvest_id'>({
	name: 'user_harvests',
	columns: USER_HARVEST_COLUMNS,
	primaryKey: ['user_id', 'harvest_id'],
});
export const Guilds = defineTable<GuildRow, 'guild_id'>({
	name: 'guilds',
	columns: GUILD_COLUMNS,
	primaryKey: ['guild_id'],
});
export const GuildDiscovery = defineTable<GuildDiscoveryRow, 'guild_id'>({
	name: 'guild_discovery',
	columns: GUILD_DISCOVERY_COLUMNS,
	primaryKey: ['guild_id'],
});
export const GuildDiscoveryByStatus = defineTable<
	GuildDiscoveryByStatusRow,
	'status' | 'applied_at' | 'guild_id',
	'status'
>({
	name: 'guild_discovery_by_status',
	columns: GUILD_DISCOVERY_BY_STATUS_COLUMNS,
	primaryKey: ['status', 'applied_at', 'guild_id'],
	partitionKey: ['status'],
});
export const GuildBans = defineTable<GuildBanRow, 'guild_id' | 'user_id'>({
	name: 'guild_bans',
	columns: GUILD_BAN_COLUMNS,
	primaryKey: ['guild_id', 'user_id'],
});
export const GuildBansByEmailHash = defineTable<GuildBanByEmailHashRow, 'guild_id' | 'email_hash'>({
	name: 'guild_bans_by_email_hash',
	columns: GUILD_BAN_BY_EMAIL_HASH_COLUMNS,
	primaryKey: ['guild_id', 'email_hash'],
	partitionKey: ['guild_id', 'email_hash'],
});
export const GuildBanIps = defineTable<GuildBanIpRow, 'guild_id' | 'user_id', 'guild_id'>({
	name: 'guild_ban_ips',
	columns: GUILD_BAN_IP_COLUMNS,
	primaryKey: ['guild_id', 'user_id'],
	partitionKey: ['guild_id'],
	defaultTtlSeconds: GUILD_BAN_IP_TTL_SECONDS,
});
export const GuildBansByUserId = defineTable<GuildBanByUserIdRow, 'user_id' | 'guild_id'>({
	name: 'guild_bans_by_user_id',
	columns: GUILD_BAN_BY_USER_ID_COLUMNS,
	primaryKey: ['user_id', 'guild_id'],
	partitionKey: ['user_id'],
});
export const GuildVisitsByUser = defineTable<GuildVisitRow, 'user_id' | 'guild_id', 'user_id'>({
	name: 'guild_visits_by_user',
	columns: GUILD_VISIT_COLUMNS,
	primaryKey: ['user_id', 'guild_id'],
	partitionKey: ['user_id'],
	defaultTtlSeconds: GUILD_VISIT_TTL_SECONDS,
});
export const GuildVisitsByGuild = defineTable<GuildVisitRow, 'guild_id' | 'user_id', 'guild_id'>({
	name: 'guild_visits_by_guild',
	columns: GUILD_VISIT_COLUMNS,
	primaryKey: ['guild_id', 'user_id'],
	partitionKey: ['guild_id'],
	defaultTtlSeconds: GUILD_VISIT_TTL_SECONDS,
});
export const GuildAuditLogs = defineTable<GuildAuditLogRow, 'guild_id' | 'log_id'>({
	name: 'guild_audit_logs_v2',
	columns: GUILD_AUDIT_LOG_COLUMNS,
	primaryKey: ['guild_id', 'log_id'],
	defaultTtlSeconds: seconds('45 days'),
});
export const GuildAuditLogsByUser = defineTable<GuildAuditLogRow, 'guild_id' | 'user_id' | 'log_id'>({
	name: 'guild_audit_logs_v2_by_user',
	columns: GUILD_AUDIT_LOG_COLUMNS,
	primaryKey: ['guild_id', 'user_id', 'log_id'],
	defaultTtlSeconds: seconds('45 days'),
});
export const GuildAuditLogsByAction = defineTable<GuildAuditLogRow, 'guild_id' | 'action_type' | 'log_id'>({
	name: 'guild_audit_logs_v2_by_action',
	columns: GUILD_AUDIT_LOG_COLUMNS,
	primaryKey: ['guild_id', 'action_type', 'log_id'],
	defaultTtlSeconds: seconds('45 days'),
});
export const GuildAuditLogsByUserAction = defineTable<
	GuildAuditLogRow,
	'guild_id' | 'user_id' | 'action_type' | 'log_id'
>({
	name: 'guild_audit_logs_v2_by_user_action',
	columns: GUILD_AUDIT_LOG_COLUMNS,
	primaryKey: ['guild_id', 'user_id', 'action_type', 'log_id'],
	defaultTtlSeconds: seconds('45 days'),
});
export const GuildMembershipMetadata = defineTable<GuildMembershipMetadataRow, 'guild_id' | 'user_id'>({
	name: 'guild_membership_metadata',
	columns: GUILD_MEMBERSHIP_METADATA_COLUMNS,
	primaryKey: ['guild_id', 'user_id'],
});
export const GuildMembersByUserId = defineTable<GuildMemberByUserIdRow, 'user_id' | 'guild_id'>({
	name: 'guild_members_by_user_id',
	columns: GUILD_MEMBER_BY_USER_ID_COLUMNS,
	primaryKey: ['user_id', 'guild_id'],
});
export const GuildEmojis = defineTable<GuildEmojiRow, 'guild_id' | 'emoji_id'>({
	name: 'guild_emojis',
	columns: GUILD_EMOJI_COLUMNS,
	primaryKey: ['guild_id', 'emoji_id'],
});
export const GuildEmojisByEmojiId = defineTable<GuildEmojiRow, 'emoji_id'>({
	name: 'guild_emojis_by_emoji_id',
	columns: GUILD_EMOJI_BY_EMOJI_ID_COLUMNS,
	primaryKey: ['emoji_id'],
});
export const GuildStickers = defineTable<GuildStickerRow, 'guild_id' | 'sticker_id'>({
	name: 'guild_stickers',
	columns: GUILD_STICKER_COLUMNS,
	primaryKey: ['guild_id', 'sticker_id'],
});
export const GuildStickersByStickerId = defineTable<GuildStickerRow, 'sticker_id'>({
	name: 'guild_stickers_by_sticker_id',
	columns: GUILD_STICKER_BY_STICKER_ID_COLUMNS,
	primaryKey: ['sticker_id'],
});
export const GuildSoundboardSounds = defineTable<GuildSoundboardSoundRow, 'guild_id' | 'sound_id'>({
	name: 'guild_soundboard_sounds',
	columns: GUILD_SOUNDBOARD_SOUND_COLUMNS,
	primaryKey: ['guild_id', 'sound_id'],
});
export const GuildSoundboardSoundsBySoundId = defineTable<GuildSoundboardSoundBySoundIdRow, 'sound_id'>({
	name: 'guild_soundboard_sounds_by_sound_id',
	columns: GUILD_SOUNDBOARD_SOUND_BY_SOUND_ID_COLUMNS,
	primaryKey: ['sound_id'],
});
export const GuildRoles = defineTable<GuildRoleRow, 'guild_id' | 'role_id'>({
	name: 'guild_roles',
	columns: GUILD_ROLE_COLUMNS,
	primaryKey: ['guild_id', 'role_id'],
});
export const GuildMembers = defineTable<GuildMemberRow, 'guild_id' | 'user_id'>({
	name: 'guild_members',
	columns: GUILD_MEMBER_COLUMNS,
	primaryKey: ['guild_id', 'user_id'],
});
export const Channels = defineTable<ChannelRow, 'channel_id' | 'soft_deleted'>({
	name: 'channels',
	columns: CHANNEL_COLUMNS,
	primaryKey: ['channel_id', 'soft_deleted'],
});
export const ChannelsByGuild = defineTable<ChannelsByGuildRow, 'guild_id' | 'channel_id'>({
	name: 'channels_by_guild_id',
	columns: CHANNELS_BY_GUILD_COLUMNS,
	primaryKey: ['guild_id', 'channel_id'],
});
export const ChannelState = defineTable<ChannelStateRow, 'channel_id'>({
	name: 'channel_state',
	columns: CHANNEL_STATE_COLUMNS,
	primaryKey: ['channel_id'],
});
export const ChannelPins = defineTable<ChannelPinRow, 'channel_id' | 'pinned_timestamp' | 'message_id'>({
	name: 'channel_pins',
	columns: CHANNEL_PIN_COLUMNS,
	primaryKey: ['channel_id', 'pinned_timestamp', 'message_id'],
});
export const ChannelMessageBuckets = defineTable<ChannelMessageBucketRow, 'channel_id' | 'bucket', 'channel_id'>({
	name: 'channel_message_buckets',
	columns: CHANNEL_MESSAGE_BUCKET_COLUMNS,
	primaryKey: ['channel_id', 'bucket'],
	partitionKey: ['channel_id'],
});
export const ChannelEmptyBuckets = defineTable<ChannelEmptyBucketRow, 'channel_id' | 'bucket', 'channel_id'>({
	name: 'channel_empty_buckets',
	columns: CHANNEL_EMPTY_BUCKET_COLUMNS,
	primaryKey: ['channel_id', 'bucket'],
	partitionKey: ['channel_id'],
});
export const PrivateChannels = defineTable<PrivateChannelRow, 'user_id' | 'channel_id'>({
	name: 'private_channels',
	columns: PRIVATE_CHANNEL_COLUMNS,
	primaryKey: ['user_id', 'channel_id'],
});
export const DmStates = defineTable<DmStateRow, 'hi_user_id' | 'lo_user_id' | 'channel_id'>({
	name: 'dm_states',
	columns: DM_STATE_COLUMNS,
	primaryKey: ['hi_user_id', 'lo_user_id', 'channel_id'],
});
export const ThreadState = defineTable<ThreadStateRow, 'thread_id'>({
	name: 'thread_state',
	columns: THREAD_STATE_COLUMNS,
	primaryKey: ['thread_id'],
	partitionKey: ['thread_id'],
});
export const ThreadStats = defineTable<ThreadStatsRow, 'thread_id'>({
	name: 'thread_stats',
	columns: THREAD_STATS_COLUMNS,
	primaryKey: ['thread_id'],
	partitionKey: ['thread_id'],
});
export const ThreadsByParent = defineTable<ThreadsByParentRow, 'parent_id' | 'thread_id', 'parent_id'>({
	name: 'threads_by_parent',
	columns: THREADS_BY_PARENT_COLUMNS,
	primaryKey: ['parent_id', 'thread_id'],
	partitionKey: ['parent_id'],
});
export const ActiveThreadsByGuild = defineTable<ActiveThreadsByGuildRow, 'guild_id' | 'thread_id', 'guild_id'>({
	name: 'active_threads_by_guild',
	columns: ACTIVE_THREADS_BY_GUILD_COLUMNS,
	primaryKey: ['guild_id', 'thread_id'],
	partitionKey: ['guild_id'],
});
export const ArchivedThreadsByParent = defineTable<
	ArchivedThreadsByParentRow,
	'parent_id' | 'is_private' | 'archive_timestamp' | 'thread_id',
	'parent_id' | 'is_private'
>({
	name: 'archived_threads_by_parent',
	columns: ARCHIVED_THREADS_BY_PARENT_COLUMNS,
	primaryKey: ['parent_id', 'is_private', 'archive_timestamp', 'thread_id'],
	partitionKey: ['parent_id', 'is_private'],
});
export const ThreadMembers = defineTable<ThreadMemberRow, 'thread_id' | 'user_id', 'thread_id'>({
	name: 'thread_members',
	columns: THREAD_MEMBER_COLUMNS,
	primaryKey: ['thread_id', 'user_id'],
	partitionKey: ['thread_id'],
});
export const ThreadMembersByUser = defineTable<
	ThreadMembersByUserRow,
	'user_id' | 'guild_id' | 'parent_id' | 'is_private' | 'thread_id',
	'user_id'
>({
	name: 'thread_members_by_user',
	columns: THREAD_MEMBERS_BY_USER_COLUMNS,
	primaryKey: ['user_id', 'guild_id', 'parent_id', 'is_private', 'thread_id'],
	partitionKey: ['user_id'],
});
export const ThreadParentConfig = defineTable<ThreadParentConfigRow, 'guild_id' | 'channel_id', 'guild_id'>({
	name: 'thread_parent_config',
	columns: THREAD_PARENT_CONFIG_COLUMNS,
	primaryKey: ['guild_id', 'channel_id'],
	partitionKey: ['guild_id'],
});
export const ForumPinnedThread = defineTable<ForumPinnedThreadRow, 'parent_id'>({
	name: 'forum_pinned_thread',
	columns: FORUM_PINNED_THREAD_COLUMNS,
	primaryKey: ['parent_id'],
	partitionKey: ['parent_id'],
});
export const ThreadOnlyChannelsByGuild = defineTable<
	ThreadOnlyChannelsByGuildRow,
	'guild_id' | 'channel_id',
	'guild_id'
>({
	name: 'thread_only_channels_by_guild',
	columns: THREAD_ONLY_CHANNELS_BY_GUILD_COLUMNS,
	primaryKey: ['guild_id', 'channel_id'],
	partitionKey: ['guild_id'],
});
export const GuildThreadState = defineTable<GuildThreadStateRow, 'guild_id'>({
	name: 'guild_thread_state',
	columns: GUILD_THREAD_STATE_COLUMNS,
	primaryKey: ['guild_id'],
	partitionKey: ['guild_id'],
});

interface PinnedDmRow {
	user_id: bigint;
	channel_id: bigint;
	sort_order: number;
}

const PINNED_DM_COLUMNS = ['user_id', 'channel_id', 'sort_order'] as const satisfies ReadonlyArray<keyof PinnedDmRow>;
export const PinnedDms = defineTable<PinnedDmRow, 'user_id' | 'channel_id'>({
	name: 'pinned_dms',
	columns: PINNED_DM_COLUMNS,
	primaryKey: ['user_id', 'channel_id'],
});

export const ReadStates = defineTable<ReadStateRow, 'user_id' | 'channel_id'>({
	name: 'read_states',
	columns: READ_STATE_COLUMNS,
	primaryKey: ['user_id', 'channel_id'],
});
export const Messages = defineTable<MessageRow, 'channel_id' | 'bucket' | 'message_id', 'channel_id' | 'bucket'>({
	name: 'messages',
	columns: MESSAGE_COLUMNS,
	primaryKey: ['channel_id', 'bucket', 'message_id'],
	partitionKey: ['channel_id', 'bucket'],
});
export const MessagesByAuthorV2 = defineTable<MessageByAuthorRow, 'author_id' | 'message_id'>({
	name: 'messages_by_author_id_v2',
	columns: MESSAGE_BY_AUTHOR_COLUMNS,
	primaryKey: ['author_id', 'message_id'],
});
export const RepliesByReferencedMessage = defineTable<
	ReplyByReferencedMessageRow,
	'channel_id' | 'referenced_message_id' | 'reply_id',
	'channel_id' | 'referenced_message_id'
>({
	name: 'replies_by_referenced_message',
	columns: REPLY_BY_REFERENCED_MESSAGE_COLUMNS,
	primaryKey: ['channel_id', 'referenced_message_id', 'reply_id'],
	partitionKey: ['channel_id', 'referenced_message_id'],
});
export const MessageReactions = defineTable<
	MessageReactionRow,
	'channel_id' | 'bucket' | 'message_id' | 'emoji_id' | 'emoji_name' | 'user_id',
	'channel_id' | 'bucket'
>({
	name: 'message_reactions',
	columns: MESSAGE_REACTION_COLUMNS,
	primaryKey: ['channel_id', 'bucket', 'message_id', 'emoji_id', 'emoji_name', 'user_id'],
	partitionKey: ['channel_id', 'bucket'],
});
export const MessageReactionCounts = defineTable<
	MessageReactionCountRow,
	'channel_id' | 'bucket' | 'message_id' | 'cutoff' | 'emoji_id' | 'emoji_name',
	'channel_id' | 'bucket'
>({
	name: 'message_reaction_counts',
	columns: MESSAGE_REACTION_COUNT_COLUMNS,
	primaryKey: ['channel_id', 'bucket', 'message_id', 'cutoff', 'emoji_id', 'emoji_name'],
	partitionKey: ['channel_id', 'bucket'],
});
export const MessageReactionCountState = defineTable<
	MessageReactionCountStateRow,
	'channel_id' | 'bucket' | 'message_id',
	'channel_id' | 'bucket'
>({
	name: 'message_reaction_count_state',
	columns: MESSAGE_REACTION_COUNT_STATE_COLUMNS,
	primaryKey: ['channel_id', 'bucket', 'message_id'],
	partitionKey: ['channel_id', 'bucket'],
});
export const MessageReactionEmojis = defineTable<
	MessageReactionEmojiRow,
	'channel_id' | 'bucket' | 'message_id' | 'emoji_id' | 'emoji_name',
	'channel_id' | 'bucket'
>({
	name: 'message_reaction_emojis',
	columns: MESSAGE_REACTION_EMOJI_COLUMNS,
	primaryKey: ['channel_id', 'bucket', 'message_id', 'emoji_id', 'emoji_name'],
	partitionKey: ['channel_id', 'bucket'],
});
export const MessagePollVotes = defineTable<
	MessagePollVoteRow,
	'channel_id' | 'bucket' | 'message_id' | 'answer_id' | 'user_id',
	'channel_id' | 'bucket'
>({
	name: 'message_poll_votes',
	columns: MESSAGE_POLL_VOTE_COLUMNS,
	primaryKey: ['channel_id', 'bucket', 'message_id', 'answer_id', 'user_id'],
	partitionKey: ['channel_id', 'bucket'],
});
export const MessagePollVoteCounts = defineTable<
	MessagePollVoteCountRow,
	'channel_id' | 'bucket' | 'message_id' | 'cutoff' | 'answer_id',
	'channel_id' | 'bucket'
>({
	name: 'message_poll_vote_counts',
	columns: MESSAGE_POLL_VOTE_COUNT_COLUMNS,
	primaryKey: ['channel_id', 'bucket', 'message_id', 'cutoff', 'answer_id'],
	partitionKey: ['channel_id', 'bucket'],
});
export const MessagePollState = defineTable<
	MessagePollStateRow,
	'channel_id' | 'bucket' | 'message_id',
	'channel_id' | 'bucket'
>({
	name: 'message_poll_state',
	columns: MESSAGE_POLL_STATE_COLUMNS,
	primaryKey: ['channel_id', 'bucket', 'message_id'],
	partitionKey: ['channel_id', 'bucket'],
});
export const PollVotesByUser = defineTable<PollVoteByUserRow, 'user_id' | 'channel_id' | 'message_id', 'user_id'>({
	name: 'poll_votes_by_user',
	columns: POLL_VOTE_BY_USER_COLUMNS,
	primaryKey: ['user_id', 'channel_id', 'message_id'],
	partitionKey: ['user_id'],
});
export const PollExpiries = defineTable<PollExpiryRow, 'minute_bucket' | 'expires_at' | 'message_id', 'minute_bucket'>({
	name: 'poll_expiries',
	columns: POLL_EXPIRY_COLUMNS,
	primaryKey: ['minute_bucket', 'expires_at', 'message_id'],
	partitionKey: ['minute_bucket'],
});
export const AttachmentLookup = defineTable<AttachmentLookupRow, 'channel_id' | 'attachment_id' | 'filename'>({
	name: 'attachment_lookup',
	columns: ATTACHMENT_LOOKUP_COLUMNS,
	primaryKey: ['channel_id', 'attachment_id', 'filename'],
});
export const RecentMentions = defineTable<RecentMentionRow, 'user_id' | 'message_id'>({
	name: 'recent_mentions',
	columns: RECENT_MENTION_COLUMNS,
	primaryKey: ['user_id', 'message_id'],
	defaultTtlSeconds: seconds('7 days'),
});

export interface MentionFanoutRow {
	guild_id: GuildID;
	message_id: bigint;
	channel_id: ChannelID | null;
	author_id: UserID | null;
	mention_everyone: boolean | null;
	mention_here: boolean | null;
	role_ids: Set<bigint> | null;
	user_ids: Set<bigint> | null;
	status: string | null;
	seq: bigint | null;
	start_cursor: bigint | null;
	wrapped: boolean | null;
	audience: number | null;
	chunk_ends: Array<bigint> | null;
	snapshot_cursor: bigint | null;
	rows_written: bigint | null;
	ring_cursor: bigint | null;
	live_from: bigint | null;
	created_at: Date | null;
	updated_at: Date | null;
}

const MENTION_FANOUT_COLUMNS = [
	'guild_id',
	'message_id',
	'channel_id',
	'author_id',
	'mention_everyone',
	'mention_here',
	'role_ids',
	'user_ids',
	'status',
	'seq',
	'start_cursor',
	'wrapped',
	'audience',
	'chunk_ends',
	'snapshot_cursor',
	'rows_written',
	'ring_cursor',
	'live_from',
	'created_at',
	'updated_at',
] as const satisfies ReadonlyArray<keyof MentionFanoutRow>;
export const MentionFanouts = defineTable<MentionFanoutRow, 'guild_id' | 'message_id', 'guild_id'>({
	name: 'mention_fanouts',
	columns: MENTION_FANOUT_COLUMNS,
	primaryKey: ['guild_id', 'message_id'],
	partitionKey: ['guild_id'],
	defaultTtlSeconds: seconds('8 days'),
});

export interface MentionFanoutAudienceRow {
	guild_id: GuildID;
	message_id: bigint;
	chunk: number;
	packed: Buffer | null;
}

const MENTION_FANOUT_AUDIENCE_COLUMNS = ['guild_id', 'message_id', 'chunk', 'packed'] as const satisfies ReadonlyArray<
	keyof MentionFanoutAudienceRow
>;
export const MentionFanoutAudience = defineTable<
	MentionFanoutAudienceRow,
	'guild_id' | 'message_id' | 'chunk',
	'guild_id' | 'message_id' | 'chunk'
>({
	name: 'mention_fanout_audience',
	columns: MENTION_FANOUT_AUDIENCE_COLUMNS,
	primaryKey: ['guild_id', 'message_id', 'chunk'],
	partitionKey: ['guild_id', 'message_id', 'chunk'],
	defaultTtlSeconds: seconds('8 days'),
});

export interface MentionFanoutGuildRow {
	bucket: number;
	guild_id: GuildID;
	updated_at: Date | null;
}

const MENTION_FANOUT_GUILD_COLUMNS = ['bucket', 'guild_id', 'updated_at'] as const satisfies ReadonlyArray<
	keyof MentionFanoutGuildRow
>;
export const MentionFanoutGuilds = defineTable<MentionFanoutGuildRow, 'bucket' | 'guild_id', 'bucket'>({
	name: 'mention_fanout_guilds',
	columns: MENTION_FANOUT_GUILD_COLUMNS,
	primaryKey: ['bucket', 'guild_id'],
	partitionKey: ['bucket'],
	defaultTtlSeconds: seconds('3 days'),
});
export const SavedMessages = defineTable<SavedMessageRow, 'user_id' | 'message_id'>({
	name: 'saved_messages',
	columns: SAVED_MESSAGE_COLUMNS,
	primaryKey: ['user_id', 'message_id'],
});
export const SavedMessageItems = defineTable<
	SavedMessageItemRow,
	'user_id' | 'bucket' | 'item_id',
	'user_id' | 'bucket'
>({
	name: 'saved_message_items',
	columns: SAVED_MESSAGE_ITEM_COLUMNS,
	primaryKey: ['user_id', 'bucket', 'item_id'],
	partitionKey: ['user_id', 'bucket'],
});
export const SavedMessageItemBuckets = defineTable<SavedMessageItemBucketRow, 'user_id' | 'bucket', 'user_id'>({
	name: 'saved_message_item_buckets',
	columns: SAVED_MESSAGE_ITEM_BUCKET_COLUMNS,
	primaryKey: ['user_id', 'bucket'],
	partitionKey: ['user_id'],
});
export const SavedMessageSnapshots = defineTable<SavedMessageSnapshotRow, 'user_id' | 'item_id'>({
	name: 'saved_message_snapshots',
	columns: SAVED_MESSAGE_SNAPSHOT_COLUMNS,
	primaryKey: ['user_id', 'item_id'],
});
export const PushSubscriptions = defineTable<PushSubscriptionRow, 'user_id' | 'subscription_id'>({
	name: 'push_subscriptions',
	columns: PUSH_SUBSCRIPTION_COLUMNS,
	primaryKey: ['user_id', 'subscription_id'],
	defaultTtlSeconds: seconds('90 days'),
});
export const Payments = defineTable<PaymentRow, 'checkout_session_id'>({
	name: 'payments',
	columns: PAYMENT_COLUMNS,
	primaryKey: ['checkout_session_id'],
});
export const PaymentsByPaymentIntent = defineTable<PaymentByPaymentIntentRow, 'payment_intent_id'>({
	name: 'payments_by_payment_intent',
	columns: PAYMENT_BY_PAYMENT_INTENT_COLUMNS,
	primaryKey: ['payment_intent_id'],
});
export const PaymentsBySubscription = defineTable<PaymentBySubscriptionRow, 'subscription_id'>({
	name: 'payments_by_subscription',
	columns: PAYMENT_BY_SUBSCRIPTION_COLUMNS,
	primaryKey: ['subscription_id'],
});
export const PaymentsByUser = defineTable<PaymentByUserRow, 'user_id' | 'created_at'>({
	name: 'payments_by_user',
	columns: PAYMENT_BY_USER_COLUMNS,
	primaryKey: ['user_id', 'created_at'],
});
export const GiftCodes = defineTable<GiftCodeRow, 'code'>({
	name: 'gift_codes',
	columns: GIFT_CODE_COLUMNS,
	primaryKey: ['code'],
});
export const GiftCodesByCreator = defineTable<GiftCodeByCreatorRow, 'created_by_user_id' | 'code'>({
	name: 'gift_codes_by_creator',
	columns: GIFT_CODE_BY_CREATOR_COLUMNS,
	primaryKey: ['created_by_user_id', 'code'],
});
export const GiftCodesByPaymentIntent = defineTable<
	GiftCodeByPaymentIntentRow,
	'stripe_payment_intent_id' | 'code',
	'stripe_payment_intent_id'
>({
	name: 'gift_codes_by_payment_intent',
	columns: GIFT_CODE_BY_PAYMENT_INTENT_COLUMNS,
	primaryKey: ['stripe_payment_intent_id', 'code'],
	partitionKey: ['stripe_payment_intent_id'],
});
export const GiftCodesByLinkCode = defineTable<GiftCodeByLinkCodeRow, 'link_code'>({
	name: 'gift_codes_by_link_code',
	columns: GIFT_CODE_BY_LINK_CODE_COLUMNS,
	primaryKey: ['link_code'],
});
export const GiftCodesByRedeemer = defineTable<GiftCodeByRedeemerRow, 'redeemed_by_user_id' | 'code'>({
	name: 'gift_codes_by_redeemer',
	columns: GIFT_CODE_BY_REDEEMER_COLUMNS,
	primaryKey: ['redeemed_by_user_id', 'code'],
});
export const AdminArchivesBySubject = defineTable<AdminArchiveRow, 'subject_type' | 'subject_id' | 'archive_id'>({
	name: 'admin_archives_by_subject',
	columns: ADMIN_ARCHIVE_COLUMNS,
	primaryKey: ['subject_type', 'subject_id', 'archive_id'],
});
export const AdminArchivesByRequester = defineTable<AdminArchiveIndexRow, 'requested_by' | 'archive_id'>({
	name: 'admin_archives_by_requester',
	columns: ADMIN_ARCHIVE_INDEX_COLUMNS,
	primaryKey: ['requested_by', 'archive_id'],
});
export const AdminArchivesByType = defineTable<AdminArchiveIndexRow, 'subject_type' | 'archive_id'>({
	name: 'admin_archives_by_type',
	columns: ADMIN_ARCHIVE_INDEX_COLUMNS,
	primaryKey: ['subject_type', 'archive_id'],
});
export const AdminAuditLogs = defineTable<AdminAuditLogRow, 'log_id'>({
	name: 'admin_audit_logs',
	columns: ADMIN_AUDIT_LOG_COLUMNS,
	primaryKey: ['log_id'],
});
export const AdminApiKeys = defineTable<AdminApiKeyRow, 'key_id'>({
	name: 'admin_api_keys',
	columns: ADMIN_API_KEY_COLUMNS,
	primaryKey: ['key_id'],
});
export const AdminApiKeysByCreator = defineTable<AdminApiKeyByCreatorRow, 'created_by_user_id' | 'key_id'>({
	name: 'admin_api_keys_by_creator',
	columns: ADMIN_API_KEY_BY_CREATOR_COLUMNS,
	primaryKey: ['created_by_user_id', 'key_id'],
	partitionKey: ['created_by_user_id'],
});
export const EnforcementDecisions = defineTable<EnforcementDecisionRow, 'decision_id'>({
	name: 'enforcement_decisions',
	columns: ENFORCEMENT_DECISION_COLUMNS,
	primaryKey: ['decision_id'],
});
export const EnforcementDecisionsBySubject = defineTable<
	EnforcementDecisionBySubjectRow,
	'subject_type' | 'subject_id' | 'decision_id',
	'subject_type' | 'subject_id'
>({
	name: 'enforcement_decisions_by_subject',
	columns: ENFORCEMENT_DECISION_BY_SUBJECT_COLUMNS,
	primaryKey: ['subject_type', 'subject_id', 'decision_id'],
	partitionKey: ['subject_type', 'subject_id'],
});
export const EnforcementDecisionEvidence = defineTable<EnforcementDecisionEvidenceRow, 'decision_id'>({
	name: 'enforcement_decision_evidence',
	columns: ENFORCEMENT_DECISION_EVIDENCE_COLUMNS,
	primaryKey: ['decision_id'],
	defaultTtlSeconds: seconds('365 days'),
});
export const EnforcementDecisionNotes = defineTable<
	EnforcementDecisionNoteRow,
	'decision_id' | 'note_id',
	'decision_id'
>({
	name: 'enforcement_decision_notes',
	columns: ENFORCEMENT_DECISION_NOTE_COLUMNS,
	primaryKey: ['decision_id', 'note_id'],
	partitionKey: ['decision_id'],
	defaultTtlSeconds: seconds('365 days'),
});
export const EnforcementReviewQueue = defineTable<EnforcementReviewQueueRow, 'bucket' | 'decision_id', 'bucket'>({
	name: 'enforcement_review_queue',
	columns: ENFORCEMENT_REVIEW_QUEUE_COLUMNS,
	primaryKey: ['bucket', 'decision_id'],
	partitionKey: ['bucket'],
});
export const BannedIps = defineTable<BannedIpRow, 'ip'>({
	name: 'banned_ips',
	columns: BANNED_IP_COLUMNS,
	primaryKey: ['ip'],
});
export const BannedEmails = defineTable<BannedEmailRow, 'email_lower'>({
	name: 'banned_emails',
	columns: BANNED_EMAIL_COLUMNS,
	primaryKey: ['email_lower'],
});
export const BannedEmailHashes = defineTable<BannedEmailHashRow, 'email_hash'>({
	name: 'banned_email_hashes',
	columns: BANNED_EMAIL_HASH_COLUMNS,
	primaryKey: ['email_hash'],
	defaultTtlSeconds: BANNED_EMAIL_HASH_TTL_SECONDS,
});
export const BlocklistEntries = defineTable<BlocklistEntryRow, 'list_type' | 'value' | 'source', 'list_type'>({
	name: 'blocklist_entries',
	columns: BLOCKLIST_ENTRY_COLUMNS,
	primaryKey: ['list_type', 'value', 'source'],
	partitionKey: ['list_type'],
});
export const IpBlockExemptEmails = defineTable<IpBlockExemptEmailRow, 'email_lower'>({
	name: 'ip_block_exempt_emails',
	columns: IP_BLOCK_EXEMPT_EMAIL_COLUMNS,
	primaryKey: ['email_lower'],
});
export const BannedPhrases = defineTable<BannedPhraseRow, 'phrase'>({
	name: 'banned_phrases',
	columns: BANNED_PHRASE_COLUMNS,
	primaryKey: ['phrase'],
});
export const BannedUrls = defineTable<BannedUrlRow, 'url_canonical'>({
	name: 'banned_urls',
	columns: BANNED_URL_COLUMNS,
	primaryKey: ['url_canonical'],
});
export const BannedUrlDomains = defineTable<BannedUrlDomainRow, 'domain'>({
	name: 'banned_url_domains',
	columns: BANNED_URL_DOMAIN_COLUMNS,
	primaryKey: ['domain'],
});
export const BannedFileShas = defineTable<BannedFileShaRow, 'sha256_hex'>({
	name: 'banned_file_shas',
	columns: BANNED_FILE_SHA_COLUMNS,
	primaryKey: ['sha256_hex'],
});
export const BannedAvatarHashes = defineTable<BannedAvatarHashRow, 'hash_short'>({
	name: 'banned_avatar_hashes',
	columns: BANNED_AVATAR_HASH_COLUMNS,
	primaryKey: ['hash_short'],
});
export const BannedProfileSubstrings = defineTable<BannedProfileSubstringRow, 'scope' | 'substring'>({
	name: 'banned_profile_substrings',
	columns: BANNED_PROFILE_SUBSTRING_COLUMNS,
	primaryKey: ['scope', 'substring'],
});
export const IARSubmissions = defineTable<IARSubmissionRow, 'report_id'>({
	name: 'iar_submissions',
	columns: IAR_SUBMISSION_COLUMNS,
	primaryKey: ['report_id'],
});
export const IARReportNotes = defineTable<IARReportNoteRow, 'report_id' | 'note_id', 'report_id'>({
	name: 'iar_report_notes',
	columns: IAR_REPORT_NOTE_COLUMNS,
	primaryKey: ['report_id', 'note_id'],
	partitionKey: ['report_id'],
});
export const MessageReportSubmissionsByReporter = defineTable<
	MessageReportSubmissionByReporterRow,
	'reporter_id' | 'channel_id' | 'message_id',
	'reporter_id'
>({
	name: 'message_report_submissions_by_reporter',
	columns: MESSAGE_REPORT_SUBMISSION_BY_REPORTER_COLUMNS,
	primaryKey: ['reporter_id', 'channel_id', 'message_id'],
	partitionKey: ['reporter_id'],
	defaultTtlSeconds: seconds('365 days'),
});
export const UserReportSubmissionsByReporter = defineTable<
	UserReportSubmissionByReporterRow,
	'reporter_id' | 'reported_user_id',
	'reporter_id'
>({
	name: 'user_report_submissions_by_reporter',
	columns: USER_REPORT_SUBMISSION_BY_REPORTER_COLUMNS,
	primaryKey: ['reporter_id', 'reported_user_id'],
	partitionKey: ['reporter_id'],
	defaultTtlSeconds: seconds('24 hours'),
});
export const GuildReportSubmissionsByReporter = defineTable<
	GuildReportSubmissionByReporterRow,
	'reporter_id' | 'reported_guild_id',
	'reporter_id'
>({
	name: 'guild_report_submissions_by_reporter',
	columns: GUILD_REPORT_SUBMISSION_BY_REPORTER_COLUMNS,
	primaryKey: ['reporter_id', 'reported_guild_id'],
	partitionKey: ['reporter_id'],
	defaultTtlSeconds: seconds('24 hours'),
});
export const DSAReportEmailVerifications = defineTable<DSAReportEmailVerificationRow, 'email_lower'>({
	name: 'dsa_report_email_verifications',
	columns: DSA_REPORT_EMAIL_VERIFICATION_COLUMNS,
	primaryKey: ['email_lower'],
	defaultTtlSeconds: seconds('10 minutes'),
});
export const DSAReportTickets = defineTable<DSAReportTicketRow, 'ticket'>({
	name: 'dsa_report_tickets',
	columns: DSA_REPORT_TICKET_COLUMNS,
	primaryKey: ['ticket'],
	defaultTtlSeconds: seconds('1 hour'),
});
export const EmailVerificationTokens = defineTable<EmailVerificationTokenRow, 'token_' | 'user_id'>({
	name: 'email_verification_tokens',
	columns: EMAIL_VERIFICATION_TOKEN_COLUMNS,
	primaryKey: ['token_', 'user_id'],
	defaultTtlSeconds: seconds('24 hours'),
});
export const PasswordResetTokens = defineTable<PasswordResetTokenRow, 'token_' | 'user_id'>({
	name: 'password_reset_tokens',
	columns: PASSWORD_RESET_TOKEN_COLUMNS,
	primaryKey: ['token_', 'user_id'],
	defaultTtlSeconds: seconds('24 hours'),
});
export const PasswordResetTokensByUserId = defineTable<
	{
		user_id: UserID;
		token_: PasswordResetToken;
	},
	'user_id' | 'token_'
>({
	name: 'password_reset_tokens_by_user_id',
	columns: ['user_id', 'token_'],
	primaryKey: ['user_id', 'token_'],
	defaultTtlSeconds: seconds('24 hours'),
});
export const EmailRevertTokens = defineTable<EmailRevertTokenRow, 'token_' | 'user_id'>({
	name: 'email_revert_tokens',
	columns: EMAIL_REVERT_TOKEN_COLUMNS,
	primaryKey: ['token_', 'user_id'],
	defaultTtlSeconds: seconds('48 hours'),
});
export const AuthSessions = defineTable<AuthSessionRow, 'session_id_hash'>({
	name: 'auth_sessions',
	columns: AUTH_SESSION_COLUMNS,
	primaryKey: ['session_id_hash'],
});
export const AuthSessionsByUserId = defineTable<
	{
		user_id: UserID;
		session_id_hash: Buffer;
	},
	'user_id' | 'session_id_hash'
>({
	name: 'auth_sessions_by_user_id',
	columns: ['user_id', 'session_id_hash'],
	primaryKey: ['user_id', 'session_id_hash'],
});
export const AuthSessionsByAppChannel = defineTable<
	AuthSessionByAppChannelRow,
	'app_platform' | 'app_release_channel' | 'session_id_hash',
	'app_platform' | 'app_release_channel'
>({
	name: 'auth_sessions_by_app_channel',
	columns: AUTH_SESSION_BY_APP_CHANNEL_COLUMNS,
	primaryKey: ['app_platform', 'app_release_channel', 'session_id_hash'],
	partitionKey: ['app_platform', 'app_release_channel'],
});
export const AuthSessionTombstones = defineTable<AuthSessionTombstoneRow, 'user_id' | 'session_id_hash'>({
	name: 'auth_session_tombstones',
	columns: AUTH_SESSION_TOMBSTONE_COLUMNS,
	primaryKey: ['user_id', 'session_id_hash'],
	defaultTtlSeconds: seconds('30 days'),
});
export const MfaBackupCodes = defineTable<MfaBackupCodeRow, 'user_id' | 'code'>({
	name: 'mfa_backup_codes',
	columns: MFA_BACKUP_CODE_COLUMNS,
	primaryKey: ['user_id', 'code'],
});
export const UserRecoveryKits = defineTable<UserRecoveryKitRow, 'user_id'>({
	name: 'user_recovery_kits',
	columns: USER_RECOVERY_KIT_COLUMNS,
	primaryKey: ['user_id'],
});
export const WebAuthnCredentials = defineTable<WebAuthnCredentialRow, 'user_id' | 'credential_id'>({
	name: 'webauthn_credentials',
	columns: WEBAUTHN_CREDENTIAL_COLUMNS,
	primaryKey: ['user_id', 'credential_id'],
});
export const WebAuthnCredentialLookup = defineTable<
	{
		credential_id: string;
		user_id: UserID;
	},
	'credential_id'
>({
	name: 'webauthn_credential_lookup',
	columns: ['credential_id', 'user_id'],
	primaryKey: ['credential_id'],
});
export const IpAuthorizationTokens = defineTable<IpAuthorizationTokenRow, 'token_' | 'user_id'>({
	name: 'ip_authorization_tokens',
	columns: IP_AUTHORIZATION_TOKEN_COLUMNS,
	primaryKey: ['token_', 'user_id'],
	defaultTtlSeconds: seconds('30 minutes'),
});
export const AuthorizedNetworks = defineTable<AuthorizedNetworkRow, 'user_id' | 'network_hash', 'user_id'>({
	name: 'authorized_networks_v1',
	columns: AUTHORIZED_NETWORK_COLUMNS,
	primaryKey: ['user_id', 'network_hash'],
	partitionKey: ['user_id'],
	defaultTtlSeconds: seconds('90 days'),
});
export const PasswordChangeTickets = defineTable<PasswordChangeTicketRow, 'ticket'>({
	name: 'password_change_tickets',
	columns: PASSWORD_CHANGE_TICKET_COLUMNS,
	primaryKey: ['ticket'],
});
export const EmailChangeTickets = defineTable<EmailChangeTicketRow, 'ticket'>({
	name: 'email_change_tickets',
	columns: EMAIL_CHANGE_TICKET_COLUMNS,
	primaryKey: ['ticket'],
});
export const EmailChangeTokens = defineTable<EmailChangeTokenRow, 'token_'>({
	name: 'email_change_tokens',
	columns: EMAIL_CHANGE_TOKEN_COLUMNS,
	primaryKey: ['token_'],
});

interface AttachmentDecayByExpiryRow {
	expiry_bucket: number;
	expires_at: Date;
	attachment_id: AttachmentID;
	channel_id: ChannelID;
	message_id: bigint;
}

const ATTACHMENT_DECAY_BY_EXPIRY_COLUMNS = [
	'expiry_bucket',
	'expires_at',
	'attachment_id',
	'channel_id',
	'message_id',
] as const satisfies ReadonlyArray<keyof AttachmentDecayByExpiryRow>;
export const AttachmentDecayById = defineTable<AttachmentDecayRow, 'attachment_id'>({
	name: 'attachment_decay_by_id',
	columns: ATTACHMENT_DECAY_COLUMNS,
	primaryKey: ['attachment_id'],
});
export const AttachmentDecayByExpiry = defineTable<
	AttachmentDecayByExpiryRow,
	'expiry_bucket' | 'expires_at' | 'attachment_id'
>({
	name: 'attachment_decay_by_expiry',
	columns: ATTACHMENT_DECAY_BY_EXPIRY_COLUMNS,
	primaryKey: ['expiry_bucket', 'expires_at', 'attachment_id'],
});

interface FavoriteMemesByMemeIdRow {
	meme_id: MemeID;
	user_id: UserID;
}

const FAVORITE_MEMES_BY_MEME_ID_COLUMNS = ['meme_id', 'user_id'] as const satisfies ReadonlyArray<
	keyof FavoriteMemesByMemeIdRow
>;
export const FavoriteMemes = defineTable<FavoriteMemeRow, 'user_id' | 'meme_id'>({
	name: 'favorite_memes',
	columns: FAVORITE_MEME_COLUMNS,
	primaryKey: ['user_id', 'meme_id'],
});
export const FavoriteItems = defineTable<FavoriteItemRow, 'user_id' | 'bucket' | 'item_id', 'user_id' | 'bucket'>({
	name: 'favorite_items',
	columns: FAVORITE_ITEM_COLUMNS,
	primaryKey: ['user_id', 'bucket', 'item_id'],
	partitionKey: ['user_id', 'bucket'],
});
export const FavoritesBuckets = defineTable<FavoritesBucketRow, 'user_id' | 'bucket', 'user_id'>({
	name: 'favorites_buckets',
	columns: FAVORITES_BUCKET_COLUMNS,
	primaryKey: ['user_id', 'bucket'],
	partitionKey: ['user_id'],
});
export const FavoritesKeys = defineTable<FavoritesKeyRow, 'user_id' | 'dedupe_key'>({
	name: 'favorites_keys',
	columns: FAVORITES_KEY_COLUMNS,
	primaryKey: ['user_id', 'dedupe_key'],
});
export const FavoritesFiles = defineTable<FavoritesFileRow, 'user_id' | 'attachment_id'>({
	name: 'favorites_files',
	columns: FAVORITES_FILE_COLUMNS,
	primaryKey: ['user_id', 'attachment_id'],
});
export const FavoritesSources = defineTable<
	FavoritesSourceRow,
	'attachment_id' | 'user_id' | 'item_id',
	'attachment_id'
>({
	name: 'favorites_sources',
	columns: FAVORITES_SOURCE_COLUMNS,
	primaryKey: ['attachment_id', 'user_id', 'item_id'],
	partitionKey: ['attachment_id'],
});
export const FavoritesState = defineTable<FavoritesStateRow, 'user_id'>({
	name: 'favorites_state',
	columns: FAVORITES_STATE_COLUMNS,
	primaryKey: ['user_id'],
});
export const FavoriteMemesByMemeId = defineTable<FavoriteMemesByMemeIdRow, 'meme_id' | 'user_id'>({
	name: 'favorite_memes_by_meme_id',
	columns: FAVORITE_MEMES_BY_MEME_ID_COLUMNS,
	primaryKey: ['meme_id', 'user_id'],
});

interface InvitesByChannelRow {
	channel_id: ChannelID;
	code: string;
}

interface InvitesByGuildRow {
	guild_id: GuildID;
	code: string;
}

const INVITES_BY_CHANNEL_COLUMNS = ['channel_id', 'code'] as const satisfies ReadonlyArray<keyof InvitesByChannelRow>;
const INVITES_BY_GUILD_COLUMNS = ['guild_id', 'code'] as const satisfies ReadonlyArray<keyof InvitesByGuildRow>;
export const Invites = defineTable<InviteRow, 'code'>({
	name: 'invites',
	columns: INVITE_COLUMNS,
	primaryKey: ['code'],
});
export const InvitesByChannel = defineTable<InvitesByChannelRow, 'channel_id' | 'code'>({
	name: 'invites_by_channel_id',
	columns: INVITES_BY_CHANNEL_COLUMNS,
	primaryKey: ['channel_id', 'code'],
});
export const InvitesByGuild = defineTable<InvitesByGuildRow, 'guild_id' | 'code'>({
	name: 'invites_by_guild_id',
	columns: INVITES_BY_GUILD_COLUMNS,
	primaryKey: ['guild_id', 'code'],
});
const APPLICATIONS_BY_OWNER_COLUMNS = ['owner_user_id', 'application_id'] as const satisfies ReadonlyArray<
	keyof ApplicationByOwnerRow
>;
export const Applications = defineTable<ApplicationRow, 'application_id'>({
	name: 'applications',
	columns: APPLICATION_COLUMNS,
	primaryKey: ['application_id'],
});
export const ApplicationsByOwner = defineTable<ApplicationByOwnerRow, 'owner_user_id' | 'application_id'>({
	name: 'applications_by_owner',
	columns: APPLICATIONS_BY_OWNER_COLUMNS,
	primaryKey: ['owner_user_id', 'application_id'],
});
const OAUTH2_ACCESS_TOKENS_BY_USER_COLUMNS = ['user_id', 'token_'] as const satisfies ReadonlyArray<
	keyof OAuth2AccessTokenByUserRow
>;
const OAUTH2_REFRESH_TOKENS_BY_USER_COLUMNS = ['user_id', 'token_'] as const satisfies ReadonlyArray<
	keyof OAuth2RefreshTokenByUserRow
>;
export const OAuth2AuthorizationCodes = defineTable<OAuth2AuthorizationCodeRow, 'code'>({
	name: 'oauth2_authorization_codes',
	columns: OAUTH2_AUTHORIZATION_CODE_COLUMNS,
	primaryKey: ['code'],
	defaultTtlSeconds: seconds('10 minutes'),
});
export const OAuth2AccessTokens = defineTable<OAuth2AccessTokenRow, 'token_'>({
	name: 'oauth2_access_tokens',
	columns: OAUTH2_ACCESS_TOKEN_COLUMNS,
	primaryKey: ['token_'],
	defaultTtlSeconds: seconds('7 days'),
});
export const OAuth2AccessTokensByUser = defineTable<OAuth2AccessTokenByUserRow, 'user_id' | 'token_'>({
	name: 'oauth2_access_tokens_by_user',
	columns: OAUTH2_ACCESS_TOKENS_BY_USER_COLUMNS,
	primaryKey: ['user_id', 'token_'],
	defaultTtlSeconds: seconds('7 days'),
});
export const OAuth2RefreshTokens = defineTable<OAuth2RefreshTokenRow, 'token_'>({
	name: 'oauth2_refresh_tokens',
	columns: OAUTH2_REFRESH_TOKEN_COLUMNS,
	primaryKey: ['token_'],
	defaultTtlSeconds: seconds('30 days'),
});
export const OAuth2RefreshTokensByUser = defineTable<OAuth2RefreshTokenByUserRow, 'user_id' | 'token_'>({
	name: 'oauth2_refresh_tokens_by_user',
	columns: OAUTH2_REFRESH_TOKENS_BY_USER_COLUMNS,
	primaryKey: ['user_id', 'token_'],
	defaultTtlSeconds: seconds('30 days'),
});

interface WebhooksByChannelRow {
	channel_id: ChannelID;
	webhook_id: bigint;
}

interface WebhooksByGuildRow {
	guild_id: GuildID;
	webhook_id: bigint;
}

const WEBHOOKS_BY_CHANNEL_COLUMNS = ['channel_id', 'webhook_id'] as const satisfies ReadonlyArray<
	keyof WebhooksByChannelRow
>;
const WEBHOOKS_BY_GUILD_COLUMNS = ['guild_id', 'webhook_id'] as const satisfies ReadonlyArray<keyof WebhooksByGuildRow>;
export const Webhooks = defineTable<WebhookRow, 'webhook_id' | 'webhook_token'>({
	name: 'webhooks',
	columns: WEBHOOK_COLUMNS,
	primaryKey: ['webhook_id', 'webhook_token'],
});
export const WebhooksByChannel = defineTable<WebhooksByChannelRow, 'channel_id' | 'webhook_id'>({
	name: 'webhooks_by_channel_id',
	columns: WEBHOOKS_BY_CHANNEL_COLUMNS,
	primaryKey: ['channel_id', 'webhook_id'],
});
export const WebhooksByGuild = defineTable<WebhooksByGuildRow, 'guild_id' | 'webhook_id'>({
	name: 'webhooks_by_guild_id',
	columns: WEBHOOKS_BY_GUILD_COLUMNS,
	primaryKey: ['guild_id', 'webhook_id'],
});
export const WebhooksBySourceChannel = defineTable<
	WebhooksBySourceChannelRow,
	'source_channel_id' | 'webhook_id',
	'source_channel_id'
>({
	name: 'webhooks_by_source_channel_id',
	columns: WEBHOOKS_BY_SOURCE_CHANNEL_COLUMNS,
	primaryKey: ['source_channel_id', 'webhook_id'],
	partitionKey: ['source_channel_id'],
});
export const CrosspostedMessages = defineTable<
	CrosspostedMessageRow,
	'source_message_id' | 'webhook_id',
	'source_message_id'
>({
	name: 'crossposted_messages',
	columns: CROSSPOSTED_MESSAGE_COLUMNS,
	primaryKey: ['source_message_id', 'webhook_id'],
	partitionKey: ['source_message_id'],
});
export const CrosspostSourcesByChannel = defineTable<
	CrosspostSourceByChannelRow,
	'source_channel_id' | 'source_message_id',
	'source_channel_id'
>({
	name: 'crosspost_sources_by_channel',
	columns: CROSSPOST_SOURCE_BY_CHANNEL_COLUMNS,
	primaryKey: ['source_channel_id', 'source_message_id'],
	partitionKey: ['source_channel_id'],
});
export const InstanceConfiguration = defineTable<InstanceConfigurationRow, 'key'>({
	name: 'instance_configuration',
	columns: INSTANCE_CONFIGURATION_COLUMNS,
	primaryKey: ['key'],
});
export const PremiumSources = defineTable<PremiumSourceRow, 'user_id' | 'source', 'user_id'>({
	name: 'premium_sources',
	columns: PREMIUM_SOURCE_COLUMNS,
	primaryKey: ['user_id', 'source'],
	partitionKey: ['user_id'],
});
export const UserBadgeSources = defineTable<UserBadgeSourceRow, 'user_id' | 'source' | 'badge_id', 'user_id'>({
	name: 'user_badge_sources',
	columns: USER_BADGE_SOURCE_COLUMNS,
	primaryKey: ['user_id', 'source', 'badge_id'],
	partitionKey: ['user_id'],
});
export const UserExtensionData = defineTable<UserExtensionDataRow, 'user_id' | 'extension', 'user_id'>({
	name: 'user_extension_data',
	columns: USER_EXTENSION_DATA_COLUMNS,
	primaryKey: ['user_id', 'extension'],
	partitionKey: ['user_id'],
});
export const CustomBadges = defineTable<CustomBadgeRow, 'badge_id'>({
	name: 'custom_badges',
	columns: CUSTOM_BADGE_COLUMNS,
	primaryKey: ['badge_id'],
});
export const CustomBadgesByPosition = defineTable<CustomBadgeRow, 'type' | 'position', 'type'>({
	name: 'custom_badges_by_position',
	columns: CUSTOM_BADGE_COLUMNS,
	primaryKey: ['type', 'position'],
	partitionKey: ['type'],
});
export const JobsById = defineTable<JobByIdRow, 'job_id'>({
	name: 'jobs_by_id',
	columns: JOB_BY_ID_COLUMNS,
	primaryKey: ['job_id'],
	defaultTtlSeconds: seconds('90 days'),
});
export const JobsByDayBucket = defineTable<JobByDayBucketRow, 'bucket_day' | 'created_at' | 'job_id'>({
	name: 'jobs_by_day_bucket',
	columns: JOB_BY_DAY_BUCKET_COLUMNS,
	primaryKey: ['bucket_day', 'created_at', 'job_id'],
	partitionKey: ['bucket_day'],
	defaultTtlSeconds: seconds('90 days'),
});
export const JobsActive = defineTable<JobActiveRow, 'job_id'>({
	name: 'jobs_active',
	columns: JOB_ACTIVE_COLUMNS,
	primaryKey: ['job_id'],
});
export const AttachmentUploadTracesByKey = defineTable<AttachmentUploadTraceByKeyRow, 'upload_key'>({
	name: 'attachment_upload_traces_by_key',
	columns: ATTACHMENT_UPLOAD_TRACE_BY_KEY_COLUMNS,
	primaryKey: ['upload_key'],
	defaultTtlSeconds: seconds('30 days'),
});
export const AttachmentUploadTracesByAttachment = defineTable<AttachmentUploadTraceByAttachmentRow, 'attachment_id'>({
	name: 'attachment_upload_traces_by_attachment',
	columns: ATTACHMENT_UPLOAD_TRACE_BY_ATTACHMENT_COLUMNS,
	primaryKey: ['attachment_id'],
	defaultTtlSeconds: seconds('30 days'),
});
export const BillingCustomers = defineTable<BillingCustomerRow, 'provider_id'>({
	name: 'billing_customers',
	columns: BILLING_CUSTOMER_COLUMNS,
	primaryKey: ['provider_id'],
});
export const BillingCustomersByUserId = defineTable<BillingCustomerByUserIdRow, 'user_id' | 'provider_id'>({
	name: 'billing_customers_by_user_id',
	columns: BILLING_CUSTOMER_BY_USER_ID_COLUMNS,
	primaryKey: ['user_id', 'provider_id'],
});
export const BillingPrices = defineTable<BillingPriceRow, 'provider_id'>({
	name: 'billing_prices',
	columns: BILLING_PRICE_COLUMNS,
	primaryKey: ['provider_id'],
});
export const BillingPaymentMethods = defineTable<BillingPaymentMethodRow, 'provider_id'>({
	name: 'billing_payment_methods',
	columns: BILLING_PAYMENT_METHOD_COLUMNS,
	primaryKey: ['provider_id'],
});
export const BillingPaymentMethodsByCustomer = defineTable<
	BillingPaymentMethodByCustomerRow,
	'customer_id' | 'provider_id'
>({
	name: 'billing_payment_methods_by_customer',
	columns: BILLING_PAYMENT_METHOD_BY_CUSTOMER_COLUMNS,
	primaryKey: ['customer_id', 'provider_id'],
});
export const BillingSubscriptions = defineTable<BillingSubscriptionRow, 'provider_id'>({
	name: 'billing_subscriptions',
	columns: BILLING_SUBSCRIPTION_COLUMNS,
	primaryKey: ['provider_id'],
});
export const BillingSubscriptionsByCustomer = defineTable<
	BillingSubscriptionByCustomerRow,
	'customer_id' | 'provider_id'
>({
	name: 'billing_subscriptions_by_customer',
	columns: BILLING_SUBSCRIPTION_BY_CUSTOMER_COLUMNS,
	primaryKey: ['customer_id', 'provider_id'],
});
export const BillingSubscriptionsByUser = defineTable<BillingSubscriptionByUserRow, 'user_id' | 'provider_id'>({
	name: 'billing_subscriptions_by_user',
	columns: BILLING_SUBSCRIPTION_BY_USER_COLUMNS,
	primaryKey: ['user_id', 'provider_id'],
});
export const BillingInvoices = defineTable<BillingInvoiceRow, 'provider_id'>({
	name: 'billing_invoices',
	columns: BILLING_INVOICE_COLUMNS,
	primaryKey: ['provider_id'],
});
export const BillingInvoicesByCustomer = defineTable<
	BillingInvoiceByCustomerRow,
	'customer_id' | 'stripe_created_at' | 'provider_id',
	'customer_id'
>({
	name: 'billing_invoices_by_customer',
	columns: BILLING_INVOICE_BY_CUSTOMER_COLUMNS,
	primaryKey: ['customer_id', 'stripe_created_at', 'provider_id'],
	partitionKey: ['customer_id'],
});
export const BillingPaymentIntents = defineTable<BillingPaymentIntentRow, 'provider_id'>({
	name: 'billing_payment_intents',
	columns: BILLING_PAYMENT_INTENT_COLUMNS,
	primaryKey: ['provider_id'],
});
export const BillingCharges = defineTable<BillingChargeRow, 'provider_id'>({
	name: 'billing_charges',
	columns: BILLING_CHARGE_COLUMNS,
	primaryKey: ['provider_id'],
});
export const BillingPayments = defineTable<BillingPaymentRow, 'provider_id'>({
	name: 'billing_payments',
	columns: BILLING_PAYMENT_COLUMNS,
	primaryKey: ['provider_id'],
});
export const BillingPaymentsByInvoice = defineTable<
	BillingPaymentByInvoiceRow,
	'invoice_id' | 'stripe_created_at' | 'provider_id',
	'invoice_id'
>({
	name: 'billing_payments_by_invoice',
	columns: BILLING_PAYMENT_BY_INVOICE_COLUMNS,
	primaryKey: ['invoice_id', 'stripe_created_at', 'provider_id'],
	partitionKey: ['invoice_id'],
});
export const BillingRefunds = defineTable<BillingRefundRow, 'provider_id'>({
	name: 'billing_refunds',
	columns: BILLING_REFUND_COLUMNS,
	primaryKey: ['provider_id'],
});
export const BillingRefundsByCharge = defineTable<
	BillingRefundByChargeRow,
	'charge_id' | 'stripe_created_at' | 'provider_id',
	'charge_id'
>({
	name: 'billing_refunds_by_charge',
	columns: BILLING_REFUND_BY_CHARGE_COLUMNS,
	primaryKey: ['charge_id', 'stripe_created_at', 'provider_id'],
	partitionKey: ['charge_id'],
});
export const BillingRefundsByPaymentIntent = defineTable<
	BillingRefundByPaymentIntentRow,
	'payment_intent_id' | 'stripe_created_at' | 'provider_id',
	'payment_intent_id'
>({
	name: 'billing_refunds_by_payment_intent',
	columns: BILLING_REFUND_BY_PAYMENT_INTENT_COLUMNS,
	primaryKey: ['payment_intent_id', 'stripe_created_at', 'provider_id'],
	partitionKey: ['payment_intent_id'],
});
export const BillingRefundsByInvoice = defineTable<
	BillingRefundByInvoiceRow,
	'invoice_id' | 'stripe_created_at' | 'provider_id',
	'invoice_id'
>({
	name: 'billing_refunds_by_invoice',
	columns: BILLING_REFUND_BY_INVOICE_COLUMNS,
	primaryKey: ['invoice_id', 'stripe_created_at', 'provider_id'],
	partitionKey: ['invoice_id'],
});
export const PaymentDisputeReviews = defineTable<PaymentDisputeReviewRow, 'dispute_id'>({
	name: 'payment_dispute_reviews',
	columns: PAYMENT_DISPUTE_REVIEW_COLUMNS,
	primaryKey: ['dispute_id'],
});
export const PaymentDisputeReviewsByPurchaser = defineTable<
	PaymentDisputeReviewByPurchaserRow,
	'purchaser_id' | 'dispute_id',
	'purchaser_id'
>({
	name: 'payment_dispute_reviews_by_purchaser',
	columns: PAYMENT_DISPUTE_REVIEW_BY_PURCHASER_COLUMNS,
	primaryKey: ['purchaser_id', 'dispute_id'],
	partitionKey: ['purchaser_id'],
});
export const StageInstances = defineTable<StageInstanceRow, 'guild_id' | 'channel_id', 'guild_id'>({
	name: 'stage_instances',
	columns: STAGE_INSTANCE_COLUMNS,
	primaryKey: ['guild_id', 'channel_id'],
	partitionKey: ['guild_id'],
});
export const VoiceIdentityKeys = defineTable<VoiceIdentityKeyRow, 'user_id' | 'slot', 'user_id'>({
	name: 'voice_identity_keys',
	columns: VOICE_IDENTITY_KEY_COLUMNS,
	primaryKey: ['user_id', 'slot'],
	partitionKey: ['user_id'],
});
export const VoiceQosRules = defineTable<VoiceQosRuleRow, 'bucket' | 'rule_id', 'bucket'>({
	name: 'voice_qos_rules',
	columns: VOICE_QOS_RULE_COLUMNS,
	primaryKey: ['bucket', 'rule_id'],
	partitionKey: ['bucket'],
});
export const VoiceOpsJobs = defineTable<VoiceOpsJobRow, 'bucket' | 'job_id', 'bucket'>({
	name: 'voice_ops_jobs',
	columns: VOICE_OPS_JOB_COLUMNS,
	primaryKey: ['bucket', 'job_id'],
	partitionKey: ['bucket'],
});
export const VoiceOpsJobRooms = defineTable<VoiceOpsJobRoomRow, 'job_id' | 'room', 'job_id'>({
	name: 'voice_ops_job_rooms',
	columns: VOICE_OPS_JOB_ROOM_COLUMNS,
	primaryKey: ['job_id', 'room'],
	partitionKey: ['job_id'],
});
export const VoiceOpsJobActions = defineTable<VoiceOpsJobActionRow, 'action_id'>({
	name: 'voice_ops_job_actions',
	columns: VOICE_OPS_JOB_ACTION_COLUMNS,
	primaryKey: ['action_id'],
});
export const VoiceOpsDrainsByNode = defineTable<VoiceOpsDrainByNodeRow, 'server_id' | 'job_id', 'server_id'>({
	name: 'voice_ops_drains_by_node',
	columns: VOICE_OPS_DRAIN_BY_NODE_COLUMNS,
	primaryKey: ['server_id', 'job_id'],
	partitionKey: ['server_id'],
});
export const VoicePlacementRules = defineTable<VoicePlacementRuleRow, 'bucket' | 'rule_id', 'bucket'>({
	name: 'voice_placement_rules',
	columns: VOICE_PLACEMENT_RULE_COLUMNS,
	primaryKey: ['bucket', 'rule_id'],
	partitionKey: ['bucket'],
});
export const VoiceQosEventsByUser = defineTable<
	VoiceQosEventByUserRow,
	'user_id' | 'day' | 'at' | 'server_id' | 'seq',
	'user_id' | 'day'
>({
	name: 'voice_qos_events_by_user',
	columns: VOICE_QOS_EVENT_BY_USER_COLUMNS,
	primaryKey: ['user_id', 'day', 'at', 'server_id', 'seq'],
	partitionKey: ['user_id', 'day'],
	defaultTtlSeconds: seconds('30 days'),
});
export const VoiceQosEventsByScope = defineTable<
	VoiceQosEventByScopeRow,
	'scope_id' | 'day' | 'at' | 'server_id' | 'seq',
	'scope_id' | 'day'
>({
	name: 'voice_qos_events_by_scope',
	columns: VOICE_QOS_EVENT_BY_SCOPE_COLUMNS,
	primaryKey: ['scope_id', 'day', 'at', 'server_id', 'seq'],
	partitionKey: ['scope_id', 'day'],
	defaultTtlSeconds: seconds('30 days'),
});

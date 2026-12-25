// SPDX-License-Identifier: AGPL-3.0-or-later

import {getExtensions} from '@app/api/extension/Extensions';
import type {ValueOf} from '@fluxer/constants/src/ValueOf';
import type {AdminAuditAccess} from '@fluxer/schema/src/domains/admin/AdminSchemas';

export const AdminAuditReadActions = {
	CHECK_BLOCKLIST_ENTRY: 'check_blocklist_entry',
	EXPLAIN_VOICE_OPS_PLACEMENT: 'explain_voice_ops_placement',
	GET_ADMIN_API_KEY: 'get_admin_api_key',
	GET_APPLICATION: 'get_application',
	GET_ARCHIVE: 'get_archive',
	GET_ARCHIVE_DOWNLOAD_URL: 'get_archive_download_url',
	GET_AUDIT_LOG: 'get_audit_log',
	GET_GATEWAY_STATS: 'get_gateway_stats',
	GET_GUILD: 'get_guild',
	GET_GUILD_FLUXER_VOICE_READINESS: 'get_guild_fluxer_voice_readiness',
	GET_INSTANCE_CONFIG: 'get_instance_config',
	GET_LIMIT_CONFIG: 'get_limit_config',
	GET_MESSAGE: 'get_message',
	GET_MESSAGE_SHRED_STATUS: 'get_message_shred_status',
	GET_REPORT: 'get_report',
	GET_USER: 'get_user',
	GET_USER_CUSTOM_STATUS: 'get_user_custom_status',
	GET_USER_SUPPORT_RESOURCES: 'get_user_support_resources',
	GET_VOICE_OPS_AUTOBALANCE: 'get_voice_ops_autobalance',
	GET_VOICE_OPS_JOB_ROOMS: 'get_voice_ops_job_rooms',
	GET_VOICE_OPS_PIN: 'get_voice_ops_pin',
	GET_VOICE_OPS_ROOM_TOPOLOGY: 'get_voice_ops_room_topology',
	GET_VOICE_QOS_LIVE_ROOM: 'get_voice_qos_live_room',
	GET_VOICE_QOS_LIVE_USER: 'get_voice_qos_live_user',
	GET_VOICE_QOS_PROFILE: 'get_voice_qos_profile',
	GET_VOICE_QOS_RULE: 'get_voice_qos_rule',
	GET_VOICE_REGION: 'get_voice_region',
	GET_VOICE_SERVER: 'get_voice_server',
	GET_VOICE_STATE_COUNTS: 'get_voice_state_counts',
	LIST_ADMIN_ACLS: 'list_admin_acls',
	LIST_ADMIN_API_KEYS: 'list_admin_api_keys',
	LIST_APP_SESSIONS: 'list_app_sessions',
	LIST_ARCHIVES: 'list_archives',
	LIST_AUDIT_LOGS: 'list_audit_logs',
	LIST_BADGES: 'list_badges',
	LIST_BLOCKLIST_ENTRIES: 'list_blocklist_entries',
	LIST_BLOCKLISTS: 'list_blocklists',
	LIST_CHANNEL_MESSAGES: 'list_channel_messages',
	LIST_DISCOVERY_APPLICATIONS: 'list_discovery_applications',
	LIST_DISCOVERY_CATEGORIES: 'list_discovery_categories',
	LIST_DISCOVERY_CATEGORY_LISTINGS: 'list_discovery_category_listings',
	LIST_DISCOVERY_LISTINGS: 'list_discovery_listings',
	LIST_ENFORCEMENT_DECISIONS: 'list_enforcement_decisions',
	LIST_GUILD_APPLICATIONS: 'list_guild_applications',
	LIST_GUILD_AUDIT_LOGS: 'list_guild_audit_logs',
	LIST_GUILD_EMOJIS: 'list_guild_emojis',
	LIST_GUILD_MEMBERS: 'list_guild_members',
	LIST_GUILD_MEMORY_STATS: 'list_guild_memory_stats',
	LIST_GUILD_STICKERS: 'list_guild_stickers',
	LIST_GUILD_THREADS: 'list_guild_threads',
	LIST_NETWORK_BLOCK_CANDIDATES: 'list_network_block_candidates',
	LIST_PAYMENT_DISPUTE_REVIEWS: 'list_payment_dispute_reviews',
	LIST_PENDING_REGISTRATIONS: 'list_pending_registrations',
	LIST_REPORT_GROUPS: 'list_report_groups',
	LIST_REPORT_NOTES: 'list_report_notes',
	LIST_REPORT_REASONS: 'list_report_reasons',
	LIST_USER_APPLICATIONS: 'list_user_applications',
	LIST_USER_CHANGE_LOG: 'list_user_change_log',
	LIST_USER_DATA_PACKAGES: 'list_user_data_packages',
	LIST_USER_DM_CHANNELS: 'list_user_dm_channels',
	LIST_USER_GUILDS: 'list_user_guilds',
	LIST_USER_RELATIONSHIPS: 'list_user_relationships',
	LIST_USER_SESSIONS: 'list_user_sessions',
	LIST_USER_SSO_IDENTITIES: 'list_user_sso_identities',
	LIST_VOICE_JOIN_TOKENS: 'list_voice_join_tokens',
	LIST_VOICE_OPS_JOBS: 'list_voice_ops_jobs',
	LIST_VOICE_OPS_PINS: 'list_voice_ops_pins',
	LIST_VOICE_QOS_EVENTS: 'list_voice_qos_events',
	LIST_VOICE_QOS_LIVE_ROOMS: 'list_voice_qos_live_rooms',
	LIST_VOICE_QOS_PREMIUM_STREAMS: 'list_voice_qos_premium_streams',
	LIST_VOICE_QOS_RULES: 'list_voice_qos_rules',
	LIST_VOICE_REGIONS: 'list_voice_regions',
	LIST_VOICE_SERVERS: 'list_voice_servers',
	LIST_WEBAUTHN_CREDENTIALS: 'list_webauthn_credentials',
	LOOKUP_SSO_IDENTITY: 'lookup_sso_identity',
	PREVIEW_VOICE_OPS_DRAIN: 'preview_voice_ops_drain',
	PREVIEW_VOICE_OPS_JOB: 'preview_voice_ops_job',
	PREVIEW_VOICE_OPS_REVERT: 'preview_voice_ops_revert',
	PREVIEW_VOICE_OPS_UNDRAIN: 'preview_voice_ops_undrain',
	PREVIEW_VOICE_QOS_RULE: 'preview_voice_qos_rule',
	RESOLVE_VOICE_QOS: 'resolve_voice_qos',
	SEARCH_AUDIT_LOGS: 'search_audit_logs',
	SEARCH_GUILDS: 'search_guilds',
	SEARCH_MESSAGES: 'search_messages',
	SEARCH_REPORTS: 'search_reports',
	SEARCH_USERS: 'search_users',
	VIEW_ENFORCEMENT_DECISION: 'view_enforcement_decision',
	VIEW_GIFT_CODE: 'view_gift_code',
} as const;

export type AdminAuditReadAction = ValueOf<typeof AdminAuditReadActions>;

let readActionSet: ReadonlySet<string> | undefined;

function readActions(): ReadonlySet<string> {
	readActionSet ??= new Set([
		...Object.values(AdminAuditReadActions),
		...getExtensions().flatMap((extension) => extension.adminReadActions),
	]);
	return readActionSet;
}

export function listAdminAuditReadActions(): Array<string> {
	return [...readActions()];
}

export function getAdminAuditAccess(action: string): AdminAuditAccess {
	return readActions().has(action) ? 'read' : 'write';
}

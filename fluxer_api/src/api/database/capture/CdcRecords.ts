// SPDX-License-Identifier: AGPL-3.0-or-later

import type {CaptureValue} from '@app/api/database/capture/CaptureCodec';
import {CAPTURE_SUBJECT_PREFIX, type CaptureProcess, type CaptureScope} from '@app/api/database/capture/CaptureRecords';

export type CdcOutcome = 'applied' | 'unknown';

interface CdcKey {
	t: string;
	s: CaptureScope;
	c: Record<string, CaptureValue>;
}

export interface KeyRecord {
	kind: 'k';
	producer: string;
	seq: number;
	ts: number;
	out: CdcOutcome;
	lwt?: true;
	keys: Array<CdcKey>;
}

interface CdcOpenRecord {
	kind: 'life';
	producer: string;
	state: 'open';
	pod: string;
}

interface CdcAliveRecord {
	kind: 'life';
	producer: string;
	state: 'alive';
	last_seq: number;
}

interface CdcLossyRecord {
	kind: 'life';
	producer: string;
	state: 'lossy';
	from_seq: number;
	to_seq: number;
}

export interface CdcClosedRecord {
	kind: 'life';
	producer: string;
	state: 'closed';
	last_seq: number;
	dropped: number;
}

interface CdcDisabledRecord {
	kind: 'life';
	producer: string;
	state: 'disabled';
}

export type CdcLifeRecord = CdcOpenRecord | CdcAliveRecord | CdcLossyRecord | CdcClosedRecord | CdcDisabledRecord;
export type CdcRecord = KeyRecord | CdcLifeRecord;
export type CdcSubjectKind = 'k' | 'life';

export function cdcSubject(process: CaptureProcess, kind: CdcSubjectKind): string {
	return `${CAPTURE_SUBJECT_PREFIX}.${process}.${kind}`;
}

export const CDC_TABLES: ReadonlySet<string> = new Set([
	'admin_api_keys',
	'admin_audit_logs',
	'applications',
	'auth_session_tombstones',
	'auth_sessions',
	'banned_avatar_hashes',
	'banned_emails',
	'banned_file_shas',
	'banned_ips',
	'banned_phrases',
	'banned_profile_substrings',
	'banned_url_domains',
	'banned_urls',
	'billing_charges',
	'billing_customers',
	'billing_invoices',
	'billing_payment_intents',
	'billing_payment_methods',
	'billing_payments',
	'billing_prices',
	'billing_refunds',
	'billing_subscriptions',
	'blocklist_entries',
	'channels',
	'crossposted_messages',
	'custom_badges',
	'dm_states',
	'dsa_report_email_verifications',
	'dsa_report_tickets',
	'enforcement_decision_evidence',
	'enforcement_decision_notes',
	'enforcement_decisions',
	'enforcement_review_queue',
	'favorite_memes',
	'forum_pinned_thread',
	'gift_codes',
	'guild_bans',
	'guild_discovery',
	'guild_emojis',
	'guild_members',
	'guild_membership_metadata',
	'guild_roles',
	'guild_soundboard_sounds',
	'guild_stickers',
	'guild_thread_state',
	'guilds',
	'iar_report_notes',
	'iar_submissions',
	'instance_configuration',
	'invites',
	'ip_block_exempt_emails',
	'message_reactions',
	'messages',
	'notes',
	'payment_dispute_reviews',
	'payments',
	'pinned_dms',
	'private_channels',
	'recent_mentions',
	'relationships',
	'saved_messages',
	'saved_message_items',
	'favorite_items',
	'thread_members',
	'thread_parent_config',
	'thread_state',
	'thread_stats',
	'user_connections',
	'user_dm_history',
	'user_entrance_sound',
	'user_entrance_sound_selection',
	'user_guild_settings',
	'user_harvests',
	'user_recovery_kits',
	'user_settings',
	'user_sso_identities',
	'users',
	'voice_join_tokens',
	'voice_placement_rules',
	'voice_qos_events_by_user',
	'voice_qos_rules',
	'voice_regions',
	'voice_servers',
]);

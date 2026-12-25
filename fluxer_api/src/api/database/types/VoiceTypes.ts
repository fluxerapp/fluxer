// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';

export interface VoiceRegionRow {
	id: string;
	name: string;
	emoji: string;
	latitude: number;
	longitude: number;
	is_default: boolean | null;
	hidden: boolean | null;
	vip_only: boolean | null;
	required_guild_features: Set<string> | null;
	allowed_guild_ids: Set<bigint> | null;
	allowed_user_ids: Set<bigint> | null;
	created_at: Date | null;
	updated_at: Date | null;
}

export const VOICE_REGION_COLUMNS = [
	'id',
	'name',
	'emoji',
	'latitude',
	'longitude',
	'is_default',
	'hidden',
	'vip_only',
	'required_guild_features',
	'allowed_guild_ids',
	'allowed_user_ids',
	'created_at',
	'updated_at',
] as const satisfies ReadonlyArray<keyof VoiceRegionRow>;

export interface VoiceServerRow {
	region_id: string;
	server_id: string;
	endpoint: string;
	api_key: string;
	api_secret: string;
	latitude: number | null;
	longitude: number | null;
	is_active: boolean | null;
	soft_connection_limit: number | null;
	notes: string | null;
	vip_only: boolean | null;
	required_guild_features: Set<string> | null;
	allowed_guild_ids: Set<bigint> | null;
	allowed_user_ids: Set<bigint> | null;
	internal_endpoint: string | null;
	draining: boolean | null;
	pinned_hostname: string | null;
	pinned_soft_limit: boolean | null;
	public_ipv4: string | null;
	public_ipv6: string | null;
	backend: string | null;
	media_origin: string | null;
	fluxer_voice_active: boolean | null;
	created_at: Date | null;
	updated_at: Date | null;
}

export const VOICE_SERVER_COLUMNS = [
	'region_id',
	'server_id',
	'endpoint',
	'api_key',
	'api_secret',
	'latitude',
	'longitude',
	'is_active',
	'soft_connection_limit',
	'notes',
	'vip_only',
	'required_guild_features',
	'allowed_guild_ids',
	'allowed_user_ids',
	'internal_endpoint',
	'draining',
	'pinned_hostname',
	'pinned_soft_limit',
	'public_ipv4',
	'public_ipv6',
	'backend',
	'media_origin',
	'fluxer_voice_active',
	'created_at',
	'updated_at',
] as const satisfies ReadonlyArray<keyof VoiceServerRow>;

export interface VoiceJoinTokenRow {
	token_id: bigint;
	secret_hash: string;
	created_by: bigint;
	created_at: Date;
	expires_at: Date;
	claim_id: string | null;
	claimed_at: Date | null;
	used_at: Date | null;
	used_by_ip: string | null;
	used_server_id: string | null;
	revoked_at: Date | null;
	region_id: string | null;
	region_name: string | null;
	region_emoji: string | null;
	region_latitude: number | null;
	region_longitude: number | null;
	server_id: string | null;
	hostname: string | null;
	internal_endpoint: string | null;
	soft_connection_limit: number | null;
	notes: string | null;
	vip_only: boolean | null;
	required_guild_features: Set<string> | null;
	allowed_guild_ids: Set<bigint> | null;
	allowed_user_ids: Set<bigint> | null;
	backend: string | null;
}

export const VOICE_JOIN_TOKEN_COLUMNS = [
	'token_id',
	'secret_hash',
	'created_by',
	'created_at',
	'expires_at',
	'claim_id',
	'claimed_at',
	'used_at',
	'used_by_ip',
	'used_server_id',
	'revoked_at',
	'region_id',
	'region_name',
	'region_emoji',
	'region_latitude',
	'region_longitude',
	'server_id',
	'hostname',
	'internal_endpoint',
	'soft_connection_limit',
	'notes',
	'vip_only',
	'required_guild_features',
	'allowed_guild_ids',
	'allowed_user_ids',
	'backend',
] as const satisfies ReadonlyArray<keyof VoiceJoinTokenRow>;

export interface VoiceIdentityKeyRow {
	user_id: UserID;
	slot: number;
	key_version: number;
	key_id: string;
	public_key: Buffer;
	static_client_session_id: string;
	created_at: Date;
	last_used_at: Date;
}

export const VOICE_IDENTITY_KEY_COLUMNS = [
	'user_id',
	'slot',
	'key_version',
	'key_id',
	'public_key',
	'static_client_session_id',
	'created_at',
	'last_used_at',
] as const satisfies ReadonlyArray<keyof VoiceIdentityKeyRow>;

export interface VoiceQosRuleRow {
	bucket: number;
	rule_id: bigint;
	subject_kind: string;
	subject_id: bigint | null;
	scope_kind: string;
	scope_id: bigint | null;
	effect: string;
	fields: string;
	cap_class: string | null;
	exempt_caps: Set<string> | null;
	bypass_community: Set<string> | null;
	mode: string;
	note: string | null;
	public_reason: string;
	expires_at: Date | null;
	created_by: bigint | null;
	created_at: Date;
	updated_by: bigint | null;
	updated_at: Date;
	version: bigint;
}

export const VOICE_QOS_RULE_COLUMNS = [
	'bucket',
	'rule_id',
	'subject_kind',
	'subject_id',
	'scope_kind',
	'scope_id',
	'effect',
	'fields',
	'cap_class',
	'exempt_caps',
	'bypass_community',
	'mode',
	'note',
	'public_reason',
	'expires_at',
	'created_by',
	'created_at',
	'updated_by',
	'updated_at',
	'version',
] as const satisfies ReadonlyArray<keyof VoiceQosRuleRow>;

interface VoiceQosEventRowBase {
	day: number;
	at: Date;
	seq: bigint;
	server_id: string;
	kind: string;
	room: string;
	source: string;
	from_level: number | null;
	to_level: number | null;
	reason: string;
	applied: boolean;
	measured: string;
	limits: string;
}

export interface VoiceQosEventByUserRow extends VoiceQosEventRowBase {
	user_id: UserID;
	scope_id: bigint;
}

export interface VoiceQosEventByScopeRow extends VoiceQosEventRowBase {
	scope_id: bigint;
	user_id: UserID;
}

const VOICE_QOS_EVENT_SHARED_COLUMNS = [
	'day',
	'at',
	'seq',
	'server_id',
	'kind',
	'room',
	'source',
	'from_level',
	'to_level',
	'reason',
	'applied',
	'measured',
	'limits',
] as const;

export const VOICE_QOS_EVENT_BY_USER_COLUMNS = [
	'user_id',
	...VOICE_QOS_EVENT_SHARED_COLUMNS,
	'scope_id',
] as const satisfies ReadonlyArray<keyof VoiceQosEventByUserRow>;

export const VOICE_QOS_EVENT_BY_SCOPE_COLUMNS = [
	'scope_id',
	...VOICE_QOS_EVENT_SHARED_COLUMNS,
	'user_id',
] as const satisfies ReadonlyArray<keyof VoiceQosEventByScopeRow>;

export interface VoiceOpsJobRow {
	bucket: number;
	job_id: bigint;
	kind: string;
	state: string;
	origin: string;
	actor_id: bigint | null;
	actor_cause: string | null;
	reason: string;
	action_id: string | null;
	spec: string;
	counters: string;
	breaker: string | null;
	fence: bigint;
	deadline_at: Date | null;
	created_at: Date;
	updated_at: Date;
	finished_at: Date | null;
	version: bigint;
}

export const VOICE_OPS_JOB_COLUMNS = [
	'bucket',
	'job_id',
	'kind',
	'state',
	'origin',
	'actor_id',
	'actor_cause',
	'reason',
	'action_id',
	'spec',
	'counters',
	'breaker',
	'fence',
	'deadline_at',
	'created_at',
	'updated_at',
	'finished_at',
	'version',
] as const satisfies ReadonlyArray<keyof VoiceOpsJobRow>;

export interface VoiceOpsJobRoomRow {
	job_id: bigint;
	room: string;
	source: string;
	source_region: string;
	targets: string;
	target: string | null;
	target_region: string | null;
	step: string;
	step_at: Date;
	attempts: number;
	move_id: string;
	topology_epoch: bigint | null;
	participants: string | null;
	moved: string | null;
	outcome: string | null;
	locked_by: string | null;
	detail: string | null;
	updated_at: Date;
	version: bigint;
}

export const VOICE_OPS_JOB_ROOM_COLUMNS = [
	'job_id',
	'room',
	'source',
	'source_region',
	'targets',
	'target',
	'target_region',
	'step',
	'step_at',
	'attempts',
	'move_id',
	'topology_epoch',
	'participants',
	'moved',
	'outcome',
	'locked_by',
	'detail',
	'updated_at',
	'version',
] as const satisfies ReadonlyArray<keyof VoiceOpsJobRoomRow>;

export interface VoiceOpsJobActionRow {
	action_id: string;
	job_id: bigint;
}

export const VOICE_OPS_JOB_ACTION_COLUMNS = ['action_id', 'job_id'] as const satisfies ReadonlyArray<
	keyof VoiceOpsJobActionRow
>;

export interface VoiceOpsDrainByNodeRow {
	server_id: string;
	job_id: bigint;
}

export const VOICE_OPS_DRAIN_BY_NODE_COLUMNS = ['server_id', 'job_id'] as const satisfies ReadonlyArray<
	keyof VoiceOpsDrainByNodeRow
>;

export interface VoicePlacementRuleRow {
	bucket: number;
	rule_id: bigint;
	subject_kind: string;
	subject_id: bigint;
	target: string;
	mode: string;
	note: string | null;
	expires_at: Date | null;
	created_by: bigint | null;
	created_at: Date;
	updated_by: bigint | null;
	updated_at: Date;
	version: bigint;
}

export const VOICE_PLACEMENT_RULE_COLUMNS = [
	'bucket',
	'rule_id',
	'subject_kind',
	'subject_id',
	'target',
	'mode',
	'note',
	'expires_at',
	'created_by',
	'created_at',
	'updated_by',
	'updated_at',
	'version',
] as const satisfies ReadonlyArray<keyof VoicePlacementRuleRow>;

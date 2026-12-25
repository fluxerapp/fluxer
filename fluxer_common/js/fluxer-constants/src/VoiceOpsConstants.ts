// SPDX-License-Identifier: AGPL-3.0-or-later

export const VOICE_MIGRATE_CAPABILITY = 'migrate.v2';
export const VOICE_MIGRATE_LINK_CAPABILITY_PREFIX = 'link.1.';
export const VOICE_MIGRATE_LINK_PROTO_MAJOR = 1;
export const VOICE_REMOVE_MOVED_CAPABILITY = 'remove.moved.v1';

export const VOICE_NODE_FEATURE_EVACUATE = 'evacuate';
export const VOICE_NODE_FEATURE_MIGRATE = 'migrate';
export const VOICE_NODE_FEATURE_OPERATOR_STATE = 'operator_state';

export const VOICE_NODE_STOP_GRACE_MS_MIN = 1_000;
export const VOICE_NODE_STOP_GRACE_MS_MAX = 24 * 60 * 60 * 1000;
export const VOICE_OPS_EVACUATION_MARGIN_MS = 60_000;

export const VOICE_OPS_ADMIN_STATES = ['active', 'cordoned', 'draining', 'drained', 'maintenance'] as const;
export type VoiceOpsAdminState = (typeof VOICE_OPS_ADMIN_STATES)[number];
export const VOICE_OPS_ADMIN_STATE_DEFAULT: VoiceOpsAdminState = 'active';

export const VOICE_OPS_OPERATOR_STATES = ['active', 'cordoned', 'maintenance'] as const;

export const VOICE_OPS_MIGRATE_MODES = ['off', 'manual', 'auto'] as const;
export type VoiceOpsMigrateMode = (typeof VOICE_OPS_MIGRATE_MODES)[number];
export const VOICE_OPS_MIGRATE_MODE_DEFAULT: VoiceOpsMigrateMode = 'manual';

export const VOICE_OPS_JOB_KINDS = ['drain', 'move', 'rebalance', 'collapse'] as const;
export type VoiceOpsJobKind = (typeof VOICE_OPS_JOB_KINDS)[number];

export const VOICE_OPS_JOB_STATES = [
	'planned',
	'running',
	'paused',
	'cancelling',
	'done',
	'cancelled',
	'failed',
] as const;
export type VoiceOpsJobState = (typeof VOICE_OPS_JOB_STATES)[number];
export const VOICE_OPS_TERMINAL_JOB_STATES = [
	'done',
	'cancelled',
	'failed',
] as const satisfies ReadonlyArray<VoiceOpsJobState>;

export const VOICE_OPS_JOB_ORIGINS = [
	'operator',
	'node_signal',
	'region_change',
	'health_rescue',
	'autobalance',
	'revert',
	'span_expiry',
	'overflow',
] as const;
export type VoiceOpsJobOrigin = (typeof VOICE_OPS_JOB_ORIGINS)[number];

export const VOICE_OPS_GRANULARITIES = ['room', 'participants'] as const;
export type VoiceOpsGranularity = (typeof VOICE_OPS_GRANULARITIES)[number];

export const VOICE_OPS_LEGACY_MODES = ['rejoin', 'wait', 'skip_room'] as const;
export type VoiceOpsLegacyMode = (typeof VOICE_OPS_LEGACY_MODES)[number];

export const VOICE_OPS_ON_DEADLINE = ['rejoin', 'leave'] as const;
export type VoiceOpsOnDeadline = (typeof VOICE_OPS_ON_DEADLINE)[number];

export const VOICE_OPS_DRAIN_MODES = ['wait', 'move'] as const;
export type VoiceOpsDrainMode = (typeof VOICE_OPS_DRAIN_MODES)[number];

export const VOICE_OPS_UNDRAIN_REBALANCE = ['none', 'back', 'fleet'] as const;

export const VOICE_OPS_CLIENT_MIX = ['any', 'seamless_only'] as const;

export const VOICE_OPS_TOPOLOGY_PURPOSES = ['move', 'span'] as const;

export const VOICE_OPS_ROOM_STEPS = [
	'planned',
	'reserving',
	'linking',
	'handing_home',
	'moving',
	'legacy',
	'releasing',
	'unlinking',
	'done',
	'aborting',
	'aborted',
	'failed',
] as const;
export type VoiceOpsRoomStep = (typeof VOICE_OPS_ROOM_STEPS)[number];

export const VOICE_OPS_ROOM_OUTCOMES = ['moved', 'spanned', 'skipped', 'locked', 'gone', 'failed', 'aborted'] as const;
export type VoiceOpsRoomOutcome = (typeof VOICE_OPS_ROOM_OUTCOMES)[number];

export const VOICE_OPS_PIN_SUBJECT_KINDS = ['guild', 'channel', 'dm_call'] as const;
export type VoiceOpsPinSubjectKind = (typeof VOICE_OPS_PIN_SUBJECT_KINDS)[number];

export const VOICE_OPS_PIN_MODES = ['prefer', 'require'] as const;
export type VoiceOpsPinMode = (typeof VOICE_OPS_PIN_MODES)[number];

export const VOICE_OPS_BREAKER_REASONS = ['fell_back', 'fresh_group', 'target_failures', 'no_capacity'] as const;
export type VoiceOpsBreakerReason = (typeof VOICE_OPS_BREAKER_REASONS)[number];

export const VOICE_OPS_PACE_KEYS = [
	'source_room_moves',
	'target_room_moves',
	'fleet_room_moves',
	'target_arrivals_per_second',
	'room_participant_moves',
	'legacy_closes_per_second',
	'keyframes_per_second',
	'guild_rooms',
] as const;
export type VoiceOpsPaceKey = (typeof VOICE_OPS_PACE_KEYS)[number];
export type VoiceOpsPace = Record<VoiceOpsPaceKey, number>;

export const VOICE_OPS_PACE_DEFAULTS: Readonly<VoiceOpsPace> = {
	source_room_moves: 8,
	target_room_moves: 16,
	fleet_room_moves: 64,
	target_arrivals_per_second: 200,
	room_participant_moves: 64,
	legacy_closes_per_second: 10,
	keyframes_per_second: 20,
	guild_rooms: 2,
};

export const VOICE_OPS_PACE_MAXIMA: Readonly<VoiceOpsPace> = {
	source_room_moves: 32,
	target_room_moves: 64,
	fleet_room_moves: 256,
	target_arrivals_per_second: 400,
	room_participant_moves: 128,
	legacy_closes_per_second: 50,
	keyframes_per_second: 100,
	guild_rooms: 8,
};

export const VOICE_OPS_WEIGHT_KEYS = [
	'region',
	'utilisation',
	'class_headroom',
	'pin_prefer',
	'build_mismatch',
	'guild_spread',
	'recent_moves',
	'rtt',
] as const;
export type VoiceOpsWeightKey = (typeof VOICE_OPS_WEIGHT_KEYS)[number];
export type VoiceOpsWeights = Record<VoiceOpsWeightKey, number>;

export const VOICE_OPS_WEIGHTS_DEFAULT: Readonly<VoiceOpsWeights> = {
	region: 1000,
	utilisation: 400,
	class_headroom: 200,
	pin_prefer: 150,
	build_mismatch: 100,
	guild_spread: 80,
	recent_moves: 50,
	rtt: 1,
};
export const VOICE_OPS_WEIGHT_MAX = 1_000_000;

export const VOICE_OPS_BAND_DEFAULT = {high: 75, low: 45, spread: 15} as const;
export const VOICE_OPS_MAX_MOVES_DEFAULT = 50;
export const VOICE_OPS_MAX_MOVES_MAX = 1000;

export const VOICE_OPS_SPAN_TTL_DEFAULT_S = 30 * 60;
export const VOICE_OPS_SPAN_TTL_MAX_S = 24 * 60 * 60;
export const VOICE_OPS_DEADLINE_MAX_S = 24 * 60 * 60;

export const VOICE_MIGRATE_WIDE_SPAN_LINK_MINOR = 1;
export const VOICE_MIGRATE_CROSS_LINK_MINOR = 1;
export const VOICE_MIGRATE_SPAN_SATELLITES_LEGACY = 4;
export const VOICE_MIGRATE_SPAN_SATELLITES_ENVELOPE = 63;
export const VOICE_OPS_JOB_BUCKETS = 16;
export const VOICE_OPS_PLACEMENT_RULE_BUCKETS = 16;
export const VOICE_OPS_SELECTOR_LIST_MAX = 1000;
export const VOICE_OPS_REASON_MAX_LENGTH = 512;
export const VOICE_OPS_ACTION_ID_MAX_LENGTH = 64;

export const VOICE_OPS_UTILISATION_PARITY_CEILING = 50;
export const VOICE_OPS_PRIORITY_EGRESS_PERCENT = 70;
export const VOICE_OPS_EGRESS_CEILING_PERCENT = 85;
export const VOICE_OPS_SESSIONS_CEILING_PERCENT = 90;
export const VOICE_OPS_NODE_BUSY_SHARE_PERMILLE = 20;

// SPDX-License-Identifier: AGPL-3.0-or-later

const VOICE_QOS_CLASSES = {
	BACKGROUND: 0,
	STANDARD: 1,
	ELEVATED: 2,
	HIGH: 3,
	CRITICAL: 4,
} as const;

export const VOICE_QOS_CLASS_MIN = VOICE_QOS_CLASSES.BACKGROUND;
export const VOICE_QOS_CLASS_MAX = VOICE_QOS_CLASSES.CRITICAL;
export const VOICE_QOS_CLASS_DEFAULT = VOICE_QOS_CLASSES.STANDARD;
export const VOICE_QOS_PRIORITY_CLASS_MIN = VOICE_QOS_CLASSES.HIGH;

export const VOICE_QOS_MODES = ['off', 'observe', 'hint', 'enforce'] as const;
export type VoiceQosMode = (typeof VOICE_QOS_MODES)[number];
export const VOICE_QOS_MODE_DEFAULT: VoiceQosMode = 'observe';

export const VOICE_QOS_RESOLUTION_TRUSTS = ['declared_ok', 'attested', 'verified_required'] as const;
export type VoiceQosResolutionTrust = (typeof VOICE_QOS_RESOLUTION_TRUSTS)[number];
export const VOICE_QOS_RESOLUTION_TRUST_DEFAULT: VoiceQosResolutionTrust = 'attested';

export const VOICE_QOS_TIERS = ['standard', 'premium', 'guild_perk', 'staff'] as const;
export type VoiceQosTier = (typeof VOICE_QOS_TIERS)[number];

export const VOICE_QOS_RULE_SUBJECT_KINDS = ['user', 'guild', 'channel', 'everyone'] as const;
export type VoiceQosRuleSubjectKind = (typeof VOICE_QOS_RULE_SUBJECT_KINDS)[number];

export const VOICE_QOS_RULE_SCOPE_KINDS = ['global', 'guild', 'channel'] as const;
export type VoiceQosRuleScopeKind = (typeof VOICE_QOS_RULE_SCOPE_KINDS)[number];

export const VOICE_QOS_RULE_EFFECTS = ['raise', 'cap'] as const;
export type VoiceQosRuleEffect = (typeof VOICE_QOS_RULE_EFFECTS)[number];

export const VOICE_QOS_CAP_CLASSES = ['abuse', 'staff', 'load', 'room'] as const;
export type VoiceQosCapClass = (typeof VOICE_QOS_CAP_CLASSES)[number];

export const VOICE_QOS_EXEMPTABLE_CAP_CLASSES = ['load', 'room'] as const satisfies ReadonlyArray<VoiceQosCapClass>;
export type VoiceQosExemptableCapClass = (typeof VOICE_QOS_EXEMPTABLE_CAP_CLASSES)[number];

export const VOICE_QOS_RULE_MODES = ['enforce', 'observe'] as const;
export type VoiceQosRuleMode = (typeof VOICE_QOS_RULE_MODES)[number];

export const VOICE_QOS_REASONS = [
	'entitlement',
	'channel',
	'community',
	'staff',
	'node_busy',
	'network',
	'over_limit',
	'restored',
] as const;
export type VoiceQosReason = (typeof VOICE_QOS_REASONS)[number];

export const VOICE_QOS_PUBLIC_REASONS = [
	'entitlement',
	'channel',
	'community',
	'staff',
	'node_busy',
	'over_limit',
] as const satisfies ReadonlyArray<VoiceQosReason>;
export type VoiceQosPublicReason = (typeof VOICE_QOS_PUBLIC_REASONS)[number];

export const VOICE_QOS_SOURCES = ['screen', 'camera', 'mic', 'screen_audio'] as const;
export type VoiceQosSource = (typeof VOICE_QOS_SOURCES)[number];

export const VOICE_QOS_LADDER_LEVELS = [
	'inform',
	'pace',
	'shed',
	'thin',
	'police',
	'pause',
	'revoke',
	'disconnect',
] as const;
export type VoiceQosLadderLevel = (typeof VOICE_QOS_LADDER_LEVELS)[number];

export const VOICE_QOS_EVENT_KINDS = ['ladder', 'strike', 'attestation', 'action'] as const;

export const VOICE_QOS_EVENT_SOURCES = [...VOICE_QOS_SOURCES, 'report'] as const;

export const VOICE_QOS_DENY_BITS: Record<VoiceQosSource, number> = {
	screen: 1,
	camera: 2,
	mic: 4,
	screen_audio: 8,
};

const VOICE_QOS_VIDEO_SOURCES = ['screen', 'camera'] as const satisfies ReadonlyArray<VoiceQosSource>;
export type VoiceQosVideoSource = (typeof VOICE_QOS_VIDEO_SOURCES)[number];

export const VOICE_QOS_SESSION_NUMERIC_FIELDS = [
	'screen_max_bitrate_bps',
	'screen_max_framerate',
	'screen_max_pixels',
	'screen_max_long_edge',
	'screen_max_layers',
	'camera_max_bitrate_bps',
	'camera_max_framerate',
	'camera_max_pixels',
	'camera_max_long_edge',
	'camera_max_layers',
	'mic_max_bitrate_bps',
	'screen_audio_max_bitrate_bps',
	'egress_max_bps',
] as const;
export type VoiceQosSessionNumericField = (typeof VOICE_QOS_SESSION_NUMERIC_FIELDS)[number];

export const VOICE_QOS_ROOM_FIELDS = [
	'room_video_ceiling_bps',
	'room_egress_budget_bps',
	'room_ingress_budget_bps',
] as const;
export type VoiceQosRoomField = (typeof VOICE_QOS_ROOM_FIELDS)[number];

export const VOICE_QOS_AUDIO_FIELDS = [
	'mic_max_bitrate_bps',
	'screen_audio_max_bitrate_bps',
] as const satisfies ReadonlyArray<VoiceQosSessionNumericField>;
export type VoiceQosAudioField = (typeof VOICE_QOS_AUDIO_FIELDS)[number];

export const VOICE_QOS_FIELD_SOURCE: Partial<Record<VoiceQosSessionNumericField, VoiceQosSource>> = {
	screen_max_bitrate_bps: 'screen',
	screen_max_framerate: 'screen',
	screen_max_pixels: 'screen',
	screen_max_long_edge: 'screen',
	screen_max_layers: 'screen',
	camera_max_bitrate_bps: 'camera',
	camera_max_framerate: 'camera',
	camera_max_pixels: 'camera',
	camera_max_long_edge: 'camera',
	camera_max_layers: 'camera',
	mic_max_bitrate_bps: 'mic',
	screen_audio_max_bitrate_bps: 'screen_audio',
};

const VOICE_QOS_VIDEO_BITRATE_FLOOR_BPS = 150_000;
const VOICE_QOS_FRAMERATE_FLOOR = 5;
const VOICE_QOS_AUDIO_BITRATE_FLOOR_BPS = 8_000;
const VOICE_QOS_LONG_EDGE_FLOOR = 320;
const VOICE_QOS_SHORT_EDGE_FLOOR = 180;
const VOICE_QOS_PIXELS_FLOOR = VOICE_QOS_LONG_EDGE_FLOOR * VOICE_QOS_SHORT_EDGE_FLOOR;
const VOICE_QOS_LAYERS_FLOOR = 1;

export const VOICE_QOS_FIELD_FLOORS: Record<VoiceQosSessionNumericField | VoiceQosRoomField, number> = {
	screen_max_bitrate_bps: VOICE_QOS_VIDEO_BITRATE_FLOOR_BPS,
	screen_max_framerate: VOICE_QOS_FRAMERATE_FLOOR,
	screen_max_pixels: VOICE_QOS_PIXELS_FLOOR,
	screen_max_long_edge: VOICE_QOS_LONG_EDGE_FLOOR,
	screen_max_layers: VOICE_QOS_LAYERS_FLOOR,
	camera_max_bitrate_bps: VOICE_QOS_VIDEO_BITRATE_FLOOR_BPS,
	camera_max_framerate: VOICE_QOS_FRAMERATE_FLOOR,
	camera_max_pixels: VOICE_QOS_PIXELS_FLOOR,
	camera_max_long_edge: VOICE_QOS_LONG_EDGE_FLOOR,
	camera_max_layers: VOICE_QOS_LAYERS_FLOOR,
	mic_max_bitrate_bps: VOICE_QOS_AUDIO_BITRATE_FLOOR_BPS,
	screen_audio_max_bitrate_bps: VOICE_QOS_AUDIO_BITRATE_FLOOR_BPS,
	egress_max_bps: VOICE_QOS_VIDEO_BITRATE_FLOOR_BPS,
	room_video_ceiling_bps: VOICE_QOS_VIDEO_BITRATE_FLOOR_BPS,
	room_egress_budget_bps: VOICE_QOS_VIDEO_BITRATE_FLOOR_BPS,
	room_ingress_budget_bps: VOICE_QOS_VIDEO_BITRATE_FLOOR_BPS,
};

export const VOICE_QOS_NODE_EGRESS_MAX_BPS = 800_000_000;
const VOICE_QOS_AUDIO_BITRATE_HARD_MAX_BPS = 512_000;
export const VOICE_QOS_LAYERS_HARD_MAX = 4;

export const VOICE_QOS_FIELD_MAXIMA: Record<VoiceQosSessionNumericField | VoiceQosRoomField, number> = {
	screen_max_bitrate_bps: 50_000_000,
	screen_max_framerate: 120,
	screen_max_pixels: 3840 * 2160,
	screen_max_long_edge: 3840,
	screen_max_layers: VOICE_QOS_LAYERS_HARD_MAX,
	camera_max_bitrate_bps: 8_000_000,
	camera_max_framerate: 60,
	camera_max_pixels: 1920 * 1080,
	camera_max_long_edge: 1920,
	camera_max_layers: VOICE_QOS_LAYERS_HARD_MAX,
	mic_max_bitrate_bps: VOICE_QOS_AUDIO_BITRATE_HARD_MAX_BPS,
	screen_audio_max_bitrate_bps: VOICE_QOS_AUDIO_BITRATE_HARD_MAX_BPS,
	egress_max_bps: VOICE_QOS_NODE_EGRESS_MAX_BPS,
	room_video_ceiling_bps: VOICE_QOS_NODE_EGRESS_MAX_BPS,
	room_egress_budget_bps: VOICE_QOS_NODE_EGRESS_MAX_BPS,
	room_ingress_budget_bps: VOICE_QOS_NODE_EGRESS_MAX_BPS,
};

export const VOICE_QOS_RULE_NOTE_MAX_LENGTH = 512;
export const VOICE_QOS_RULE_EXPIRY_MAX_MS = 365 * 24 * 60 * 60 * 1000;
export const VOICE_QOS_RULE_BUCKETS = 16;
export const VOICE_QOS_LABELS_MAX = 8;
export const VOICE_QOS_STEPS_MAX = 4;
export const VOICE_QOS_CLAIM_VERSION = 1;
export const VOICE_QOS_CLAIM_BYTES_MAX = 512;
export const VOICE_QOS_DIGEST_BYTES = 16;
export const VOICE_QOS_DIGEST_DOMAIN = 'fluxer-voice-qos-v1\u0000';
export const VOICE_QOS_CAPABILITY = 'qos.v1';
export const VOICE_QOS_APPLY_ITEMS_MAX = 256;
export const VOICE_QOS_SESSIONS_PAGE_MAX = 200;
export const VOICE_QOS_DIGESTS_USERS_MAX = 1024;
export const VOICE_QOS_EVENTS_PAGE_MAX = 500;

export const VOICE_QOS_PROFILE_KV_KEY = 'fluxer_voice_qos_profile';
export const VOICE_QOS_EPOCH_KV_KEY = 'voice:qos:epoch';
export const VOICE_QOS_REFRESH_CHANNEL = 'voice:qos:refresh';
export const VOICE_QOS_EVENTS_TTL_SECONDS = 30 * 24 * 60 * 60;

export const VOICE_QOS_EXTRA_ACLS = {
	PRIORITY_GRANT: 'voice:qos_priority:grant',
	COMMUNITY_BYPASS: 'voice:qos_community:bypass',
} as const;

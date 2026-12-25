// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	VOICE_QOS_CLASS_MAX,
	VOICE_QOS_CLASS_MIN,
	VOICE_QOS_NODE_EGRESS_MAX_BPS,
	VOICE_QOS_RULE_EFFECTS,
	VOICE_QOS_TIERS,
} from '@fluxer/constants/src/VoiceQosConstants';
import {
	VoiceQosAppliedNodePolicySchema,
	VoiceQosFrozenBySchema,
	VoiceQosLadderLevelSchema,
	VoiceQosModeSchema,
	VoiceQosNodeBoundsSchema,
	VoiceQosNodeDigestSchema,
	VoiceQosNodeVersionSchema,
	VoiceQosProfileSchema,
	VoiceQosRuleCreateRequest,
	VoiceQosRuleFieldsSchema,
	VoiceQosRuleResponse,
	VoiceQosRuleUpdateRequest,
	VoiceQosSessionTelemetrySchema,
	VoiceQosStoredEventSchema,
	VoiceQosStrikesSchema,
	VoiceQosTierSchema,
} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';
import {createQueryIntegerType} from '@fluxer/schema/src/primitives/QueryValidators';
import {createStringType, SnowflakeStringType, SnowflakeType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

export const VOICE_QOS_LIVE_ACTIONS = ['reset_strikes', 'clear_ladder'] as const;
export const VOICE_QOS_NODE_STATUSES = ['ok', 'unreachable', 'unsupported', 'error'] as const;
export const VOICE_QOS_RULE_WARNINGS = ['targets_only_on_observe_nodes'] as const;
export const VOICE_QOS_EVENTS_DAYS_MAX = 30;
export const VOICE_QOS_PREVIEW_DIFFS_MAX = 100;

const SNOWFLAKE = '(0|[1-9][0-9]{0,19})';

export const VOICE_QOS_SUBJECT_FILTER_PATTERN = new RegExp(`^(everyone|(user|guild|channel):${SNOWFLAKE})$`);
export const VOICE_QOS_SCOPE_FILTER_PATTERN = new RegExp(`^(global|(guild|channel):${SNOWFLAKE})$`);
export const VOICE_QOS_ROOM_PATTERN = new RegExp(`^(dm_channel_${SNOWFLAKE}|guild_${SNOWFLAKE}_channel_${SNOWFLAKE})$`);
export const VOICE_QOS_RECONCILE_SCOPE_PATTERN = new RegExp(
	`^(all|node:[a-z0-9][a-z0-9-]{0,63}|(user|guild|channel):${SNOWFLAKE})$`,
);

export const CreateVoiceQosRuleRequest = VoiceQosRuleCreateRequest;
export type CreateVoiceQosRuleRequest = z.infer<typeof CreateVoiceQosRuleRequest>;

export const UpdateVoiceQosRuleRequest = VoiceQosRuleUpdateRequest;
export type UpdateVoiceQosRuleRequest = z.infer<typeof UpdateVoiceQosRuleRequest>;

export const VoiceQosAdminRuleResponse = VoiceQosRuleResponse.extend({
	active: z.boolean().describe('Whether the rule has not expired'),
});
export type VoiceQosAdminRuleResponse = z.infer<typeof VoiceQosAdminRuleResponse>;

export const VoiceQosRuleIdParam = z.object({
	rule_id: SnowflakeType.describe('ID of the rule'),
});

export const DeleteVoiceQosRuleQuery = z.object({
	version: z
		.string()
		.regex(/^[1-9][0-9]{0,14}$/, {error: 'Use the version of the rule you read'})
		.transform(Number)
		.describe('Version of the rule you read'),
});

export const ListVoiceQosRulesQuery = z.object({
	subject: z
		.string()
		.regex(VOICE_QOS_SUBJECT_FILTER_PATTERN, {error: 'Use everyone, user:<id>, guild:<id> or channel:<id>'})
		.optional()
		.describe('Only rules for this subject: everyone, user:<id>, guild:<id> or channel:<id>'),
	scope: z
		.string()
		.regex(VOICE_QOS_SCOPE_FILTER_PATTERN, {error: 'Use global, guild:<id> or channel:<id>'})
		.optional()
		.describe('Only rules in this scope: global, guild:<id> or channel:<id>'),
	effect: z.enum(VOICE_QOS_RULE_EFFECTS).optional().describe('Only rules with this effect'),
	active: z
		.enum(['true', 'false'])
		.optional()
		.describe('true for rules that have not expired, false for expired rules, absent for both'),
	cursor: SnowflakeStringType.optional().describe('Rule ID to continue after, from next_cursor'),
	limit: createQueryIntegerType({defaultValue: 50, minValue: 1, maxValue: 200}).describe('Most rules to return'),
});

export type ListVoiceQosRulesQuery = z.infer<typeof ListVoiceQosRulesQuery>;

export const VoiceQosNodeStatusResponse = z.object({
	server_id: z.string().describe('Voice server ID'),
	region_id: z.string().describe('Region of the voice server'),
	status: z
		.enum(VOICE_QOS_NODE_STATUSES)
		.describe('ok, unreachable, unsupported for a server without qos.v1, or error'),
	error: z.string().nullable().describe('Short error code when the status is not ok'),
});

export type VoiceQosNodeStatusResponse = z.infer<typeof VoiceQosNodeStatusResponse>;

export const VoiceQosModeReport = z.object({
	effective_mode: VoiceQosModeSchema.describe(
		'Highest mode among the servers that host the targets, or among every server when none is live',
	),
	node_modes: z
		.array(
			z.object({
				server_id: z.string(),
				mode: VoiceQosModeSchema.nullable().describe('Mode the server reports, or null when unknown'),
				frozen_by: VoiceQosFrozenBySchema.nullable().describe(
					'local when frozen on the server itself, node when frozen from the API, or null',
				),
				hosts_targets: z.boolean().describe('Whether a matched session is on this server'),
			}),
		)
		.describe('Mode of each voice server with qos.v1'),
	warning: z
		.enum(VOICE_QOS_RULE_WARNINGS)
		.nullable()
		.describe('targets_only_on_observe_nodes when an enforcing rule cannot act yet, or null'),
});

export type VoiceQosModeReport = z.infer<typeof VoiceQosModeReport>;

export const ListVoiceQosRulesResponse = z.object({
	rules: z.array(VoiceQosAdminRuleResponse),
	next_cursor: z.string().nullable().describe('Cursor for the next page, or null at the end'),
	hidden_dm_rules: z
		.number()
		.int()
		.min(0)
		.describe('Rules scoped to a direct message channel, left out without VOICE_QOS_DM_LIST'),
});

export type ListVoiceQosRulesResponse = z.infer<typeof ListVoiceQosRulesResponse>;

export const GetVoiceQosRuleResponse = z.object({
	rule: VoiceQosAdminRuleResponse,
});

export type GetVoiceQosRuleResponse = z.infer<typeof GetVoiceQosRuleResponse>;

export const SaveVoiceQosRuleResponse = z.object({
	rule: VoiceQosAdminRuleResponse,
	mode_report: VoiceQosModeReport,
});

export type SaveVoiceQosRuleResponse = z.infer<typeof SaveVoiceQosRuleResponse>;

export const DeleteVoiceQosRuleResponse = z.object({
	deleted: z.literal(true),
	rule: VoiceQosAdminRuleResponse.describe('The rule as it was before deletion'),
});

export type DeleteVoiceQosRuleResponse = z.infer<typeof DeleteVoiceQosRuleResponse>;

const FieldValueType = z.union([z.number(), z.string(), z.array(z.string()), z.null()]);

export const VoiceQosFieldDiff = z.object({
	field: z.string().describe('Policy field, such as screen_max_bitrate_bps'),
	before: FieldValueType.describe('Effective value now'),
	after: FieldValueType.describe('Effective value with the change'),
});

export type VoiceQosFieldDiff = z.infer<typeof VoiceQosFieldDiff>;

export const PreviewVoiceQosRuleRequest = z.object({
	rule: VoiceQosRuleCreateRequest.optional().describe('The rule as it would be saved, absent to preview a deletion'),
	replaces_rule_id: SnowflakeStringType.optional().describe('A stored rule the preview takes out first'),
});

export type PreviewVoiceQosRuleRequest = z.infer<typeof PreviewVoiceQosRuleRequest>;

export const PreviewVoiceQosRuleResponse = z.object({
	affected_sessions: z.number().int().describe('Live sessions whose effective policy would change'),
	affected_users: z.number().int().describe('Distinct people among them'),
	diffs: z
		.array(
			z.object({
				server_id: z.string(),
				room: z.string(),
				user_id: SnowflakeStringType,
				changes: z.array(VoiceQosFieldDiff),
			}),
		)
		.describe('Per session changes, at most 100'),
	truncated: z.boolean().describe('Whether more sessions changed than diffs lists'),
	nodes: z.array(VoiceQosNodeStatusResponse),
	mode_report: VoiceQosModeReport,
});

export type PreviewVoiceQosRuleResponse = z.infer<typeof PreviewVoiceQosRuleResponse>;

export const ResolveVoiceQosQuery = z.object({
	user_id: SnowflakeType.describe('Person to resolve for'),
	guild_id: SnowflakeType.optional().describe('Guild of the call, absent for a direct message call'),
	channel_id: SnowflakeType.describe('Voice channel or direct message channel'),
});

export type ResolveVoiceQosQuery = z.infer<typeof ResolveVoiceQosQuery>;

export const VoiceQosTraceCandidate = z.object({
	input: z.string().describe('Input kind: node, deny, cap, community, raise, entitlement, profile or none'),
	rule_id: SnowflakeStringType.nullable().describe('Voice quality rule behind the candidate, or null'),
	limit_rule_id: z.string().max(256).nullable().describe('Limit config rule behind an entitlement, or null'),
	value: FieldValueType,
	applied: z.boolean().describe('Whether the candidate decided the value'),
	note: z.string().nullable().describe('Why it was skipped or how it combined, or null'),
});

export type VoiceQosTraceCandidate = z.infer<typeof VoiceQosTraceCandidate>;

export const VoiceQosTraceEntry = z.object({
	field: z.string().describe('Policy field'),
	value: FieldValueType.describe('Effective value'),
	winner: z.string().describe('Input kind that decided the value'),
	candidates: z.array(VoiceQosTraceCandidate),
});

export type VoiceQosTraceEntry = z.infer<typeof VoiceQosTraceEntry>;

export const ResolveVoiceQosResponse = z.object({
	effective: VoiceQosRuleFieldsSchema.describe('Effective policy of a session with these ids'),
	tier: VoiceQosTierSchema,
	labels: z.array(z.string()),
	mode: VoiceQosModeSchema.describe('Default mode from the profile and rules, before node ceilings'),
	valid_until: z.string().nullable().describe('ISO 8601 timestamp when the result changes by itself, or null'),
	trace: z.array(VoiceQosTraceEntry),
	matched_rule_ids: z.array(SnowflakeStringType).describe('Rules that match, observe rules included'),
});

export type ResolveVoiceQosResponse = z.infer<typeof ResolveVoiceQosResponse>;

export const PutVoiceQosProfileRequest = VoiceQosProfileSchema;
export type PutVoiceQosProfileRequest = z.infer<typeof PutVoiceQosProfileRequest>;

export const VoiceQosProfileResponse = z.object({
	profile: VoiceQosProfileSchema,
});

export type VoiceQosProfileResponse = z.infer<typeof VoiceQosProfileResponse>;

const LocationFields = {
	server_id: z.string().describe('Voice server the session is on'),
	region_id: z.string().describe('Region of that voice server'),
	guild_id: SnowflakeStringType.nullable().describe('Guild of the room, or null for a direct message call'),
	channel_id: SnowflakeStringType.nullable().describe('Channel of the room'),
	dm: z.boolean().describe('Whether the room is a direct message or group direct message call'),
};

export const VoiceQosLiveSession = VoiceQosSessionTelemetrySchema.extend({
	...LocationFields,
	owner: z
		.string()
		.optional()
		.describe('Voice server that serves this connection when the room spans servers, from the home of the room'),
});

export type VoiceQosLiveSession = z.infer<typeof VoiceQosLiveSession>;

export const VoiceQosLiveTopology = z.object({
	home: z.string().describe('Voice server that hosts the room and its encryption group'),
	home_epoch: z.number().int(),
	topology_epoch: z.number().int(),
	satellites: z.array(z.string()).describe('Other voice servers that host some of its connections'),
	moving: z.boolean().describe('Whether a voice operations job has locked the room'),
});

export type VoiceQosLiveTopology = z.infer<typeof VoiceQosLiveTopology>;

export const VoiceQosLiveRoom = z.object({
	...LocationFields,
	room: z.string(),
	sessions: z.number().int(),
	users: z.number().int(),
	premium_streams: z.number().int().describe('Screen shares and cameras running above the standard tier'),
	highest_ladder_level: VoiceQosLadderLevelSchema.describe('Highest enforcement step any source in the room is on'),
	modes: z.array(VoiceQosModeSchema).describe('Modes of the sessions in the room'),
	topology: VoiceQosLiveTopology.nullable()
		.optional()
		.describe('Servers the room runs on when it spans more than one voice server or is being moved'),
});

export type VoiceQosLiveRoom = z.infer<typeof VoiceQosLiveRoom>;

export const ListVoiceQosLiveRoomsQuery = z.object({
	guild_id: SnowflakeType.optional().describe('Only rooms of this guild'),
	channel_id: SnowflakeType.optional().describe('Only the room of this channel'),
	server_id: createStringType(1, 64).optional().describe('Only rooms on this voice server'),
	tier: z.enum(VOICE_QOS_TIERS).optional().describe('Only rooms with a session at this tier'),
	min_class: z
		.string()
		.regex(new RegExp(`^[${VOICE_QOS_CLASS_MIN}-${VOICE_QOS_CLASS_MAX}]$`))
		.transform(Number)
		.optional()
		.describe('Only rooms with a session at this class or above'),
	include_dm: z
		.enum(['true', 'false'])
		.optional()
		.describe('true to include direct message calls, which needs voice:qos_dm:list'),
	cursor: z.string().max(4096).optional().describe('Cursor from next_cursor'),
	limit: createQueryIntegerType({defaultValue: 50, minValue: 1, maxValue: 200}),
});

export type ListVoiceQosLiveRoomsQuery = z.infer<typeof ListVoiceQosLiveRoomsQuery>;

export const ListVoiceQosLiveRoomsResponse = z.object({
	rooms: z.array(VoiceQosLiveRoom),
	next_cursor: z.string().nullable(),
	nodes: z.array(VoiceQosNodeStatusResponse),
});

export type ListVoiceQosLiveRoomsResponse = z.infer<typeof ListVoiceQosLiveRoomsResponse>;

const VoiceQosRoomType = z
	.string()
	.regex(VOICE_QOS_ROOM_PATTERN, {error: 'Use guild_<guild_id>_channel_<channel_id> or dm_channel_<channel_id>'})
	.describe('Room name: guild_<guild_id>_channel_<channel_id>, or dm_channel_<channel_id> for a direct message call');

export const VoiceQosLiveRoomParam = z.object({
	room: VoiceQosRoomType,
});

export const VoiceQosLiveSessionsResponse = z.object({
	sessions: z.array(VoiceQosLiveSession),
	topology: VoiceQosLiveTopology.nullable()
		.optional()
		.describe('Servers the room runs on, for a single room that spans servers or is being moved'),
	nodes: z.array(VoiceQosNodeStatusResponse),
});

export type VoiceQosLiveSessionsResponse = z.infer<typeof VoiceQosLiveSessionsResponse>;

export const VoiceQosLiveUserSessionsResponse = VoiceQosLiveSessionsResponse.extend({
	hidden_dm_sessions: z
		.number()
		.int()
		.min(0)
		.describe('Sessions of the person in direct message calls, left out without VOICE_QOS_DM_LIST'),
});

export type VoiceQosLiveUserSessionsResponse = z.infer<typeof VoiceQosLiveUserSessionsResponse>;

export const VoiceQosUserIdParam = z.object({
	user_id: SnowflakeType.describe('ID of the person'),
});

export const VoiceQosPremiumStream = z.object({
	...LocationFields,
	room: z.string(),
	user_id: SnowflakeStringType,
	connection_id: z.string(),
	tier: VoiceQosTierSchema,
	source: z.enum(['screen', 'camera']),
	codec: z.string(),
	premium: z.boolean().describe('Whether the server runs this screen share at the premium grant'),
	granted_bps: z.number().int().describe('Bitrate granted over every layer'),
	granted_framerate: z.number().int().describe('Highest frame rate granted on a layer'),
	granted_pixels: z.number().int().describe('Largest frame size granted on a layer, in pixels'),
	observed_bps: z.number().int().nullable().describe('Bitrate the server measures, or null before the first window'),
	observed_framerate: z.number().int().nullable().describe('Frame rate the server counts, or null'),
	observed_pixels: z.number().int().nullable().describe('Verified or attested frame size in pixels, or null'),
	size_grade: z
		.string()
		.nullable()
		.describe('How the frame size is known, such as verified, attested or declared, or null'),
	level: VoiceQosLadderLevelSchema.describe('Enforcement step the source is on'),
	cause: z.string().nullable().describe('Reason for that step, or null'),
	strikes: VoiceQosStrikesSchema,
	hold_until_ms: z
		.number()
		.int()
		.min(0)
		.nullable()
		.describe(
			'When the grant this stream started with ends after a lower entitlement, as Unix milliseconds, or null when nothing is held',
		),
});

export type VoiceQosPremiumStream = z.infer<typeof VoiceQosPremiumStream>;

export const ListVoiceQosPremiumStreamsResponse = z.object({
	streams: z.array(VoiceQosPremiumStream),
	nodes: z.array(VoiceQosNodeStatusResponse),
});

export type ListVoiceQosPremiumStreamsResponse = z.infer<typeof ListVoiceQosPremiumStreamsResponse>;

export const VoiceQosLiveActionRequest = z.object({
	action: z.enum(VOICE_QOS_LIVE_ACTIONS).describe('reset_strikes or clear_ladder'),
	room: VoiceQosRoomType.optional().describe('Only this room, absent for every room the person is in'),
});

export type VoiceQosLiveActionRequest = z.infer<typeof VoiceQosLiveActionRequest>;

export const VoiceQosLiveActionResponse = z.object({
	results: z.array(
		z.object({
			server_id: z.string(),
			room: z.string(),
			status: z.enum(VOICE_QOS_NODE_STATUSES),
			error: z.string().nullable(),
		}),
	),
	nodes: z.array(VoiceQosNodeStatusResponse).describe('Voice servers queried for the sessions of the person'),
	hidden_dm_rooms: z
		.number()
		.int()
		.min(0)
		.describe('Direct message calls of the person left alone without VOICE_QOS_DM_LIST'),
});

export type VoiceQosLiveActionResponse = z.infer<typeof VoiceQosLiveActionResponse>;

export const ListVoiceQosEventsQuery = z.object({
	user_id: SnowflakeType.optional().describe('Events of this person'),
	guild_id: SnowflakeType.optional().describe('Events in this guild'),
	channel_id: SnowflakeType.optional().describe('Events in this channel'),
	since: z.iso
		.datetime({offset: true})
		.optional()
		.describe('Oldest event to return, at most 30 days back (default 24 hours back)'),
	limit: createQueryIntegerType({defaultValue: 100, minValue: 1, maxValue: 500}),
});

export type ListVoiceQosEventsQuery = z.infer<typeof ListVoiceQosEventsQuery>;

export const ListVoiceQosEventsResponse = z.object({
	events: z.array(VoiceQosStoredEventSchema),
});

export type ListVoiceQosEventsResponse = z.infer<typeof ListVoiceQosEventsResponse>;

const PercentType = z.number().int().min(0).max(100);
const BudgetType = z.number().int().min(1).max(VOICE_QOS_NODE_EGRESS_MAX_BPS);
const GraceType = z.number().int().min(500).max(30_000);

export const VoiceQosNodeReserves = z
	.object({
		ingress_percent: PercentType.optional().describe('Ingress kept for class 3 and 4 publishers'),
		session_percent: PercentType.optional().describe('Session slots kept for class 3 and 4'),
	})
	.strict();

export type VoiceQosNodeReserves = z.infer<typeof VoiceQosNodeReserves>;

export const VoiceQosNodeThresholds = z
	.object({
		pace_permille: z.number().int().min(1_050).max(3_000).optional().describe('Overrun that starts pacing'),
		police_permille: z.number().int().min(1_050).max(5_000).optional().describe('Overrun that starts policing'),
		gross_permille: z.number().int().min(1_500).max(10_000).optional().describe('Overrun that closes at once'),
		grace_camera_ms: GraceType.optional().describe('Time a camera gets to follow a lower limit'),
		grace_screen_ms: GraceType.optional().describe('Time a web screen share gets to follow a lower limit'),
		grace_native_screen_ms: GraceType.optional().describe('Time a desktop screen share gets to follow a lower limit'),
		revoke_cooldown_ms: z
			.number()
			.int()
			.min(1_000)
			.max(600_000)
			.optional()
			.describe('First wait before a revoked source may publish again'),
	})
	.strict()
	.describe('Ladder thresholds in permille of the limit and timings in milliseconds. The server clamps them');

export type VoiceQosNodeThresholds = z.infer<typeof VoiceQosNodeThresholds>;

export const VoiceQosNodeGuard = z
	.object({
		start_below_top_percent: z
			.number()
			.int()
			.min(60)
			.max(95)
			.optional()
			.describe('Egress load at which new streams start one layer below the top'),
		over_budget_percent: z
			.number()
			.int()
			.min(80)
			.max(100)
			.optional()
			.describe('Egress load at which the guard steps one stream down each second'),
		recovery_below_percent: z
			.number()
			.int()
			.min(40)
			.max(90)
			.optional()
			.describe('Egress load under which the guard lifts one step each second'),
		refusal_lift_below_percent: z
			.number()
			.int()
			.min(60)
			.max(95)
			.optional()
			.describe('Egress load under which refused new streams are allowed again'),
		room_screen_share_percent: z
			.number()
			.int()
			.min(20)
			.max(80)
			.optional()
			.describe('Share of the egress budget one community voice channel may use for screen shares'),
		room_screen_recovery_below_percent: z
			.number()
			.int()
			.min(10)
			.max(70)
			.optional()
			.describe('Channel screen share under which its screen shares step back up'),
	})
	.strict()
	.describe('Egress guard thresholds in percent of the egress budget. An unordered set falls back to the defaults');

export type VoiceQosNodeGuard = z.infer<typeof VoiceQosNodeGuard>;

export const VoiceQosNodePolicyResponse = z.object({
	version: VoiceQosNodeVersionSchema.nullable().describe('Version of the stored policy, or null when none is stored'),
	mode: VoiceQosModeSchema.nullable().describe('Mode ceiling set from the API, or null for the env value'),
	frozen: z.boolean().describe('Whether the API froze every ladder on the server'),
	egress_budget_bps: z.number().int().nullable().describe('Egress budget, or null for the env bound'),
	ingress_budget_bps: z.number().int().nullable().describe('Ingress budget, or null for the env bound'),
	thresholds: VoiceQosNodeThresholds,
	reserves: VoiceQosNodeReserves,
	guard: VoiceQosNodeGuard,
	protected_share_max: z.number().int().nullable().describe('Most egress, in percent, protected for class 2 and up'),
	attestation_streams_max: z.number().int().nullable(),
});

export type VoiceQosNodePolicyResponse = z.infer<typeof VoiceQosNodePolicyResponse>;

export const UpdateVoiceQosNodeRequest = z
	.object({
		mode: VoiceQosModeSchema.nullish().describe('Mode ceiling, or null for the env value'),
		freeze: z.boolean().optional().describe('true freezes every ladder, false lifts a freeze set from the API'),
		egress_budget_bps: BudgetType.nullish().describe('Egress budget, lower than the env bound only, or null'),
		ingress_budget_bps: BudgetType.nullish().describe('Ingress budget, lower than the env bound only, or null'),
		thresholds: VoiceQosNodeThresholds.nullish().describe('Thresholds and timings to merge, or null to clear them all'),
		reserves: VoiceQosNodeReserves.nullish().describe('Reserves to merge, or null to clear them all'),
		guard: VoiceQosNodeGuard.nullish().describe('Egress guard thresholds to merge, or null to clear them all'),
		protected_share_max: PercentType.nullish(),
		attestation_streams_max: z.number().int().min(0).max(4096).nullish(),
	})
	.strict();

export type UpdateVoiceQosNodeRequest = z.infer<typeof UpdateVoiceQosNodeRequest>;

export const VoiceQosServerIdParam = z.object({
	server_id: createStringType(1, 64).describe('Voice server ID'),
});

const CountsType = z.record(z.string(), z.number().int());

export const VoiceQosNodeResponse = z.object({
	server_id: z.string(),
	region_id: z.string(),
	status: z.enum(VOICE_QOS_NODE_STATUSES),
	error: z.string().nullable(),
	capabilities: z.array(z.string()).describe('Capabilities the server reports, such as qos.v1'),
	mode: VoiceQosModeSchema.nullable().describe('Effective mode ceiling the server reports'),
	env_mode: VoiceQosModeSchema.nullable().describe('Mode the server was started with'),
	frozen_by: VoiceQosFrozenBySchema.nullable().describe(
		'local when frozen on the server itself, node when frozen from the API, or null. Only the server lifts a local freeze',
	),
	node_digest: VoiceQosNodeDigestSchema.nullable().describe('Digest of the node policy the server applied'),
	applied_policy: VoiceQosAppliedNodePolicySchema.nullable().describe('Node policy the server applied, after clamping'),
	policy_in_step: z
		.boolean()
		.nullable()
		.describe('Whether the server applied the stored policy version, or null when unknown'),
	bounds: VoiceQosNodeBoundsSchema.nullable().describe('Hard bounds the server reports from its env'),
	rooms: z.number().int().nullable(),
	sessions_by_tier: CountsType,
	sessions_by_class: CountsType,
	sources_by_level: CountsType,
	last_event_seq: z.number().int().nullable(),
	drift_sessions: z
		.number()
		.int()
		.nullable()
		.describe('Sessions the last reconcile found out of step and pushed again, or null before the first'),
	drift_checked_at: z.string().nullable().describe('ISO 8601 time of that reconcile, or null'),
	policy: VoiceQosNodePolicyResponse.describe('Node policy stored in the API'),
});

export type VoiceQosNodeResponse = z.infer<typeof VoiceQosNodeResponse>;

export const ListVoiceQosNodesResponse = z.object({
	nodes: z.array(VoiceQosNodeResponse),
});

export type ListVoiceQosNodesResponse = z.infer<typeof ListVoiceQosNodesResponse>;

export const UpdateVoiceQosNodeResponse = z.object({
	node: VoiceQosNodeResponse,
});

export type UpdateVoiceQosNodeResponse = z.infer<typeof UpdateVoiceQosNodeResponse>;

export const VoiceQosSummaryResponse = z.object({
	nodes_total: z.number().int(),
	nodes_reachable: z.number().int(),
	nodes_by_mode: CountsType,
	frozen_nodes: z.number().int(),
	local_freezes: z.number().int(),
	nodes_out_of_step: z.number().int().describe('Servers that applied a node policy version other than the stored one'),
	sessions_by_tier: CountsType,
	sessions_by_class: CountsType,
	sources_by_level: CountsType,
	drift_sessions: z.number().int(),
	outbox_depth: z.number().int().nullable(),
	active_rules: z.number().int(),
});

export type VoiceQosSummaryResponse = z.infer<typeof VoiceQosSummaryResponse>;

export const ReconcileVoiceQosRequest = z.object({
	scope: z
		.string()
		.regex(VOICE_QOS_RECONCILE_SCOPE_PATTERN, {
			error: 'Use all, node:<server_id>, user:<id>, guild:<id> or channel:<id>',
		})
		.describe('What to reconcile now: all, node:<server_id>, user:<id>, guild:<id> or channel:<id>'),
});

export type ReconcileVoiceQosRequest = z.infer<typeof ReconcileVoiceQosRequest>;

export const ReconcileVoiceQosResponse = z.object({
	scope: z.string(),
	queued: z.boolean(),
});

export type ReconcileVoiceQosResponse = z.infer<typeof ReconcileVoiceQosResponse>;

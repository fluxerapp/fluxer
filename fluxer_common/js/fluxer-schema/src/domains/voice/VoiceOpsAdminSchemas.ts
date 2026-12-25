// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	VOICE_OPS_ADMIN_STATES,
	VOICE_OPS_BREAKER_REASONS,
	VOICE_OPS_GRANULARITIES,
	VOICE_OPS_JOB_KINDS,
	VOICE_OPS_JOB_ORIGINS,
	VOICE_OPS_JOB_STATES,
	VOICE_OPS_LEGACY_MODES,
	VOICE_OPS_MIGRATE_MODES,
	VOICE_OPS_ON_DEADLINE,
	VOICE_OPS_PACE_KEYS,
	VOICE_OPS_PIN_MODES,
	VOICE_OPS_PIN_SUBJECT_KINDS,
	VOICE_OPS_ROOM_OUTCOMES,
	VOICE_OPS_ROOM_STEPS,
	VOICE_OPS_WEIGHT_KEYS,
	type VoiceOpsPaceKey,
	type VoiceOpsWeightKey,
} from '@fluxer/constants/src/VoiceOpsConstants';
import {
	MigLinkHealthSchema,
	VoiceOpsAutobalanceSchema,
	VoiceOpsBandSchema,
	VoiceOpsCanarySchema,
	VoiceOpsDrainRequest,
	VoiceOpsJobCreateRequest,
	VoiceOpsNodePatchRequest,
	VoiceOpsPaceSchema,
	VoiceOpsPinCreateRequest,
	VoiceOpsPinUpdateRequest,
	VoiceOpsScopeSchema,
	VoiceOpsSelectorSchema,
	VoiceOpsTargetSchema,
	VoiceOpsUndrainRequest,
	VoiceOpsWeightsSchema,
} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import {VOICE_QOS_ROOM_PATTERN} from '@fluxer/schema/src/domains/voice/VoiceQosAdminSchemas';
import {createQueryIntegerType} from '@fluxer/schema/src/primitives/QueryValidators';
import {createStringType, SnowflakeStringType, SnowflakeType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

export const VOICE_OPS_JOBS_PAGE_MAX = 100;
export const VOICE_OPS_EXPLAIN_PURPOSES = ['new_room', 'move'] as const;
export const VOICE_OPS_NODE_STATUSES = ['ok', 'unreachable', 'unsupported', 'error'] as const;
export const VOICE_OPS_CANARY_STATES = ['none', 'running', 'promoted', 'aborted'] as const;
export const VOICE_OPS_CANARY_NODE_OUTCOMES = ['evacuating', 'cordoned', 'unchanged', 'failed'] as const;
export const VOICE_OPS_EVACUATE_OUTCOMES = ['evacuating', 'unsupported', 'unreachable'] as const;

const Iso = z.string().describe('ISO 8601 timestamp');
const Count = z.number().int();

export const AdminVoiceOpsDrainRequest = VoiceOpsDrainRequest;
export type AdminVoiceOpsDrainRequest = z.infer<typeof AdminVoiceOpsDrainRequest>;
export const AdminVoiceOpsUndrainRequest = VoiceOpsUndrainRequest;
export type AdminVoiceOpsUndrainRequest = z.infer<typeof AdminVoiceOpsUndrainRequest>;
export const AdminVoiceOpsNodePatchRequest = VoiceOpsNodePatchRequest;
export type AdminVoiceOpsNodePatchRequest = z.infer<typeof AdminVoiceOpsNodePatchRequest>;
export const AdminVoiceOpsJobCreateRequest = VoiceOpsJobCreateRequest;
export type AdminVoiceOpsJobCreateRequest = z.infer<typeof AdminVoiceOpsJobCreateRequest>;
export const AdminVoiceOpsPinCreateRequest = VoiceOpsPinCreateRequest;
export type AdminVoiceOpsPinCreateRequest = z.infer<typeof AdminVoiceOpsPinCreateRequest>;
export const AdminVoiceOpsPinUpdateRequest = VoiceOpsPinUpdateRequest;
export type AdminVoiceOpsPinUpdateRequest = z.infer<typeof AdminVoiceOpsPinUpdateRequest>;
export const AdminVoiceOpsWeightsRequest = VoiceOpsWeightsSchema;
export type AdminVoiceOpsWeightsRequest = z.infer<typeof AdminVoiceOpsWeightsRequest>;
export const AdminVoiceOpsPaceLimitsRequest = VoiceOpsPaceSchema;
export type AdminVoiceOpsPaceLimitsRequest = z.infer<typeof AdminVoiceOpsPaceLimitsRequest>;
export const AdminVoiceOpsCanaryRequest = VoiceOpsCanarySchema;
export type AdminVoiceOpsCanaryRequest = z.infer<typeof AdminVoiceOpsCanaryRequest>;
export const AdminVoiceOpsAutobalanceRequest = VoiceOpsAutobalanceSchema;
export type AdminVoiceOpsAutobalanceRequest = z.infer<typeof AdminVoiceOpsAutobalanceRequest>;

export const AdminVoiceOpsServerIdParam = z.object({
	server_id: createStringType(1, 128).describe('Voice server ID'),
});

export const AdminVoiceOpsJobIdParam = z.object({
	job_id: SnowflakeType.describe('Voice operations job ID'),
});

export const AdminVoiceOpsPinIdParam = z.object({
	rule_id: SnowflakeType.describe('Placement pin ID'),
});

const RoomType = z
	.string()
	.regex(VOICE_QOS_ROOM_PATTERN, {error: 'Use guild_<guild_id>_channel_<channel_id> or dm_channel_<channel_id>'})
	.describe('Room name: guild_<guild_id>_channel_<channel_id>, or dm_channel_<channel_id> for a direct message call');

export const AdminVoiceOpsRoomParam = z.object({room: RoomType});

export const AdminVoiceOpsCancelRequest = z.strictObject({
	finish_in_flight: z
		.boolean()
		.optional()
		.describe('Let participant moves already under way finish before stopping. Defaults to true'),
});
export type AdminVoiceOpsCancelRequest = z.infer<typeof AdminVoiceOpsCancelRequest>;

export const AdminVoiceOpsRevertRequest = z.strictObject({
	dry_run: z.boolean().optional().describe('Plan the revert and return it without starting a job'),
	action_id: z
		.string()
		.min(1)
		.max(64)
		.regex(/^[A-Za-z0-9_-]+$/)
		.optional()
		.describe('Send the same value again to get the job of the first request instead of a second job'),
});
export type AdminVoiceOpsRevertRequest = z.infer<typeof AdminVoiceOpsRevertRequest>;

export const AdminVoiceOpsDeletePinQuery = z.object({
	version: z
		.string()
		.regex(/^[1-9][0-9]{0,14}$/, {error: 'Use the version of the pin you read'})
		.transform(Number)
		.describe('Version of the pin you read'),
});

export const AdminVoiceOpsListJobsQuery = z.object({
	state: z.enum(VOICE_OPS_JOB_STATES).optional().describe('Only jobs in this state'),
	kind: z.enum(VOICE_OPS_JOB_KINDS).optional().describe('Only jobs of this kind'),
	node: createStringType(1, 128).optional().describe('Only jobs that drain or move rooms off this voice server'),
	active: z.enum(['true', 'false']).optional().describe('Only jobs that are still running, paused or planned'),
	cursor: SnowflakeStringType.optional().describe('Job ID to continue after, from next_cursor'),
	limit: createQueryIntegerType({defaultValue: 50, minValue: 1, maxValue: VOICE_OPS_JOBS_PAGE_MAX}),
});
export type AdminVoiceOpsListJobsQuery = z.infer<typeof AdminVoiceOpsListJobsQuery>;

export const AdminVoiceOpsExplainQuery = z.object({
	room: RoomType.optional().describe('Live room to score as a move. Leave out to score a new room'),
	guild_id: SnowflakeType.optional().describe('Guild of a new room, for pins and spread'),
	channel_id: SnowflakeType.optional().describe('Channel of a new room, for pins'),
	region_id: createStringType(1, 64).optional().describe('Region the room should be in'),
});
export type AdminVoiceOpsExplainQuery = z.infer<typeof AdminVoiceOpsExplainQuery>;

const paceFields = Object.fromEntries(VOICE_OPS_PACE_KEYS.map((key) => [key, Count])) as Record<
	VoiceOpsPaceKey,
	typeof Count
>;
export const AdminVoiceOpsPace = z.object(paceFields);

const weightFields = Object.fromEntries(VOICE_OPS_WEIGHT_KEYS.map((key) => [key, Count])) as Record<
	VoiceOpsWeightKey,
	typeof Count
>;
export const AdminVoiceOpsWeights = z.object(weightFields);

export const AdminVoiceOpsNode = z.object({
	server_id: z.string(),
	region_id: z.string(),
	status: z.enum(VOICE_OPS_NODE_STATUSES).describe('Whether the API has a fresh report from the server'),
	up: z.boolean(),
	self_draining: z.boolean().describe('Whether the server itself is stopping'),
	admin_state: z.enum(VOICE_OPS_ADMIN_STATES).describe('Operator state of the server'),
	admin_state_reason: z.string().nullable(),
	admin_state_by: z.string().nullable(),
	admin_state_at: Iso.nullable(),
	reported_state: z.enum(VOICE_OPS_ADMIN_STATES).nullable().describe('Operator state the server last reported'),
	migrate_mode: z.enum(VOICE_OPS_MIGRATE_MODES),
	labels: z.array(z.string()).describe('Labels, also the pools the server is in'),
	build: z.string().nullable(),
	canary: z.boolean(),
	capabilities: z.array(z.string()),
	migrate_capable: z.boolean(),
	sessions: Count.nullable(),
	sessions_max: Count.nullable().describe(
		'The session budget placement uses, from the server report, or null before its first report',
	),
	egress_bps: Count.nullable(),
	egress_budget_bps: Count.nullable(),
	utilisation_permille: Count.nullable().describe('Highest of sessions, egress and ingress use, in thousandths'),
	rooms: Count.nullable(),
	spanned_rooms: Count.nullable(),
	links: Count.nullable(),
	reservations: Count.nullable(),
	running_jobs: z.array(SnowflakeStringType).describe('Jobs that drain this server or move rooms off it'),
});
export type AdminVoiceOpsNode = z.infer<typeof AdminVoiceOpsNode>;

export const AdminVoiceOpsListNodesResponse = z.object({
	nodes: z.array(AdminVoiceOpsNode),
	moves_enabled: z.boolean().describe('Whether calls may be moved between voice servers at all'),
	api_ready: z.boolean().describe('Whether every API server runs a build that can move calls'),
	lagging_api_pods: z.array(z.string()).describe('API servers whose build can not move calls yet'),
});
export type AdminVoiceOpsListNodesResponse = z.infer<typeof AdminVoiceOpsListNodesResponse>;

export const AdminVoiceOpsMovesRequest = z.object({
	enabled: z.boolean().describe('Whether calls may be moved between voice servers'),
});
export type AdminVoiceOpsMovesRequest = z.infer<typeof AdminVoiceOpsMovesRequest>;

export const AdminVoiceOpsMovesResponse = z.object({
	moves_enabled: z.boolean().describe('Whether calls may be moved between voice servers at all'),
});
export type AdminVoiceOpsMovesResponse = z.infer<typeof AdminVoiceOpsMovesResponse>;

export const AdminVoiceOpsEvacuateResponse = z.object({
	server_id: z.string(),
	outcome: z
		.enum(VOICE_OPS_EVACUATE_OUTCOMES)
		.describe(
			'evacuating: the server closes every call and stops. unsupported: its build has no evacuate call. unreachable: it did not answer',
		),
});
export type AdminVoiceOpsEvacuateResponse = z.infer<typeof AdminVoiceOpsEvacuateResponse>;

export const AdminVoiceOpsNodeResponse = z.object({node: AdminVoiceOpsNode});
export type AdminVoiceOpsNodeResponse = z.infer<typeof AdminVoiceOpsNodeResponse>;

export const AdminVoiceOpsPlannedTarget = z.object({server_id: z.string(), region_id: z.string(), score: Count});

export const AdminVoiceOpsPlannedRoom = z.object({
	room: z.string(),
	guild_id: SnowflakeStringType.nullable(),
	dm: z.boolean(),
	source: z.string(),
	source_region: z.string(),
	kind: z.enum(['move', 'span', 'collapse']),
	targets: z.array(AdminVoiceOpsPlannedTarget),
	participants: Count.nullable().describe('Connections moved for a split, or null for the whole room'),
	hand_home: z.boolean(),
	seamless: Count,
	legacy: Count,
	egress_bps: Count,
	ingress_bps: Count,
	cross_region: z.boolean(),
	added_delay_ms: Count,
});

export const AdminVoiceOpsPlanWarning = z.object({
	code: z.enum([
		'legacy_participants',
		'observe_target',
		'persistent_span',
		'dm_calls',
		'dm_calls_left_out',
		'cross_region',
		'link_capacity',
		'deadline_risk',
	]),
	room: z.string().nullable(),
	count: Count.nullable(),
	hidden: Count.nullable().describe(
		'For dm_calls, how many of the direct message calls in the plan are hidden without VOICE_QOS_DM_LIST',
	),
	media_stops: z.boolean().nullable(),
	target: z.string().nullable(),
	from: z.string().nullable(),
	to: z.string().nullable(),
	added_ms: Count.nullable(),
	ingress_bps: Count.nullable(),
	expected_s: Count.nullable(),
	deadline_s: Count.nullable(),
	message: z.string().describe('What the warning means, in plain words'),
});
export type AdminVoiceOpsPlanWarning = z.infer<typeof AdminVoiceOpsPlanWarning>;

export const AdminVoiceOpsPlan = z.object({
	rooms: z.array(AdminVoiceOpsPlannedRoom),
	skipped: z.array(z.object({room: z.string(), reason: z.string()})),
	hidden_dm_rooms: Count.describe(
		'Direct message calls the plan moves or skips that are hidden without VOICE_QOS_DM_LIST',
	),
	warnings: z.array(AdminVoiceOpsPlanWarning),
	per_target: z.record(z.string(), z.object({rooms: Count, sessions: Count})),
	clients: z.object({seamless: Count, legacy: Count}),
	class_mix: z.record(z.string(), Count),
	link_bps: Count,
	expected_seconds: Count,
	pace: AdminVoiceOpsPace,
});
export type AdminVoiceOpsPlan = z.infer<typeof AdminVoiceOpsPlan>;

export const AdminVoiceOpsCounters = z.object({
	rooms_total: Count,
	rooms_done: Count,
	rooms_failed: Count,
	rooms_skipped: Count,
	participants_moved: Count,
	legacy_moved: Count,
	fell_back: Count,
	fresh_groups: Count,
});

export const AdminVoiceOpsJob = z.object({
	job_id: SnowflakeStringType,
	kind: z.enum(VOICE_OPS_JOB_KINDS),
	state: z.enum(VOICE_OPS_JOB_STATES),
	origin: z.enum(VOICE_OPS_JOB_ORIGINS),
	actor_id: SnowflakeStringType.nullable(),
	actor_cause: z.string().nullable().describe('What started a job that no person started'),
	reason: z.string(),
	action_id: z.string().nullable(),
	granularity: z.enum(VOICE_OPS_GRANULARITIES),
	selector_fields: z
		.record(z.string(), Count)
		.describe('Selector field names with how many values each holds. The values are on the rooms route'),
	target: VoiceOpsTargetSchema.nullable(),
	scope: VoiceOpsScopeSchema.nullable(),
	band: VoiceOpsBandSchema.nullable(),
	max_moves: Count.nullable(),
	legacy: z.enum(VOICE_OPS_LEGACY_MODES),
	deadline_s: Count.nullable(),
	on_deadline: z.enum(VOICE_OPS_ON_DEADLINE),
	pace: AdminVoiceOpsPace,
	follow: z.boolean(),
	drain: z.object({server_id: z.string(), region_id: z.string(), mode: z.enum(['wait', 'move'])}).nullable(),
	canary: z.boolean(),
	revert_of: SnowflakeStringType.nullable(),
	counters: AdminVoiceOpsCounters,
	breaker: z
		.object({
			reason: z.enum(VOICE_OPS_BREAKER_REASONS),
			percent: z.number(),
			at: Iso,
			target: z.string().nullable(),
		})
		.nullable()
		.describe('Why the job paused itself'),
	deadline_at: Iso.nullable(),
	created_at: Iso,
	updated_at: Iso,
	finished_at: Iso.nullable(),
	version: Count,
});
export type AdminVoiceOpsJob = z.infer<typeof AdminVoiceOpsJob>;

export const AdminVoiceOpsJobResponse = z.object({job: AdminVoiceOpsJob});
export type AdminVoiceOpsJobResponse = z.infer<typeof AdminVoiceOpsJobResponse>;

export const AdminVoiceOpsJobResult = z.object({
	job: AdminVoiceOpsJob.nullable().describe('The job, or null for a dry run or when there was nothing to do'),
	plan: AdminVoiceOpsPlan.nullable(),
	dry_run: z.boolean(),
	existing: z.boolean().describe('Whether action_id matched an earlier request, so no new job was made'),
});
export type AdminVoiceOpsJobResult = z.infer<typeof AdminVoiceOpsJobResult>;

export const AdminVoiceOpsDrainResponse = AdminVoiceOpsJobResult.extend({node: AdminVoiceOpsNode.nullable()});
export type AdminVoiceOpsDrainResponse = z.infer<typeof AdminVoiceOpsDrainResponse>;

export const AdminVoiceOpsListJobsResponse = z.object({
	jobs: z.array(AdminVoiceOpsJob),
	next_cursor: SnowflakeStringType.nullable(),
});
export type AdminVoiceOpsListJobsResponse = z.infer<typeof AdminVoiceOpsListJobsResponse>;

export const AdminVoiceOpsJobRoom = z.object({
	room: z.string(),
	guild_id: SnowflakeStringType.nullable(),
	channel_id: SnowflakeStringType.nullable(),
	dm: z.boolean(),
	source: z.string(),
	source_region: z.string(),
	targets: z.array(AdminVoiceOpsPlannedTarget),
	target: z.string().nullable(),
	target_region: z.string().nullable(),
	step: z.enum(VOICE_OPS_ROOM_STEPS),
	step_at: Iso,
	attempts: Count,
	outcome: z.enum(VOICE_OPS_ROOM_OUTCOMES).nullable(),
	participants: Count.nullable(),
	moved: Count,
	seamless: Count,
	fell_back: Count,
	fresh_group: z.boolean(),
	locked_by: z.string().nullable(),
	abort_reason: z.string().nullable(),
});

export const AdminVoiceOpsJobRoomsResponse = z.object({
	job_id: SnowflakeStringType,
	selector: VoiceOpsSelectorSchema.nullable(),
	rooms: z.array(AdminVoiceOpsJobRoom),
	hidden_dm_rooms: Count,
});
export type AdminVoiceOpsJobRoomsResponse = z.infer<typeof AdminVoiceOpsJobRoomsResponse>;

export const AdminVoiceOpsTopologyNode = z.object({
	server_id: z.string(),
	status: z.enum(VOICE_OPS_NODE_STATUSES),
	error: z.string().nullable(),
	role: z.enum(['home', 'satellite', 'preparing']).nullable(),
	topology_epoch: Count.nullable(),
	home_epoch: Count.nullable(),
	held: z.boolean().nullable(),
	lagging: z.array(z.string()),
	owners: z.array(
		z.object({
			user_id: SnowflakeStringType,
			conn: z.string(),
			owner: z.string(),
			owner_epoch: Count,
			phase: z.string().nullable(),
		}),
	),
	links: z.array(MigLinkHealthSchema),
});

export const AdminVoiceOpsTopologyResponse = z.object({
	room: z.string(),
	home: z.string().nullable(),
	home_region: z.string().nullable(),
	home_epoch: Count.nullable(),
	topology_epoch: Count.nullable(),
	satellites: z.array(z.object({server_id: z.string(), region_id: z.string(), purpose: z.string(), since: Iso})),
	span_until: Iso.nullable(),
	job_id: SnowflakeStringType.nullable(),
	move_lock: z.object({job_id: z.string(), origin: z.string(), drain: z.boolean()}).nullable(),
	nodes: z.array(AdminVoiceOpsTopologyNode),
});
export type AdminVoiceOpsTopologyResponse = z.infer<typeof AdminVoiceOpsTopologyResponse>;

export const AdminVoiceOpsExplainNode = z.object({
	server_id: z.string(),
	region_id: z.string(),
	eligible: z.boolean(),
	failed: z.array(z.string()).describe('Hard filters the server failed'),
	utilisation_permille: Count.nullable(),
	terms: AdminVoiceOpsWeights.describe('Score terms before weighting'),
	score: Count.describe('Lower is better'),
});

export const AdminVoiceOpsExplainResponse = z.object({
	room: z.string().nullable(),
	purpose: z.enum(VOICE_OPS_EXPLAIN_PURPOSES),
	weights: AdminVoiceOpsWeights,
	nodes: z.array(AdminVoiceOpsExplainNode),
});
export type AdminVoiceOpsExplainResponse = z.infer<typeof AdminVoiceOpsExplainResponse>;

export const AdminVoiceOpsPin = z.object({
	rule_id: SnowflakeStringType,
	subject: z.object({kind: z.enum(VOICE_OPS_PIN_SUBJECT_KINDS), id: SnowflakeStringType}),
	target: VoiceOpsTargetSchema,
	mode: z.enum(VOICE_OPS_PIN_MODES),
	note: z.string().nullable(),
	expires_at: Iso.nullable(),
	active: z.boolean(),
	created_by: SnowflakeStringType.nullable(),
	created_at: Iso,
	updated_by: SnowflakeStringType.nullable(),
	updated_at: Iso,
	version: Count,
});
export type AdminVoiceOpsPin = z.infer<typeof AdminVoiceOpsPin>;

export const AdminVoiceOpsListPinsResponse = z.object({
	pins: z.array(AdminVoiceOpsPin),
	hidden_dm_pins: Count.describe('Pins on direct message calls, left out without VOICE_QOS_DM_LIST'),
	weights: AdminVoiceOpsWeights,
});
export type AdminVoiceOpsListPinsResponse = z.infer<typeof AdminVoiceOpsListPinsResponse>;

export const AdminVoiceOpsPinResponse = z.object({
	pin: AdminVoiceOpsPin,
	job: AdminVoiceOpsJob.nullable().describe('The job enforce_now started, if any'),
	job_error: z
		.string()
		.nullable()
		.describe('Error code when enforce_now could not start a job, such as VOICE_MOVES_DISABLED'),
});
export type AdminVoiceOpsPinResponse = z.infer<typeof AdminVoiceOpsPinResponse>;

export const AdminVoiceOpsWeightsResponse = z.object({weights: AdminVoiceOpsWeights});
export type AdminVoiceOpsWeightsResponse = z.infer<typeof AdminVoiceOpsWeightsResponse>;

export const AdminVoiceOpsPaceLimitsResponse = z.object({pace_limits: AdminVoiceOpsPace});
export type AdminVoiceOpsPaceLimitsResponse = z.infer<typeof AdminVoiceOpsPaceLimitsResponse>;

export const AdminVoiceOpsCanaryResponse = z.object({
	canary: VoiceOpsCanarySchema.nullable(),
	state: z.enum(VOICE_OPS_CANARY_STATES),
	version: Count,
	by: z.string().nullable(),
	at: Iso.nullable(),
	cause: z.string().nullable().describe('Why the canary was stopped, when its guard stopped it'),
	fill_job_id: SnowflakeStringType.nullable(),
	nodes: z
		.array(
			z.object({
				server_id: z.string(),
				outcome: z
					.enum(VOICE_OPS_CANARY_NODE_OUTCOMES)
					.describe(
						'evacuating: a drain moves its calls away. cordoned: it takes no new calls. unchanged: it was already out of new calls and kept its state. failed: it could not be held out of new calls or is gone',
					),
				job_id: SnowflakeStringType.nullable(),
			}),
		)
		.describe('What an abort did on each canary server'),
});
export type AdminVoiceOpsCanaryResponse = z.infer<typeof AdminVoiceOpsCanaryResponse>;

export const AdminVoiceOpsAutobalanceResponse = z.object({
	autobalance: VoiceOpsAutobalanceSchema.nullable(),
	version: Count,
	by: z.string().nullable(),
	at: Iso.nullable(),
	last_job_id: SnowflakeStringType.nullable(),
	pace_limits: AdminVoiceOpsPace,
});
export type AdminVoiceOpsAutobalanceResponse = z.infer<typeof AdminVoiceOpsAutobalanceResponse>;

// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	VOICE_MIGRATE_SPAN_SATELLITES_ENVELOPE,
	VOICE_OPS_ACTION_ID_MAX_LENGTH,
	VOICE_OPS_ADMIN_STATES,
	VOICE_OPS_CLIENT_MIX,
	VOICE_OPS_DEADLINE_MAX_S,
	VOICE_OPS_DRAIN_MODES,
	VOICE_OPS_GRANULARITIES,
	VOICE_OPS_LEGACY_MODES,
	VOICE_OPS_MAX_MOVES_MAX,
	VOICE_OPS_MIGRATE_MODES,
	VOICE_OPS_ON_DEADLINE,
	VOICE_OPS_OPERATOR_STATES,
	VOICE_OPS_PACE_KEYS,
	VOICE_OPS_PACE_MAXIMA,
	VOICE_OPS_PIN_MODES,
	VOICE_OPS_PIN_SUBJECT_KINDS,
	VOICE_OPS_REASON_MAX_LENGTH,
	VOICE_OPS_SELECTOR_LIST_MAX,
	VOICE_OPS_SPAN_TTL_MAX_S,
	VOICE_OPS_TOPOLOGY_PURPOSES,
	VOICE_OPS_UNDRAIN_REBALANCE,
	VOICE_OPS_WEIGHT_KEYS,
	VOICE_OPS_WEIGHT_MAX,
	type VoiceOpsPaceKey,
	type VoiceOpsWeightKey,
} from '@fluxer/constants/src/VoiceOpsConstants';
import {VOICE_QOS_CLASS_MAX, VOICE_QOS_CLASS_MIN} from '@fluxer/constants/src/VoiceQosConstants';
import {SnowflakeStringType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

const ServerIdSchema = z
	.string()
	.min(1)
	.max(128)
	.regex(/^[A-Za-z0-9._-]+$/)
	.describe('Voice server id');
const RegionIdSchema = z
	.string()
	.min(1)
	.max(64)
	.regex(/^[A-Za-z0-9_-]+$/)
	.describe('Voice region id');
const LabelSchema = z
	.string()
	.min(1)
	.max(64)
	.regex(/^[a-z0-9][a-z0-9._-]*$/)
	.describe('Node label, also the pool name');
const RoomNameSchema = z
	.string()
	.min(1)
	.max(128)
	.regex(/^[A-Za-z0-9_]+$/)
	.describe('Voice room name');
const MoveIdSchema = z
	.string()
	.min(1)
	.max(64)
	.regex(/^[A-Za-z0-9_-]+$/);
const ConnSchema = z
	.string()
	.min(1)
	.max(32)
	.regex(/^[a-z0-9-]+$/);
const ClassSchema = z.number().int().min(VOICE_QOS_CLASS_MIN).max(VOICE_QOS_CLASS_MAX);
const CountSchema = z.number().int().min(0);
const EpochSchema = z.number().int().min(0);

export const VoiceOpsAdminStateSchema = z.enum(VOICE_OPS_ADMIN_STATES);
export const VoiceOpsOperatorStateSchema = z.enum(VOICE_OPS_OPERATOR_STATES);
export const VoiceOpsMigrateModeSchema = z.enum(VOICE_OPS_MIGRATE_MODES);
export const VoiceOpsGranularitySchema = z.enum(VOICE_OPS_GRANULARITIES);
export const VoiceOpsLegacyModeSchema = z.enum(VOICE_OPS_LEGACY_MODES);
export const VoiceOpsOnDeadlineSchema = z.enum(VOICE_OPS_ON_DEADLINE);
export const VoiceOpsTopologyPurposeSchema = z.enum(VOICE_OPS_TOPOLOGY_PURPOSES);

function list<T extends z.ZodType>(item: T) {
	return z.array(item).min(1).max(VOICE_OPS_SELECTOR_LIST_MAX);
}

const selectorFields = {
	nodes: list(ServerIdSchema).optional(),
	regions: list(RegionIdSchema).optional(),
	pools: list(LabelSchema).optional(),
	rooms: list(RoomNameSchema).optional(),
	guilds: list(SnowflakeStringType).optional(),
	channels: list(SnowflakeStringType).optional(),
	dm_calls: list(SnowflakeStringType).optional(),
	users: list(SnowflakeStringType).optional(),
	min_class: ClassSchema.optional(),
	max_class: ClassSchema.optional(),
	has_screen: z.boolean().optional(),
	has_video: z.boolean().optional(),
	client_mix: z.enum(VOICE_OPS_CLIENT_MIX).optional(),
	fraction: z.number().int().min(1).max(100).optional(),
	max_rooms: z.number().int().min(1).optional(),
	max_participants: z.number().int().min(1).optional(),
	sessions_max: z.number().int().min(1).optional(),
};

function classOrder(selector: {min_class?: number; max_class?: number}): boolean {
	return (
		selector.min_class === undefined || selector.max_class === undefined || selector.min_class <= selector.max_class
	);
}

export const VoiceOpsSelectorBaseSchema = z
	.strictObject(selectorFields)
	.refine(classOrder, {error: 'min_class must not be above max_class', path: ['min_class']});
export type VoiceOpsSelectorBase = z.infer<typeof VoiceOpsSelectorBaseSchema>;

export const VoiceOpsSelectorSchema = z
	.strictObject({...selectorFields, exclude: VoiceOpsSelectorBaseSchema.optional()})
	.refine(classOrder, {error: 'min_class must not be above max_class', path: ['min_class']});
export type VoiceOpsSelector = z.infer<typeof VoiceOpsSelectorSchema>;

export const VoiceOpsTargetSchema = z.union([
	z.strictObject({nodes: z.array(ServerIdSchema).min(1).max(64)}),
	z.strictObject({pool: LabelSchema}),
	z.strictObject({region: RegionIdSchema}),
	z.strictObject({auto: z.literal(true), allow_cross_region: z.boolean().optional()}),
]);
export type VoiceOpsTarget = z.infer<typeof VoiceOpsTargetSchema>;

const paceFields = Object.fromEntries(
	VOICE_OPS_PACE_KEYS.map((key) => [key, z.number().int().min(1).max(VOICE_OPS_PACE_MAXIMA[key]).optional()]),
) as Record<VoiceOpsPaceKey, z.ZodOptional<z.ZodNumber>>;

export const VoiceOpsPaceSchema = z.strictObject(paceFields);
export type VoiceOpsPaceInput = z.infer<typeof VoiceOpsPaceSchema>;

const ActionIdSchema = z
	.string()
	.min(1)
	.max(VOICE_OPS_ACTION_ID_MAX_LENGTH)
	.regex(/^[A-Za-z0-9_-]+$/);

export const VoiceOpsOptionsSchema = z.strictObject({
	legacy: VoiceOpsLegacyModeSchema.optional(),
	deadline_s: z.number().int().min(1).max(VOICE_OPS_DEADLINE_MAX_S).optional(),
	on_deadline: VoiceOpsOnDeadlineSchema.optional(),
	pace: VoiceOpsPaceSchema.optional(),
	follow: z.boolean().optional(),
	dry_run: z.boolean().optional(),
	action_id: ActionIdSchema.optional(),
	allow_lower_bounds: z.boolean().optional(),
	allow_mode_change: z.boolean().optional(),
	span_ttl_s: z.number().int().min(60).max(VOICE_OPS_SPAN_TTL_MAX_S).optional(),
});
export type VoiceOpsOptions = z.infer<typeof VoiceOpsOptionsSchema>;

export const VoiceOpsBandSchema = z
	.strictObject({
		high: z.number().int().min(1).max(100).optional(),
		low: z.number().int().min(0).max(99).optional(),
		spread: z.number().int().min(1).max(100).optional(),
	})
	.refine((band) => band.high === undefined || band.low === undefined || band.low < band.high, {
		error: 'low must be below high',
		path: ['low'],
	});
export type VoiceOpsBand = z.infer<typeof VoiceOpsBandSchema>;

export const VoiceOpsScopeSchema = z.strictObject({
	regions: z.array(RegionIdSchema).min(1).max(64).optional(),
	pools: z.array(LabelSchema).min(1).max(64).optional(),
});
export type VoiceOpsScope = z.infer<typeof VoiceOpsScopeSchema>;

export const VoiceOpsJobCreateRequest = z
	.strictObject({
		kind: z.enum(['move', 'rebalance', 'collapse']),
		selector: VoiceOpsSelectorSchema,
		target: VoiceOpsTargetSchema.optional(),
		granularity: VoiceOpsGranularitySchema.optional(),
		options: VoiceOpsOptionsSchema.optional(),
		scope: VoiceOpsScopeSchema.optional(),
		band: VoiceOpsBandSchema.optional(),
		max_moves: z.number().int().min(1).max(VOICE_OPS_MAX_MOVES_MAX).optional(),
	})
	.refine((body) => body.kind !== 'move' || body.target !== undefined, {
		error: 'A move needs a target',
		path: ['target'],
	})
	.refine((body) => body.kind !== 'collapse' || body.granularity !== 'participants', {
		error: 'A collapse gathers whole rooms',
		path: ['granularity'],
	});
export type VoiceOpsJobCreateRequest = z.infer<typeof VoiceOpsJobCreateRequest>;

export const VoiceOpsDrainRequest = z
	.strictObject({
		mode: z.enum(VOICE_OPS_DRAIN_MODES),
		target: VoiceOpsTargetSchema.optional(),
		deadline_s: z.number().int().min(60).max(VOICE_OPS_DEADLINE_MAX_S).optional(),
		on_deadline: VoiceOpsOnDeadlineSchema.optional(),
		pace: VoiceOpsPaceSchema.optional(),
		dry_run: z.boolean().optional(),
		action_id: ActionIdSchema.optional(),
	})
	.refine((body) => body.mode === 'move' || (body.deadline_s === undefined && body.on_deadline === undefined), {
		error: 'A waiting drain has no deadline',
		path: ['deadline_s'],
	})
	.refine((body) => body.mode === 'move' || body.target === undefined, {
		error: 'A waiting drain moves no calls',
		path: ['target'],
	});
export type VoiceOpsDrainRequest = z.infer<typeof VoiceOpsDrainRequest>;

export const VoiceOpsUndrainRequest = z.strictObject({
	rebalance: z.enum(VOICE_OPS_UNDRAIN_REBALANCE).optional(),
	dry_run: z.boolean().optional(),
	action_id: ActionIdSchema.optional(),
});
export type VoiceOpsUndrainRequest = z.infer<typeof VoiceOpsUndrainRequest>;

export const VoiceOpsNodePatchRequest = z
	.strictObject({
		state: VoiceOpsOperatorStateSchema.optional(),
		labels: z.array(LabelSchema).max(16).optional(),
		migrate_mode: VoiceOpsMigrateModeSchema.optional(),
	})
	.refine((body) => Object.values(body).some((value) => value !== undefined), {error: 'Nothing to change'});
export type VoiceOpsNodePatchRequest = z.infer<typeof VoiceOpsNodePatchRequest>;

export const VoiceOpsPinSubjectSchema = z.strictObject({
	kind: z.enum(VOICE_OPS_PIN_SUBJECT_KINDS),
	id: SnowflakeStringType,
});

export const VoiceOpsPinCreateRequest = z.strictObject({
	subject: VoiceOpsPinSubjectSchema,
	target: VoiceOpsTargetSchema,
	mode: z.enum(VOICE_OPS_PIN_MODES),
	enforce_now: z.boolean().optional(),
	expires_at: z.iso.datetime().optional(),
	note: z.string().max(VOICE_OPS_REASON_MAX_LENGTH).optional(),
});
export type VoiceOpsPinCreateRequest = z.infer<typeof VoiceOpsPinCreateRequest>;

export const VoiceOpsPinUpdateRequest = z.strictObject({
	version: z.number().int().min(1),
	target: VoiceOpsTargetSchema.optional(),
	mode: z.enum(VOICE_OPS_PIN_MODES).optional(),
	expires_at: z.iso.datetime().nullable().optional(),
	note: z.string().max(VOICE_OPS_REASON_MAX_LENGTH).nullable().optional(),
});
export type VoiceOpsPinUpdateRequest = z.infer<typeof VoiceOpsPinUpdateRequest>;

const weightFields = Object.fromEntries(
	VOICE_OPS_WEIGHT_KEYS.map((key) => [key, z.number().int().min(0).max(VOICE_OPS_WEIGHT_MAX).optional()]),
) as Record<VoiceOpsWeightKey, z.ZodOptional<z.ZodNumber>>;

export const VoiceOpsWeightsSchema = z.strictObject(weightFields);

export const VoiceOpsCanarySchema = z.strictObject({
	build: z.string().min(1).max(128),
	nodes: z.array(ServerIdSchema).min(1).max(64),
	weight_percent: z.number().int().min(0).max(100),
	fill_rooms: z.boolean(),
	guard: z.strictObject({
		fell_back_permille: z.number().int().min(1).max(1000),
		failure_permille: z.number().int().min(1).max(1000),
	}),
});
export type VoiceOpsCanary = z.infer<typeof VoiceOpsCanarySchema>;

export const VoiceOpsAutobalanceSchema = z.strictObject({
	enabled: z.boolean(),
	scope: VoiceOpsScopeSchema.optional(),
	band: VoiceOpsBandSchema.optional(),
	interval_s: z.number().int().min(60).max(86_400),
	max_moves: z.number().int().min(1).max(VOICE_OPS_MAX_MOVES_MAX).optional(),
});
export type VoiceOpsAutobalance = z.infer<typeof VoiceOpsAutobalanceSchema>;

export const VoiceRoomTopologySatelliteSchema = z.strictObject({
	server_id: ServerIdSchema,
	region_id: RegionIdSchema,
	purpose: VoiceOpsTopologyPurposeSchema,
	since: z.number().int().min(0),
});

export const VoiceRoomTopologySchema = z.strictObject({
	home: ServerIdSchema,
	home_region: RegionIdSchema,
	home_epoch: z.number().int().min(1),
	topology_epoch: z.number().int().min(1),
	satellites: z.array(VoiceRoomTopologySatelliteSchema).max(VOICE_MIGRATE_SPAN_SATELLITES_ENVELOPE),
	owners_hint: z.record(z.string().regex(/^u:[1-9][0-9]{0,19}$/), ServerIdSchema),
	job_id: z
		.string()
		.regex(/^[1-9][0-9]{0,19}$/)
		.optional(),
	span_until: z.number().int().min(0).optional(),
});
export type VoiceRoomTopology = z.infer<typeof VoiceRoomTopologySchema>;

const XWingPublicKeySchema = z.string().regex(/^[A-Za-z0-9_-]{1621}[AQgw]$/);

export const MigPreparedSchema = z.strictObject({hpke_public_key: XWingPublicKeySchema});
export const MigSpanReadySchema = z.strictObject({
	topology_epoch: EpochSchema,
	snapshot_schema: z.number().int().min(1).max(65_535),
	snapshot_bytes: CountSchema,
});
export const MigHandedOffSchema = z.strictObject({handoff_seq: CountSchema});

export const MIG_PARTICIPANT_OUTCOMES = [
	'started',
	'legacy_queued',
	'not_owner',
	'unknown',
	'in_flight',
	'dave_behind',
] as const;

export const MigParticipantResultsSchema = z.strictObject({
	results: z.array(z.strictObject({conn: ConnSchema, outcome: z.enum(MIG_PARTICIPANT_OUTCOMES)})).max(64),
});

export const MIG_STANDBY_OUTCOMES = ['held', 'not_owner', 'legacy', 'expired', 'unknown'] as const;

export const MigStandbyResultsSchema = z.strictObject({
	results: z.array(z.strictObject({conn: ConnSchema, outcome: z.enum(MIG_STANDBY_OUTCOMES)})).max(64),
});

export const MigLeaseResultsSchema = z.strictObject({
	results: z.array(z.strictObject({room: RoomNameSchema, outcome: z.enum(['renewed', 'not_home', 'stale_epoch'])})),
});

export const MIG_PARTICIPANT_PHASES = [
	'steady',
	'offered',
	'bound',
	'aligned',
	'swapped',
	'switched',
	'cut',
	'released',
	'cancelled',
	'rescued',
] as const;

export const MigOwnerEntrySchema = z.strictObject({
	user_id: SnowflakeStringType,
	conn: ConnSchema,
	owner: ServerIdSchema,
	owner_epoch: EpochSchema,
	phase: z.enum(MIG_PARTICIPANT_PHASES).optional(),
	move_id: MoveIdSchema.optional(),
});
export type MigOwnerEntry = z.infer<typeof MigOwnerEntrySchema>;

export const MigRoomRoleSchema = z.enum(['home', 'satellite', 'preparing']);

export const MigLinkHealthSchema = z.strictObject({
	peer: ServerIdSchema,
	state: z.enum(['connecting', 'up', 'relinking', 'lapsed', 'closed']),
	rtt_ms: CountSchema,
	send_bps: CountSchema,
	receive_bps: CountSchema,
	loss_permille: z.number().int().min(0).max(1000),
	certificate_hashes: z.array(z.string().regex(/^[0-9a-f]{64}$/)).max(2),
	lapsed_for_ms: CountSchema.optional(),
	vouch_ack_age_ms: CountSchema.optional(),
	silent_for_ms: CountSchema.optional(),
});
export type MigLinkHealth = z.infer<typeof MigLinkHealthSchema>;

export const MigRoomStatusSchema = z.strictObject({
	room: RoomNameSchema,
	role: MigRoomRoleSchema,
	topology_epoch: EpochSchema,
	home_epoch: EpochSchema,
	held: z.boolean(),
	lagging: z.array(ServerIdSchema).max(VOICE_MIGRATE_SPAN_SATELLITES_ENVELOPE),
	owners: z.array(MigOwnerEntrySchema),
	fresh_group_move: MoveIdSchema.optional(),
});

export const MigStatusReplySchema = z.strictObject({
	boot_id: z.string().min(1).max(64),
	admin_state: VoiceOpsAdminStateSchema,
	migrate_mode: VoiceOpsMigrateModeSchema,
	room: MigRoomStatusSchema.optional(),
	links: z.array(MigLinkHealthSchema),
});
export type MigStatusReply = z.infer<typeof MigStatusReplySchema>;

export const MigRoomInventorySchema = z.strictObject({
	room: RoomNameSchema,
	role: MigRoomRoleSchema,
	topology_epoch: EpochSchema,
	home_epoch: EpochSchema,
	sessions: z.partialRecord(z.enum(['seamless', 'legacy']), CountSchema),
	native_desktop_sessions: CountSchema,
	publishers: z.record(z.string().max(32), CountSchema),
	ingress_bps: CountSchema,
	egress_bps: CountSchema,
	classes: z.record(z.string().max(1), CountSchema),
	links: z.number().int().min(0).max(VOICE_MIGRATE_SPAN_SATELLITES_ENVELOPE),
	dave_epoch: EpochSchema,
	dave_round: EpochSchema.optional(),
	move_id: MoveIdSchema.optional(),
	owner_digest: z.string().max(64),
	ssrcs: z.array(z.number().int().min(1).max(4_294_967_295)).optional(),
});
export type MigRoomInventory = z.infer<typeof MigRoomInventorySchema>;

export const MigInventoryPageSchema = z.strictObject({
	rooms: z.array(MigRoomInventorySchema).max(200),
	next_cursor: z.string().max(512).optional(),
});
export type MigInventoryPage = z.infer<typeof MigInventoryPageSchema>;

export const MIG_EVENT_KINDS = [
	'owner_change',
	'outcome',
	'handoff',
	'promotion',
	'hold',
	'lagging',
	'link_state',
	'fallback',
	'ssrc_clash',
] as const;

export const MigEventSchema = z.strictObject({
	seq: z.number().int().min(1),
	at_ms: CountSchema,
	kind: z.enum(MIG_EVENT_KINDS),
	room: RoomNameSchema,
	move_id: MoveIdSchema.optional(),
	conn: ConnSchema.optional(),
	node: ServerIdSchema.optional(),
	owner_epoch: EpochSchema.optional(),
	home_epoch: EpochSchema.optional(),
	outcome: z.string().max(32).optional(),
});

export const MigEventsPageSchema = z.strictObject({
	events: z.array(MigEventSchema).max(500),
	next_seq: CountSchema,
	oldest_seq: CountSchema,
	truncated: z.boolean(),
});

export const MigRefusalSchema = z.discriminatedUnion('error', [
	z.strictObject({error: z.literal('not_home'), home: ServerIdSchema, home_epoch: EpochSchema}),
	z.strictObject({error: z.literal('stale_epoch'), topology_epoch: EpochSchema}),
	z.strictObject({error: z.literal('stale_fence'), fence: EpochSchema}),
	z.strictObject({error: z.literal('ssrc_clash'), ssrcs: z.array(z.number().int().min(0)).max(1024)}),
	z.strictObject({error: z.literal('not_active'), admin_state: VoiceOpsAdminStateSchema}),
	z.strictObject({error: z.literal('migrate_off')}),
	z.strictObject({error: z.literal('migrate_manual')}),
	z.strictObject({error: z.literal('capacity')}),
	z.strictObject({error: z.literal('unknown_room')}),
	z.strictObject({error: z.literal('unknown_move')}),
	z.strictObject({error: z.literal('link_incompatible')}),
	z.strictObject({error: z.literal('expired')}),
	z.strictObject({error: z.literal('bad_request')}),
]);
export type MigRefusal = z.infer<typeof MigRefusalSchema>;

export const MigPingFieldsSchema = z.object({
	boot_id: z.string().min(1).max(64),
	build: z.string().max(128),
	admin_state: VoiceOpsAdminStateSchema,
	migrate_mode: VoiceOpsMigrateModeSchema,
	rooms: CountSchema,
	spanned_rooms: CountSchema,
	links: CountSchema,
	reservations: CountSchema,
});
export type MigPingFields = z.infer<typeof MigPingFieldsSchema>;

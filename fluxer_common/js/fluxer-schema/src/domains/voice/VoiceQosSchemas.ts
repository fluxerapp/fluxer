// SPDX-License-Identifier: AGPL-3.0-or-later

import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {
	VOICE_QOS_AUDIO_FIELDS,
	VOICE_QOS_CAP_CLASSES,
	VOICE_QOS_CLASS_MAX,
	VOICE_QOS_CLASS_MIN,
	VOICE_QOS_EVENT_KINDS,
	VOICE_QOS_EVENT_SOURCES,
	VOICE_QOS_EVENTS_PAGE_MAX,
	VOICE_QOS_EXEMPTABLE_CAP_CLASSES,
	VOICE_QOS_EXTRA_ACLS,
	VOICE_QOS_FIELD_FLOORS,
	VOICE_QOS_FIELD_MAXIMA,
	VOICE_QOS_FIELD_SOURCE,
	VOICE_QOS_LABELS_MAX,
	VOICE_QOS_LADDER_LEVELS,
	VOICE_QOS_LAYERS_HARD_MAX,
	VOICE_QOS_MODE_DEFAULT,
	VOICE_QOS_MODES,
	VOICE_QOS_PRIORITY_CLASS_MIN,
	VOICE_QOS_PUBLIC_REASONS,
	VOICE_QOS_REASONS,
	VOICE_QOS_RESOLUTION_TRUST_DEFAULT,
	VOICE_QOS_RESOLUTION_TRUSTS,
	VOICE_QOS_ROOM_FIELDS,
	VOICE_QOS_RULE_EFFECTS,
	VOICE_QOS_RULE_EXPIRY_MAX_MS,
	VOICE_QOS_RULE_MODES,
	VOICE_QOS_RULE_NOTE_MAX_LENGTH,
	VOICE_QOS_RULE_SCOPE_KINDS,
	VOICE_QOS_RULE_SUBJECT_KINDS,
	VOICE_QOS_SESSION_NUMERIC_FIELDS,
	VOICE_QOS_SESSIONS_PAGE_MAX,
	VOICE_QOS_SOURCES,
	VOICE_QOS_TIERS,
	type VoiceQosAudioField,
	type VoiceQosCapClass,
	type VoiceQosExemptableCapClass,
	type VoiceQosMode,
	type VoiceQosPublicReason,
	type VoiceQosResolutionTrust,
	type VoiceQosRoomField,
	type VoiceQosRuleEffect,
	type VoiceQosRuleMode,
	type VoiceQosRuleScopeKind,
	type VoiceQosRuleSubjectKind,
	type VoiceQosSessionNumericField,
	type VoiceQosSource,
} from '@fluxer/constants/src/VoiceQosConstants';
import {SnowflakeStringType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {schemaMetadata} from '@fluxer/schema/src/SchemaMetadata';
import {z} from 'zod';

type VoiceQosLimitField = VoiceQosSessionNumericField | VoiceQosRoomField;

const LIMIT_FIELDS: ReadonlyArray<VoiceQosLimitField> = [...VOICE_QOS_SESSION_NUMERIC_FIELDS, ...VOICE_QOS_ROOM_FIELDS];

export const VoiceQosModeSchema = z.enum(VOICE_QOS_MODES);
export const VoiceQosResolutionTrustSchema = z.enum(VOICE_QOS_RESOLUTION_TRUSTS);
export const VoiceQosTierSchema = z.enum(VOICE_QOS_TIERS);
export const VoiceQosSourceSchema = z.enum(VOICE_QOS_SOURCES);
export const VoiceQosReasonSchema = z.enum(VOICE_QOS_REASONS);
export const VoiceQosPublicReasonSchema = z.enum(VOICE_QOS_PUBLIC_REASONS);
export const VoiceQosRuleEffectSchema = z.enum(VOICE_QOS_RULE_EFFECTS);
export const VoiceQosCapClassSchema = z.enum(VOICE_QOS_CAP_CLASSES);
export const VoiceQosExemptableCapClassSchema = z.enum(VOICE_QOS_EXEMPTABLE_CAP_CLASSES);
export const VoiceQosRuleModeSchema = z.enum(VOICE_QOS_RULE_MODES);
export const VoiceQosAudioFieldSchema = z.enum(VOICE_QOS_AUDIO_FIELDS);

const LimitValueSchema = z.number().int().min(0);

const fieldEntries = Object.fromEntries(
	LIMIT_FIELDS.map((field) => [field, LimitValueSchema.optional().describe(`Limit for ${field}`)]),
) as Record<VoiceQosLimitField, z.ZodOptional<typeof LimitValueSchema>>;

export const VoiceQosRuleFieldsSchema = z
	.strictObject({
		...fieldEntries,
		class: z
			.number()
			.int()
			.min(VOICE_QOS_CLASS_MIN)
			.max(VOICE_QOS_CLASS_MAX)
			.optional()
			.describe('Priority class from 0 for background to 4 for critical'),
		resolution_trust: VoiceQosResolutionTrustSchema.optional().describe('Trust a source needs for its resolution'),
		mode: VoiceQosModeSchema.optional().describe('Default enforcement mode for the sessions the rule matches'),
		deny: z
			.array(VoiceQosSourceSchema)
			.max(VOICE_QOS_SOURCES.length)
			.optional()
			.describe('Sources the matched sessions may not publish'),
	})
	.describe('Sparse map of quality of service fields');

export const VoiceQosRuleSubjectSchema = z.object({
	kind: z.enum(VOICE_QOS_RULE_SUBJECT_KINDS).describe('Kind of subject the rule applies to'),
	id: SnowflakeStringType.nullish().describe('Id of the user, community or channel, absent for everyone'),
});

export const VoiceQosRuleScopeSchema = z.object({
	kind: z.enum(VOICE_QOS_RULE_SCOPE_KINDS).describe('Where the rule applies'),
	id: SnowflakeStringType.nullish().describe('Id of the community or channel, absent for global'),
});

const IsoDateTimeSchema = z.iso.datetime({offset: true});

const ruleWriteFields = {
	subject: VoiceQosRuleSubjectSchema,
	scope: VoiceQosRuleScopeSchema,
	effect: VoiceQosRuleEffectSchema.describe('Whether the rule raises or caps the fields it names'),
	fields: VoiceQosRuleFieldsSchema,
	cap_class: VoiceQosCapClassSchema.nullish().describe('Kind of cap, required on cap rules'),
	exempt_caps: z
		.array(VoiceQosExemptableCapClassSchema)
		.max(VOICE_QOS_EXEMPTABLE_CAP_CLASSES.length)
		.optional()
		.describe('Cap kinds a raise for a user skips'),
	bypass_community: z
		.array(VoiceQosAudioFieldSchema)
		.max(VOICE_QOS_AUDIO_FIELDS.length)
		.optional()
		.describe('Audio fields a raise lifts past the channel bitrate'),
	mode: VoiceQosRuleModeSchema.optional().describe('Whether the rule acts or is only shown in the explain trace'),
	note: z.string().max(VOICE_QOS_RULE_NOTE_MAX_LENGTH).nullish().describe('Staff note, never shown to users'),
	public_reason: VoiceQosPublicReasonSchema.optional().describe('Reason code shown to users when the rule binds'),
	expires_at: IsoDateTimeSchema.nullish().describe('When the rule stops applying, at most 365 days ahead'),
};

export const VoiceQosRuleCreateRequest = z.object(ruleWriteFields);
export type VoiceQosRuleCreateRequest = z.infer<typeof VoiceQosRuleCreateRequest>;

export const VoiceQosRuleUpdateRequest = z.object({
	subject: ruleWriteFields.subject.optional(),
	scope: ruleWriteFields.scope.optional(),
	effect: ruleWriteFields.effect.optional(),
	fields: ruleWriteFields.fields.optional(),
	cap_class: ruleWriteFields.cap_class,
	exempt_caps: ruleWriteFields.exempt_caps,
	bypass_community: ruleWriteFields.bypass_community,
	mode: ruleWriteFields.mode,
	note: ruleWriteFields.note,
	public_reason: ruleWriteFields.public_reason,
	expires_at: ruleWriteFields.expires_at,
	version: z.number().int().min(1).describe('Version the change is based on'),
});
export type VoiceQosRuleUpdateRequest = z.infer<typeof VoiceQosRuleUpdateRequest>;

export const VoiceQosRuleDeleteRequest = z.object({
	version: z.number().int().min(1).describe('Version the deletion is based on'),
});
export type VoiceQosRuleDeleteRequest = z.infer<typeof VoiceQosRuleDeleteRequest>;

export interface VoiceQosNormalizedFields extends Partial<Record<VoiceQosLimitField, number>> {
	class?: number;
	resolution_trust?: VoiceQosResolutionTrust;
	mode?: VoiceQosMode;
	deny?: Array<VoiceQosSource>;
}

export interface VoiceQosNormalizedRule {
	subject: {kind: VoiceQosRuleSubjectKind; id: string | null};
	scope: {kind: VoiceQosRuleScopeKind; id: string | null};
	effect: VoiceQosRuleEffect;
	fields: VoiceQosNormalizedFields;
	cap_class: VoiceQosCapClass | null;
	exempt_caps: Array<VoiceQosExemptableCapClass>;
	bypass_community: Array<VoiceQosAudioField>;
	mode: VoiceQosRuleMode;
	note: string | null;
	public_reason: VoiceQosPublicReason;
	expires_at: number | null;
}

export type VoiceQosRuleProblem =
	| 'subject_id'
	| 'scope_id'
	| 'pair'
	| 'channel_outside_guild'
	| 'channel_unknown'
	| 'fields_empty'
	| 'below_floor'
	| 'above_maximum'
	| 'zero_not_deny'
	| 'room_field'
	| 'deny_on_raise'
	| 'cap_class'
	| 'exempt_caps'
	| 'bypass_community'
	| 'expiry_past'
	| 'expiry_too_far';

export interface VoiceQosRuleIssue {
	problem: VoiceQosRuleProblem;
	path: Array<string>;
}

export type VoiceQosRuleNormalization =
	| {ok: true; rule: VoiceQosNormalizedRule}
	| {ok: false; issues: Array<VoiceQosRuleIssue>};

export interface VoiceQosRuleNormalizationContext {
	now: number;
	channelGuildId?: (channelId: string) => string | null | undefined;
}

type RuleDraft = Omit<VoiceQosRuleCreateRequest, 'expires_at'> & {expires_at?: string | number | null};

function normalizeTarget(
	target: {kind: VoiceQosRuleSubjectKind | VoiceQosRuleScopeKind; id?: string | null},
	path: 'subject' | 'scope',
	issues: Array<VoiceQosRuleIssue>,
): string | null {
	const needsId = target.kind !== 'everyone' && target.kind !== 'global';
	const id = target.id ?? null;
	if (needsId !== (id !== null)) {
		issues.push({problem: path === 'subject' ? 'subject_id' : 'scope_id', path: [path, 'id']});
	}
	return needsId ? id : null;
}

function normalizePair(
	draft: RuleDraft,
	context: VoiceQosRuleNormalizationContext,
	issues: Array<VoiceQosRuleIssue>,
): Pick<VoiceQosNormalizedRule, 'subject' | 'scope'> {
	const subjectId = normalizeTarget(draft.subject, 'subject', issues);
	const scopeId = normalizeTarget(draft.scope, 'scope', issues);
	const subject = {kind: draft.subject.kind, id: subjectId};
	const scope = {kind: draft.scope.kind, id: scopeId};
	switch (subject.kind) {
		case 'user':
		case 'everyone':
			return {subject, scope};
		case 'guild':
			if (scope.kind === 'global' || (scope.kind === 'guild' && scope.id === subject.id)) {
				return {subject: {kind: 'everyone', id: null}, scope: {kind: 'guild', id: subject.id}};
			}
			issues.push({problem: 'pair', path: ['scope']});
			return {subject, scope};
		case 'channel': {
			if (scope.kind === 'global' || (scope.kind === 'channel' && scope.id === subject.id)) {
				return {subject: {kind: 'everyone', id: null}, scope: {kind: 'channel', id: subject.id}};
			}
			if (scope.kind === 'guild' && subject.id !== null) {
				const owner = context.channelGuildId?.(subject.id);
				if (owner === undefined) {
					issues.push({problem: 'channel_unknown', path: ['subject', 'id']});
				} else if (owner !== scope.id) {
					issues.push({problem: 'channel_outside_guild', path: ['scope', 'id']});
				}
				return {subject: {kind: 'everyone', id: null}, scope: {kind: 'channel', id: subject.id}};
			}
			issues.push({problem: 'pair', path: ['scope']});
			return {subject, scope};
		}
	}
}

function isRoomField(field: VoiceQosLimitField): field is VoiceQosRoomField {
	return (VOICE_QOS_ROOM_FIELDS as ReadonlyArray<string>).includes(field);
}

function normalizeFields(
	draft: RuleDraft,
	subjectKind: VoiceQosRuleSubjectKind,
	issues: Array<VoiceQosRuleIssue>,
): VoiceQosNormalizedFields {
	const input = draft.fields;
	const fields: VoiceQosNormalizedFields = {};
	const deny = new Set<VoiceQosSource>(input.deny ?? []);
	if (deny.size > 0 && draft.effect !== 'cap') issues.push({problem: 'deny_on_raise', path: ['fields', 'deny']});
	for (const field of LIMIT_FIELDS) {
		const value = input[field];
		if (value === undefined) continue;
		const path = ['fields', field];
		if (isRoomField(field) && (draft.effect !== 'cap' || subjectKind === 'user')) {
			issues.push({problem: 'room_field', path});
			continue;
		}
		const source = VOICE_QOS_FIELD_SOURCE[field as VoiceQosSessionNumericField];
		if (value === 0) {
			if (draft.effect === 'cap' && source !== undefined) deny.add(source);
			else issues.push({problem: 'zero_not_deny', path});
			continue;
		}
		if (value < VOICE_QOS_FIELD_FLOORS[field]) {
			issues.push({problem: 'below_floor', path});
			continue;
		}
		if (value > VOICE_QOS_FIELD_MAXIMA[field]) {
			issues.push({problem: 'above_maximum', path});
			continue;
		}
		fields[field] = value;
	}
	for (const source of deny) {
		for (const field of VOICE_QOS_SESSION_NUMERIC_FIELDS) {
			if (VOICE_QOS_FIELD_SOURCE[field] === source) delete fields[field];
		}
	}
	if (input.class !== undefined) fields.class = input.class;
	if (input.resolution_trust !== undefined) fields.resolution_trust = input.resolution_trust;
	if (input.mode !== undefined) fields.mode = input.mode;
	if (deny.size > 0) fields.deny = VOICE_QOS_SOURCES.filter((source) => deny.has(source));
	if (Object.keys(fields).length === 0 && !issues.some((issue) => issue.path[0] === 'fields')) {
		issues.push({problem: 'fields_empty', path: ['fields']});
	}
	return fields;
}

function normalizeExpiry(
	value: string | number | null | undefined,
	now: number,
	issues: Array<VoiceQosRuleIssue>,
): number | null {
	if (value === undefined || value === null) return null;
	const at = typeof value === 'number' ? value : Date.parse(value);
	if (!Number.isFinite(at) || at <= now) {
		issues.push({problem: 'expiry_past', path: ['expires_at']});
	} else if (at - now > VOICE_QOS_RULE_EXPIRY_MAX_MS) {
		issues.push({problem: 'expiry_too_far', path: ['expires_at']});
	}
	return at;
}

export function normalizeVoiceQosRule(
	draft: RuleDraft,
	context: VoiceQosRuleNormalizationContext,
): VoiceQosRuleNormalization {
	const issues: Array<VoiceQosRuleIssue> = [];
	const originalSubject = draft.subject.kind;
	const {subject, scope} = normalizePair(draft, context, issues);
	const fields = normalizeFields(draft, originalSubject, issues);
	const capClass = draft.cap_class ?? null;
	if ((draft.effect === 'cap') !== (capClass !== null)) issues.push({problem: 'cap_class', path: ['cap_class']});
	const exemptCaps = VOICE_QOS_EXEMPTABLE_CAP_CLASSES.filter((entry) => draft.exempt_caps?.includes(entry));
	if (exemptCaps.length > 0 && (draft.effect !== 'raise' || originalSubject !== 'user')) {
		issues.push({problem: 'exempt_caps', path: ['exempt_caps']});
	}
	const bypass = VOICE_QOS_AUDIO_FIELDS.filter((entry) => draft.bypass_community?.includes(entry));
	if (bypass.length > 0 && (draft.effect !== 'raise' || bypass.some((field) => fields[field] === undefined))) {
		issues.push({problem: 'bypass_community', path: ['bypass_community']});
	}
	const expiresAt = normalizeExpiry(draft.expires_at, context.now, issues);
	if (issues.length > 0) return {ok: false, issues};
	return {
		ok: true,
		rule: {
			subject,
			scope,
			effect: draft.effect,
			fields,
			cap_class: capClass,
			exempt_caps: exemptCaps,
			bypass_community: bypass,
			mode: draft.mode ?? 'enforce',
			note: draft.note ?? null,
			public_reason: draft.public_reason ?? 'staff',
			expires_at: expiresAt,
		},
	};
}

export function voiceQosRuleIssuesToZod(issues: ReadonlyArray<VoiceQosRuleIssue>): z.ZodError {
	return new z.ZodError(
		issues.map((issue) => ({
			code: 'custom' as const,
			message: ValidationErrorCodes.INVALID_FORMAT,
			path: issue.path,
			input: undefined,
			params: {problem: issue.problem},
		})),
	);
}

export function voiceQosRuleExtraAcls(
	rule: Pick<VoiceQosNormalizedRule, 'subject' | 'effect' | 'fields' | 'bypass_community'>,
): Array<string> {
	const extras: Array<string> = [];
	const priority =
		rule.effect === 'raise' &&
		rule.subject.kind !== 'user' &&
		rule.fields.class !== undefined &&
		rule.fields.class >= VOICE_QOS_PRIORITY_CLASS_MIN;
	if (priority) extras.push(VOICE_QOS_EXTRA_ACLS.PRIORITY_GRANT);
	if (rule.bypass_community.length > 0) extras.push(VOICE_QOS_EXTRA_ACLS.COMMUNITY_BYPASS);
	return extras;
}

export const VoiceQosRuleResponse = z.object({
	rule_id: SnowflakeStringType.describe('Rule id'),
	subject: VoiceQosRuleSubjectSchema,
	scope: VoiceQosRuleScopeSchema,
	effect: VoiceQosRuleEffectSchema,
	fields: VoiceQosRuleFieldsSchema,
	cap_class: VoiceQosCapClassSchema.nullable(),
	exempt_caps: z.array(VoiceQosExemptableCapClassSchema),
	bypass_community: z.array(VoiceQosAudioFieldSchema),
	mode: VoiceQosRuleModeSchema,
	note: z.string().nullable(),
	public_reason: VoiceQosPublicReasonSchema,
	expires_at: z.string().nullable().describe('ISO 8601 expiry, or null'),
	created_by: SnowflakeStringType.nullable(),
	created_at: z.string().describe('ISO 8601 creation time'),
	updated_by: SnowflakeStringType.nullable(),
	updated_at: z.string().describe('ISO 8601 time of the last change'),
	version: z.number().int().min(1),
});
export type VoiceQosRuleResponse = z.infer<typeof VoiceQosRuleResponse>;

const PercentSchema = z.number().int().min(0).max(100);

export const VoiceQosClassSettingsSchema = z.object({
	weight: z.number().int().min(1).max(1000).describe('Share weight on contended resources'),
	grace_multiplier: z.number().min(1).max(4).describe('Multiplier on the compliance grace'),
});

export const DEFAULT_VOICE_QOS_CLASS_SETTINGS = [
	{weight: 1, grace_multiplier: 1},
	{weight: 2, grace_multiplier: 1},
	{weight: 3, grace_multiplier: 1.5},
	{weight: 4, grace_multiplier: 2},
	{weight: 5, grace_multiplier: 2},
] as const satisfies ReadonlyArray<z.infer<typeof VoiceQosClassSettingsSchema>>;

const TraitSchema = z
	.string()
	.trim()
	.toLowerCase()
	.min(1)
	.max(64)
	.regex(/^[a-z0-9_:-]+$/u);

export const VoiceQosLadderSchema = z.object({
	window_ms: z.number().int().min(250).max(10_000).default(1_000),
	grace_camera_ms: z.number().int().min(0).max(30_000).default(3_000),
	grace_web_screen_ms: z.number().int().min(0).max(30_000).default(3_000),
	grace_native_screen_ms: z.number().int().min(0).max(30_000).default(6_000),
	ack_grace_ms: z.number().int().min(0).max(5_000).default(500),
	pace_ratio_percent: z.number().int().min(101).max(300).default(115),
	police_ratio_percent: z.number().int().min(101).max(500).default(150),
	gross_overrun_ratio_percent: z.number().int().min(150).max(1_000).default(300),
	policy_dwell_ms: z.number().int().min(0).max(120_000).default(10_000),
	revoke_cooldown_ms: z.number().int().min(1_000).max(3_600_000).default(60_000),
	revoke_cooldown_max_ms: z.number().int().min(1_000).max(3_600_000).default(600_000),
	strike_ttl_ms: z.number().int().min(10_000).max(86_400_000).default(600_000),
	entitlement_decrease_hold_ms: z.number().int().min(0).max(86_400_000).default(1_800_000),
});

export const VoiceQosAttestationSchema = z.object({
	streams_max: z.number().int().min(0).max(4_096).default(64),
	viewers_per_round: z.number().int().min(1).max(8).default(3),
	min_distinct_users: z.number().int().min(2).max(8).default(2),
	rounds: z.number().int().min(1).max(20).default(3),
	tolerance_percent: z.number().int().min(0).max(100).default(5),
	interval_ms: z.number().int().min(1_000).max(60_000).default(5_000),
});

export const VoiceQosReservesSchema = z.object({
	ingress_reserve_percent: z.number().int().min(0).max(50).default(10),
	session_reserve_percent: z.number().int().min(0).max(20).default(2),
	reserve_trigger_percent: z.number().int().min(50).max(100).default(90),
});

export const VoiceQosProfileDefaultsSchema = z.object({
	screen_max_layers: z.number().int().min(1).max(VOICE_QOS_LAYERS_HARD_MAX).default(VOICE_QOS_LAYERS_HARD_MAX),
	camera_max_layers: z.number().int().min(1).max(VOICE_QOS_LAYERS_HARD_MAX).default(VOICE_QOS_LAYERS_HARD_MAX),
	resolution_trust: VoiceQosResolutionTrustSchema.default(VOICE_QOS_RESOLUTION_TRUST_DEFAULT),
	egress_max_bps: z
		.number()
		.int()
		.min(VOICE_QOS_FIELD_FLOORS.egress_max_bps)
		.max(VOICE_QOS_FIELD_MAXIMA.egress_max_bps)
		.nullable()
		.default(null),
});

export const VoiceQosProfileSchema = z
	.object({
		mode: VoiceQosModeSchema.default(VOICE_QOS_MODE_DEFAULT).describe('Default enforcement mode of every session'),
		classes: z
			.array(VoiceQosClassSettingsSchema)
			.length(VOICE_QOS_CLASS_MAX + 1)
			.default(DEFAULT_VOICE_QOS_CLASS_SETTINGS.map((entry) => ({...entry}))),
		trait_classes: z
			.record(TraitSchema, z.number().int().min(VOICE_QOS_CLASS_MIN).max(VOICE_QOS_CLASS_MAX))
			.default({})
			.refine((value) => Object.keys(value).length <= 64, {message: ValidationErrorCodes.INVALID_FORMAT})
			.register(schemaMetadata, {preserveEmptyValues: true}),
		reserves: VoiceQosReservesSchema.prefault({}),
		ladder: VoiceQosLadderSchema.prefault({}),
		stream_attestation: VoiceQosAttestationSchema.prefault({}),
		protected_share_max: PercentSchema.default(40).describe('Share of the egress budget priority streams may hold'),
		defaults: VoiceQosProfileDefaultsSchema.prefault({}),
	})
	.superRefine((profile, ctx) => {
		if (profile.ladder.revoke_cooldown_max_ms < profile.ladder.revoke_cooldown_ms) {
			ctx.addIssue({
				code: 'custom',
				message: ValidationErrorCodes.INVALID_FORMAT,
				path: ['ladder', 'revoke_cooldown_max_ms'],
			});
		}
		if (profile.ladder.police_ratio_percent < profile.ladder.pace_ratio_percent) {
			ctx.addIssue({
				code: 'custom',
				message: ValidationErrorCodes.INVALID_FORMAT,
				path: ['ladder', 'police_ratio_percent'],
			});
		}
		if (profile.stream_attestation.min_distinct_users > profile.stream_attestation.viewers_per_round) {
			ctx.addIssue({
				code: 'custom',
				message: ValidationErrorCodes.INVALID_FORMAT,
				path: ['stream_attestation', 'min_distinct_users'],
			});
		}
	});

export type VoiceQosProfile = z.infer<typeof VoiceQosProfileSchema>;

export const DEFAULT_VOICE_QOS_PROFILE: VoiceQosProfile = VoiceQosProfileSchema.parse({});

export const VoiceQosLadderLevelSchema = z.enum(VOICE_QOS_LADDER_LEVELS);
export const VoiceQosEventKindSchema = z.enum(VOICE_QOS_EVENT_KINDS);
export const VoiceQosEventSourceSchema = z.enum(VOICE_QOS_EVENT_SOURCES);

export const VoiceQosNodeVersionSchema = z.object({
	epoch: z.number().int().min(0).describe('HLC epoch of the policy inputs'),
	hlc: z.number().int().min(0).describe('HLC timestamp of the resolve'),
});
export type VoiceQosNodeVersion = z.infer<typeof VoiceQosNodeVersionSchema>;

export const VoiceQosNodeDigestSchema = z
	.string()
	.regex(/^[0-9a-f]{32}$/)
	.describe('First 16 bytes of the SHA-256 digest, hex');

const BitrateSchema = z.number().int().min(0);
const CountSchema = z.number().int().min(0);

export const VoiceQosMeasuredSchema = z.object({
	bps: BitrateSchema.describe('Measured bitrate in bits per second'),
	fps: CountSchema.describe('Measured frame rate'),
	pixels: CountSchema.optional().describe('Verified or attested frame size in pixels'),
});

export const VoiceQosEventLimitsSchema = z.object({
	max_bitrate_bps: BitrateSchema,
	max_framerate: CountSchema,
	max_pixels: CountSchema,
});

export const VoiceQosNodeEventSchema = z.object({
	seq: z.number().int().min(1).describe('Sequence number in the node event ring'),
	kind: VoiceQosEventKindSchema,
	room: z.string().min(1).max(128).describe('Room key on the node'),
	user_id: SnowflakeStringType,
	source: VoiceQosEventSourceSchema,
	from: VoiceQosLadderLevelSchema.optional(),
	to: VoiceQosLadderLevelSchema.optional(),
	reason: VoiceQosReasonSchema,
	applied: z.boolean().describe('False when the node only observed the step'),
	measured: VoiceQosMeasuredSchema,
	limits: VoiceQosEventLimitsSchema.describe('Limits in force at the time'),
	at: z.number().int().min(0).describe('Unix time in milliseconds'),
});
export type VoiceQosNodeEvent = z.infer<typeof VoiceQosNodeEventSchema>;

export const VoiceQosEventsResponseSchema = z.object({
	events: z.array(VoiceQosNodeEventSchema).max(VOICE_QOS_EVENTS_PAGE_MAX),
	next_seq: z.number().int().min(0).describe('Sequence to ask for next'),
	oldest_seq: z.number().int().min(0).describe('Oldest sequence still in the ring'),
	truncated: z.boolean().describe('True when events after the asked sequence were evicted'),
});
export type VoiceQosEventsResponse = z.infer<typeof VoiceQosEventsResponseSchema>;

export const VoiceQosStoredEventSchema = VoiceQosNodeEventSchema.extend({
	server_id: z.string().min(1).max(64),
	scope_id: SnowflakeStringType.describe('Community id, or the call channel id for direct calls'),
});
export type VoiceQosStoredEvent = z.infer<typeof VoiceQosStoredEventSchema>;

export const VoiceQosSourceLimitsSchema = z.object({
	max_bitrate_bps: BitrateSchema,
	max_framerate: CountSchema,
	max_pixels: CountSchema,
	max_long_edge: CountSchema,
	max_layers: z.number().int().min(0).max(VOICE_QOS_LAYERS_HARD_MAX),
});

export const VoiceQosLayerTelemetrySchema = z.object({
	rid: z.string().max(8),
	ssrc: z.number().int().min(0),
	granted_bps: BitrateSchema,
	granted_framerate: CountSchema,
	granted_pixels: CountSchema,
});

export const VoiceQosStrikesSchema = z.object({
	pauses: CountSchema,
	revokes: CountSchema,
	reports: CountSchema,
	expires_ms: z.number().int().min(0),
	blocked_until_ms: z.number().int().min(0).nullable(),
});

export const VoiceQosObservedSchema = z.object({
	bps: BitrateSchema,
	user_bps: BitrateSchema.optional(),
	framerate: CountSchema,
	verified_pixels: CountSchema.optional(),
	grade: z.string().max(32),
	dropped_permille: z.number().int().min(0).max(1000),
});

export const VoiceQosSourceTelemetrySchema = z.object({
	source: VoiceQosSourceSchema,
	codec: z.string().max(16),
	level: VoiceQosLadderLevelSchema,
	cause: z.string().max(32).optional(),
	premium: z.boolean(),
	opaque: z.boolean(),
	attested_over: z.boolean(),
	limits: VoiceQosSourceLimitsSchema,
	layers: z.array(VoiceQosLayerTelemetrySchema).max(VOICE_QOS_LAYERS_HARD_MAX),
	strikes: VoiceQosStrikesSchema,
	observed: VoiceQosObservedSchema.optional(),
	hold_until_ms: z.number().int().min(0).optional(),
});

export const VoiceQosSessionTelemetrySchema = z.object({
	room: z.string().min(1).max(128),
	role: z.enum(['home', 'satellite', 'preparing']).optional(),
	user_id: SnowflakeStringType,
	connection_id: z.string().min(1).max(64),
	tier: VoiceQosTierSchema,
	class: z.number().int().min(VOICE_QOS_CLASS_MIN).max(VOICE_QOS_CLASS_MAX),
	mode: VoiceQosModeSchema,
	labels: z.array(z.string().max(32)).max(VOICE_QOS_LABELS_MAX),
	version: VoiceQosNodeVersionSchema,
	digest: VoiceQosNodeDigestSchema,
	client_class: z.string().max(32),
	negotiated: z.boolean(),
	deny: z.number().int().min(0).max(15),
	trust: VoiceQosResolutionTrustSchema,
	audio: z.object({
		mic_max_bitrate_bps: BitrateSchema.optional(),
		screen_audio_max_bitrate_bps: BitrateSchema.optional(),
	}),
	watching: CountSchema,
	sources: z.array(VoiceQosSourceTelemetrySchema).max(16),
});
export type VoiceQosSessionTelemetry = z.infer<typeof VoiceQosSessionTelemetrySchema>;

export const VoiceQosSessionsResponseSchema = z.object({
	sessions: z.array(VoiceQosSessionTelemetrySchema).max(VOICE_QOS_SESSIONS_PAGE_MAX),
	next_cursor: z.string().max(512).optional(),
	unreachable: CountSchema.describe('Rooms that did not answer in time'),
});
export type VoiceQosSessionsResponse = z.infer<typeof VoiceQosSessionsResponseSchema>;

export const VoiceQosNodeLadderSchema = z.object({
	pace_permille: CountSchema.optional(),
	police_permille: CountSchema.optional(),
	gross_permille: CountSchema.optional(),
	grace_camera_ms: CountSchema.optional(),
	grace_screen_ms: CountSchema.optional(),
	grace_native_screen_ms: CountSchema.optional(),
	revoke_cooldown_ms: CountSchema.optional(),
});
export type VoiceQosNodeLadder = z.infer<typeof VoiceQosNodeLadderSchema>;

export const VoiceQosNodeGuardSchema = z.object({
	start_below_top_percent: z.number().int().min(0).max(100).optional(),
	over_budget_percent: z.number().int().min(0).max(100).optional(),
	recovery_below_percent: z.number().int().min(0).max(100).optional(),
	refusal_lift_below_percent: z.number().int().min(0).max(100).optional(),
	room_screen_share_percent: z.number().int().min(0).max(100).optional(),
	room_screen_recovery_below_percent: z.number().int().min(0).max(100).optional(),
});
export type VoiceQosNodeGuard = z.infer<typeof VoiceQosNodeGuardSchema>;

export const VoiceQosAppliedNodePolicySchema = z.object({
	version: VoiceQosNodeVersionSchema,
	mode: VoiceQosModeSchema.optional(),
	freeze: z.boolean(),
	egress_budget_bps: BitrateSchema.optional(),
	ingress_budget_bps: BitrateSchema.optional(),
	protected_share_max_percent: z.number().int().min(0).max(100).optional(),
	ingress_reserve_percent: z.number().int().min(0).max(100).optional(),
	session_reserve_percent: z.number().int().min(0).max(100).optional(),
	attestation_streams_max: CountSchema.optional(),
	ladder: VoiceQosNodeLadderSchema,
	guard: VoiceQosNodeGuardSchema.optional(),
});

export const VoiceQosNodeBoundsSchema = z.object({
	mode: VoiceQosModeSchema,
	egress_budget_bps: BitrateSchema,
	ingress_budget_bps: BitrateSchema,
	protected_share_max_percent: z.number().int().min(0).max(100),
	ingress_reserve_percent: z.number().int().min(0).max(100),
	session_reserve_percent: z.number().int().min(0).max(100),
	attestation_streams_max: CountSchema,
	screen_max_bitrate_bps: BitrateSchema,
	screen_max_framerate: CountSchema,
	camera_max_bitrate_bps: BitrateSchema,
	camera_max_framerate: CountSchema,
});

export const VoiceQosFrozenBySchema = z.enum(['local', 'node']);

export const VoiceQosNodeReservationsSchema = z.object({
	count: CountSchema,
	sessions: CountSchema,
	ingress_bps: BitrateSchema,
	egress_bps: BitrateSchema,
});

export const VoiceQosNodeSummarySchema = z.object({
	capabilities: z.array(z.string().max(64)).max(64),
	mode: VoiceQosModeSchema,
	env_mode: VoiceQosModeSchema,
	frozen_by: VoiceQosFrozenBySchema.nullable(),
	node_digest: VoiceQosNodeDigestSchema,
	node_policy: VoiceQosAppliedNodePolicySchema,
	bounds: VoiceQosNodeBoundsSchema,
	sessions_by_tier: z.record(z.string().max(32), CountSchema),
	sessions_by_class: z.record(z.string().max(1), CountSchema),
	sources_by_level: z.record(z.string().max(32), CountSchema),
	rooms: CountSchema,
	last_event_seq: z.number().int().min(0),
	reservations: VoiceQosNodeReservationsSchema.optional(),
});
export type VoiceQosNodeSummary = z.infer<typeof VoiceQosNodeSummarySchema>;

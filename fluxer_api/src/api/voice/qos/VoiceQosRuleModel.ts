// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceQosRuleRow} from '@app/api/database/types/VoiceTypes';
import {
	VOICE_QOS_AUDIO_FIELDS,
	VOICE_QOS_CAP_CLASSES,
	VOICE_QOS_EXEMPTABLE_CAP_CLASSES,
	VOICE_QOS_PUBLIC_REASONS,
	VOICE_QOS_RULE_BUCKETS,
	VOICE_QOS_RULE_EFFECTS,
	VOICE_QOS_RULE_MODES,
	VOICE_QOS_RULE_SCOPE_KINDS,
	VOICE_QOS_RULE_SUBJECT_KINDS,
	type VoiceQosAudioField,
	type VoiceQosExemptableCapClass,
} from '@fluxer/constants/src/VoiceQosConstants';
import {canonicalVoiceQosJson, type VoiceQosPolicyRule, type VoiceQosRuleFields} from '@fluxer/limits/src/VoiceQos';
import {
	type VoiceQosNormalizedRule,
	VoiceQosRuleFieldsSchema,
	type VoiceQosRuleResponse,
} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';

export interface VoiceQosStoredRule extends VoiceQosPolicyRule {
	note: string | null;
	created_by: string | null;
	created_at: number;
	updated_by: string | null;
	updated_at: number;
	version: number;
}

function isOneOf<T extends string>(values: ReadonlyArray<T>, value: string | null): value is T {
	return value !== null && (values as ReadonlyArray<string>).includes(value);
}

export function voiceQosRuleBucketOf(ruleId: bigint): number {
	return Number(ruleId % BigInt(VOICE_QOS_RULE_BUCKETS));
}

function idOrNull(value: string | null): bigint | null {
	return value === null ? null : BigInt(value);
}

export function voiceQosRuleToRow(rule: VoiceQosStoredRule): VoiceQosRuleRow {
	const ruleId = BigInt(rule.rule_id);
	return {
		bucket: voiceQosRuleBucketOf(ruleId),
		rule_id: ruleId,
		subject_kind: rule.subject.kind,
		subject_id: idOrNull(rule.subject.id),
		scope_kind: rule.scope.kind,
		scope_id: idOrNull(rule.scope.id),
		effect: rule.effect,
		fields: canonicalVoiceQosJson(rule.fields),
		cap_class: rule.cap_class,
		exempt_caps: rule.exempt_caps.length === 0 ? null : new Set(rule.exempt_caps),
		bypass_community: rule.bypass_community.length === 0 ? null : new Set(rule.bypass_community),
		mode: rule.mode,
		note: rule.note,
		public_reason: rule.public_reason,
		expires_at: rule.expires_at === null ? null : new Date(rule.expires_at),
		created_by: idOrNull(rule.created_by),
		created_at: new Date(rule.created_at),
		updated_by: idOrNull(rule.updated_by),
		updated_at: new Date(rule.updated_at),
		version: BigInt(rule.version),
	};
}

function parseFields(raw: string): VoiceQosRuleFields | null {
	try {
		const parsed = VoiceQosRuleFieldsSchema.safeParse(JSON.parse(raw));
		return parsed.success ? parsed.data : null;
	} catch {
		return null;
	}
}

export function voiceQosRuleFromRow(row: VoiceQosRuleRow): VoiceQosStoredRule | null {
	const fields = parseFields(row.fields);
	if (
		fields === null ||
		!isOneOf(VOICE_QOS_RULE_SUBJECT_KINDS, row.subject_kind) ||
		!isOneOf(VOICE_QOS_RULE_SCOPE_KINDS, row.scope_kind) ||
		!isOneOf(VOICE_QOS_RULE_EFFECTS, row.effect) ||
		!isOneOf(VOICE_QOS_RULE_MODES, row.mode) ||
		!isOneOf(VOICE_QOS_PUBLIC_REASONS, row.public_reason) ||
		(row.cap_class !== null && !isOneOf(VOICE_QOS_CAP_CLASSES, row.cap_class))
	) {
		return null;
	}
	const exemptCaps = [...(row.exempt_caps ?? [])].filter((entry): entry is VoiceQosExemptableCapClass =>
		isOneOf(VOICE_QOS_EXEMPTABLE_CAP_CLASSES, entry),
	);
	const bypass = [...(row.bypass_community ?? [])].filter((entry): entry is VoiceQosAudioField =>
		isOneOf(VOICE_QOS_AUDIO_FIELDS, entry),
	);
	return {
		rule_id: row.rule_id.toString(),
		subject: {kind: row.subject_kind, id: row.subject_id?.toString() ?? null},
		scope: {kind: row.scope_kind, id: row.scope_id?.toString() ?? null},
		effect: row.effect,
		fields,
		cap_class: row.cap_class,
		exempt_caps: VOICE_QOS_EXEMPTABLE_CAP_CLASSES.filter((entry) => exemptCaps.includes(entry)),
		bypass_community: VOICE_QOS_AUDIO_FIELDS.filter((entry) => bypass.includes(entry)),
		mode: row.mode,
		note: row.note,
		public_reason: row.public_reason,
		expires_at: row.expires_at?.getTime() ?? null,
		created_by: row.created_by?.toString() ?? null,
		created_at: row.created_at.getTime(),
		updated_by: row.updated_by?.toString() ?? null,
		updated_at: row.updated_at.getTime(),
		version: Number(row.version),
	};
}

export function buildVoiceQosStoredRule(
	ruleId: bigint,
	rule: VoiceQosNormalizedRule,
	actorId: bigint | null,
	now: number,
): VoiceQosStoredRule {
	return {
		...rule,
		rule_id: ruleId.toString(),
		created_by: actorId?.toString() ?? null,
		created_at: now,
		updated_by: actorId?.toString() ?? null,
		updated_at: now,
		version: 1,
	};
}

export function reviseVoiceQosStoredRule(
	existing: VoiceQosStoredRule,
	rule: VoiceQosNormalizedRule,
	actorId: bigint | null,
	now: number,
): VoiceQosStoredRule {
	return {
		...rule,
		rule_id: existing.rule_id,
		created_by: existing.created_by,
		created_at: existing.created_at,
		updated_by: actorId?.toString() ?? null,
		updated_at: now,
		version: existing.version + 1,
	};
}

export function voiceQosRuleToResponse(rule: VoiceQosStoredRule): VoiceQosRuleResponse {
	return {
		rule_id: rule.rule_id,
		subject: rule.subject,
		scope: rule.scope,
		effect: rule.effect,
		fields: {...rule.fields, deny: rule.fields.deny === undefined ? undefined : [...rule.fields.deny]},
		cap_class: rule.cap_class,
		exempt_caps: [...rule.exempt_caps],
		bypass_community: [...rule.bypass_community],
		mode: rule.mode,
		note: rule.note,
		public_reason: rule.public_reason,
		expires_at: rule.expires_at === null ? null : new Date(rule.expires_at).toISOString(),
		created_by: rule.created_by,
		created_at: new Date(rule.created_at).toISOString(),
		updated_by: rule.updated_by,
		updated_at: new Date(rule.updated_at).toISOString(),
		version: rule.version,
	};
}

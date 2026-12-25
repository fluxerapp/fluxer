// SPDX-License-Identifier: AGPL-3.0-or-later

import {executeConditional, fetchMany, fetchOne} from '@app/api/database/CassandraQueryExecution';
import {Db} from '@app/api/database/CassandraTypes';
import type {VoiceQosRuleRow} from '@app/api/database/types/VoiceTypes';
import {Logger} from '@app/api/Logger';
import {VoiceQosRules} from '@app/api/Tables';
import {
	type VoiceQosStoredRule,
	voiceQosRuleBucketOf,
	voiceQosRuleFromRow,
	voiceQosRuleToRow,
} from '@app/api/voice/qos/VoiceQosRuleModel';
import {VOICE_QOS_RULE_BUCKETS} from '@fluxer/constants/src/VoiceQosConstants';

const LIST_BUCKET_CQL = VoiceQosRules.selectCql({where: VoiceQosRules.where.eq('bucket')});
const GET_RULE_CQL = VoiceQosRules.selectCql({
	where: [VoiceQosRules.where.eq('bucket'), VoiceQosRules.where.eq('rule_id')],
});

export interface VoiceQosRuleSource {
	listBucket(bucket: number): Promise<Array<VoiceQosStoredRule>>;
}

function readRows(rows: Array<VoiceQosRuleRow>): Array<VoiceQosStoredRule> {
	const rules: Array<VoiceQosStoredRule> = [];
	for (const row of rows) {
		const rule = voiceQosRuleFromRow(row);
		if (rule === null) {
			Logger.error({ruleId: row.rule_id.toString()}, 'Skipping a voice quality rule row that does not parse');
			continue;
		}
		rules.push(rule);
	}
	return rules;
}

export class VoiceQosRuleRepository implements VoiceQosRuleSource {
	async listBucket(bucket: number): Promise<Array<VoiceQosStoredRule>> {
		return readRows(await fetchMany<VoiceQosRuleRow>(LIST_BUCKET_CQL, {bucket}));
	}

	async listAll(): Promise<Array<VoiceQosStoredRule>> {
		const buckets = await Promise.all(
			Array.from({length: VOICE_QOS_RULE_BUCKETS}, (_unused, bucket) => this.listBucket(bucket)),
		);
		return buckets.flat();
	}

	async get(ruleId: bigint): Promise<VoiceQosStoredRule | null> {
		const row = await fetchOne<VoiceQosRuleRow>(GET_RULE_CQL, {
			bucket: voiceQosRuleBucketOf(ruleId),
			rule_id: ruleId,
		});
		return row === null ? null : voiceQosRuleFromRow(row);
	}

	async create(rule: VoiceQosStoredRule): Promise<boolean> {
		if (rule.version !== 1) throw new Error('A new voice quality rule starts at version 1');
		return executeConditional(VoiceQosRules.insertIfNotExists(voiceQosRuleToRow(rule)));
	}

	async update(next: VoiceQosStoredRule, expectedVersion: number): Promise<boolean> {
		if (next.version !== expectedVersion + 1) {
			throw new Error('A voice quality rule update must raise the version by one');
		}
		const row = voiceQosRuleToRow(next);
		return executeConditional(
			VoiceQosRules.conditionalPatchByPk(
				{bucket: row.bucket, rule_id: row.rule_id},
				{
					subject_kind: Db.set(row.subject_kind),
					subject_id: Db.set(row.subject_id),
					scope_kind: Db.set(row.scope_kind),
					scope_id: Db.set(row.scope_id),
					effect: Db.set(row.effect),
					fields: Db.set(row.fields),
					cap_class: Db.set(row.cap_class),
					exempt_caps: Db.set(row.exempt_caps),
					bypass_community: Db.set(row.bypass_community),
					mode: Db.set(row.mode),
					note: Db.set(row.note),
					public_reason: Db.set(row.public_reason),
					expires_at: Db.set(row.expires_at),
					updated_by: Db.set(row.updated_by),
					updated_at: Db.set(row.updated_at),
					version: Db.set(row.version),
				},
				{version: BigInt(expectedVersion)},
			),
		);
	}

	async delete(ruleId: bigint, expectedVersion: number): Promise<boolean> {
		return executeConditional(
			VoiceQosRules.conditionalDeleteByPk(
				{bucket: voiceQosRuleBucketOf(ruleId), rule_id: ruleId},
				{version: BigInt(expectedVersion)},
			),
		);
	}
}

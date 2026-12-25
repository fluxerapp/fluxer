// SPDX-License-Identifier: AGPL-3.0-or-later

import {executeConditional, fetchMany} from '@app/api/database/CassandraQueryExecution';
import {Db} from '@app/api/database/CassandraTypes';
import type {VoicePlacementRuleRow} from '@app/api/database/types/VoiceTypes';
import {isDMRoom, parseRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import {VoicePlacementRules} from '@app/api/Tables';
import {isMissingVoiceOpsTable} from '@app/api/voice/ops/VoiceOpsJobModel';
import type {VoiceOpsPinTarget} from '@app/api/voice/ops/VoiceOpsScoring';
import {
	VOICE_OPS_PIN_MODES,
	VOICE_OPS_PIN_SUBJECT_KINDS,
	VOICE_OPS_PLACEMENT_RULE_BUCKETS,
	type VoiceOpsPinMode,
	type VoiceOpsPinSubjectKind,
} from '@fluxer/constants/src/VoiceOpsConstants';
import {type VoiceOpsTarget, VoiceOpsTargetSchema} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';

export interface VoiceOpsPin {
	ruleId: string;
	subjectKind: VoiceOpsPinSubjectKind;
	subjectId: string;
	target: VoiceOpsTarget;
	mode: VoiceOpsPinMode;
	note: string | null;
	expiresAt: number | null;
	createdBy: string | null;
	createdAt: number;
	updatedBy: string | null;
	updatedAt: number;
	version: number;
}

function voiceOpsPinBucket(ruleId: string): number {
	return Number(BigInt(ruleId) % BigInt(VOICE_OPS_PLACEMENT_RULE_BUCKETS));
}

function voiceOpsPinToRow(pin: VoiceOpsPin): VoicePlacementRuleRow {
	return {
		bucket: voiceOpsPinBucket(pin.ruleId),
		rule_id: BigInt(pin.ruleId),
		subject_kind: pin.subjectKind,
		subject_id: BigInt(pin.subjectId),
		target: JSON.stringify(pin.target),
		mode: pin.mode,
		note: pin.note,
		expires_at: pin.expiresAt === null ? null : new Date(pin.expiresAt),
		created_by: pin.createdBy === null ? null : BigInt(pin.createdBy),
		created_at: new Date(pin.createdAt),
		updated_by: pin.updatedBy === null ? null : BigInt(pin.updatedBy),
		updated_at: new Date(pin.updatedAt),
		version: BigInt(pin.version),
	};
}

function voiceOpsPinFromRow(row: VoicePlacementRuleRow): VoiceOpsPin | null {
	let target: unknown;
	try {
		target = JSON.parse(row.target);
	} catch {
		return null;
	}
	const parsedTarget = VoiceOpsTargetSchema.safeParse(target);
	if (
		!parsedTarget.success ||
		'auto' in parsedTarget.data ||
		!(VOICE_OPS_PIN_SUBJECT_KINDS as ReadonlyArray<string>).includes(row.subject_kind) ||
		!(VOICE_OPS_PIN_MODES as ReadonlyArray<string>).includes(row.mode)
	) {
		return null;
	}
	return {
		ruleId: row.rule_id.toString(),
		subjectKind: row.subject_kind as VoiceOpsPinSubjectKind,
		subjectId: row.subject_id.toString(),
		target: parsedTarget.data,
		mode: row.mode as VoiceOpsPinMode,
		note: row.note,
		expiresAt: row.expires_at?.getTime() ?? null,
		createdBy: row.created_by?.toString() ?? null,
		createdAt: row.created_at.getTime(),
		updatedBy: row.updated_by?.toString() ?? null,
		updatedAt: row.updated_at.getTime(),
		version: Number(row.version),
	};
}

const LIST_BUCKET_CQL = VoicePlacementRules.selectCql({where: VoicePlacementRules.where.eq('bucket')});

export interface VoiceOpsPinSource {
	listAll(): Promise<Array<VoiceOpsPin>>;
}

export class VoiceOpsPinRepository implements VoiceOpsPinSource {
	async listAll(): Promise<Array<VoiceOpsPin>> {
		const buckets = await Promise.all(
			Array.from({length: VOICE_OPS_PLACEMENT_RULE_BUCKETS}, (_unused, bucket) =>
				fetchMany<VoicePlacementRuleRow>(LIST_BUCKET_CQL, {bucket}),
			),
		);
		return buckets
			.flat()
			.map(voiceOpsPinFromRow)
			.filter((pin): pin is VoiceOpsPin => pin !== null);
	}

	async create(pin: VoiceOpsPin): Promise<boolean> {
		return executeConditional(VoicePlacementRules.insertIfNotExists(voiceOpsPinToRow(pin)));
	}

	async update(pin: VoiceOpsPin): Promise<boolean> {
		const row = voiceOpsPinToRow(pin);
		return executeConditional(
			VoicePlacementRules.conditionalPatchByPk(
				{bucket: row.bucket, rule_id: row.rule_id},
				{
					target: Db.set(row.target),
					mode: Db.set(row.mode),
					note: Db.set(row.note),
					expires_at: Db.set(row.expires_at),
					updated_by: Db.set(row.updated_by),
					updated_at: Db.set(row.updated_at),
					version: Db.set(row.version),
				},
				{version: BigInt(pin.version - 1)},
			),
		);
	}

	async delete(ruleId: string, expectedVersion: number): Promise<boolean> {
		return executeConditional(
			VoicePlacementRules.conditionalDeleteByPk(
				{bucket: voiceOpsPinBucket(ruleId), rule_id: BigInt(ruleId)},
				{version: BigInt(expectedVersion)},
			),
		);
	}
}

export interface VoiceOpsPinSubject {
	guildId: string | null;
	channelId: string | null;
}

export function voiceOpsRoomPinSubject(room: string): VoiceOpsPinSubject {
	const context = parseRoomName(room);
	if (context === null) return {guildId: null, channelId: null};
	return {
		guildId: isDMRoom(context) ? null : context.guildId.toString(),
		channelId: context.channelId.toString(),
	};
}

export interface VoiceOpsPinMatch {
	require: Array<VoiceOpsPinTarget>;
	prefer: Array<VoiceOpsPinTarget>;
}

function pinTarget(target: VoiceOpsTarget): VoiceOpsPinTarget {
	if ('nodes' in target) return {nodes: target.nodes};
	if ('pool' in target) return {pool: target.pool};
	if ('region' in target) return {region: target.region};
	return {};
}

export class VoiceOpsPinIndex {
	private pins: Array<VoiceOpsPin> = [];
	private missingLogged = false;

	constructor(
		private readonly source: VoiceOpsPinSource,
		private readonly now: () => number = Date.now,
	) {}

	all(): ReadonlyArray<VoiceOpsPin> {
		return this.pins;
	}

	async refresh(): Promise<void> {
		try {
			this.pins = await this.source.listAll();
		} catch (error) {
			if (!isMissingVoiceOpsTable(error)) {
				Logger.error({error}, 'Failed to load voice placement pins, keeping the last loaded pins');
				return;
			}
			if (!this.missingLogged) {
				this.missingLogged = true;
				Logger.warn({}, 'The voice placement rules table does not exist yet, so no placement pins apply');
			}
			this.pins = [];
		}
	}

	match(subject: VoiceOpsPinSubject): VoiceOpsPinMatch {
		const nowMs = this.now();
		const result: VoiceOpsPinMatch = {require: [], prefer: []};
		for (const pin of this.pins) {
			if (pin.expiresAt !== null && pin.expiresAt <= nowMs) continue;
			const hit =
				(pin.subjectKind === 'guild' && subject.guildId === pin.subjectId) ||
				(pin.subjectKind === 'channel' &&
					subject.guildId !== null &&
					subject.channelId !== null &&
					subject.channelId === pin.subjectId) ||
				(pin.subjectKind === 'dm_call' &&
					subject.guildId === null &&
					subject.channelId !== null &&
					subject.channelId === pin.subjectId);
			if (!hit) continue;
			result[pin.mode].push(pinTarget(pin.target));
		}
		return result;
	}
}

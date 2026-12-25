// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import {BatchBuilder, fetchMany} from '@app/api/database/CassandraQueryExecution';
import type {VoiceQosEventByScopeRow, VoiceQosEventByUserRow} from '@app/api/database/types/VoiceTypes';
import {VoiceQosEventsByScope, VoiceQosEventsByUser} from '@app/api/Tables';
import {VOICE_QOS_LADDER_LEVELS, type VoiceQosLadderLevel} from '@fluxer/constants/src/VoiceQosConstants';
import {type VoiceQosStoredEvent, VoiceQosStoredEventSchema} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';

const MS_PER_DAY = 24 * 60 * 60 * 1000;
const WRITE_CHUNK = 64;
const EVENT_DAYS_MAX = 30;
const VOICE_QOS_EVENT_FILTERED_SCAN_MAX = 5_000;

const listByUserQuery = (limit: number) =>
	VoiceQosEventsByUser.select({
		where: [
			VoiceQosEventsByUser.where.eq('user_id'),
			VoiceQosEventsByUser.where.eq('day'),
			VoiceQosEventsByUser.where.gte('at', 'since'),
			VoiceQosEventsByUser.where.lte('at', 'until'),
		],
		limit,
	});
const listByScopeQuery = (limit: number) =>
	VoiceQosEventsByScope.select({
		where: [
			VoiceQosEventsByScope.where.eq('scope_id'),
			VoiceQosEventsByScope.where.eq('day'),
			VoiceQosEventsByScope.where.gte('at', 'since'),
			VoiceQosEventsByScope.where.lte('at', 'until'),
		],
		limit,
	});

function voiceQosEventDay(at: number): number {
	return Math.floor(at / MS_PER_DAY);
}

function levelIndex(level: VoiceQosLadderLevel | undefined): number | null {
	return level === undefined ? null : VOICE_QOS_LADDER_LEVELS.indexOf(level);
}

function levelName(index: number | null): VoiceQosLadderLevel | undefined {
	return index === null ? undefined : VOICE_QOS_LADDER_LEVELS[index];
}

function sharedColumns(event: VoiceQosStoredEvent) {
	return {
		day: voiceQosEventDay(event.at),
		at: new Date(event.at),
		seq: BigInt(event.seq),
		server_id: event.server_id,
		kind: event.kind,
		room: event.room,
		source: event.source,
		from_level: levelIndex(event.from),
		to_level: levelIndex(event.to),
		reason: event.reason,
		applied: event.applied,
		measured: JSON.stringify(event.measured),
		limits: JSON.stringify(event.limits),
	};
}

function eventFromRow(row: VoiceQosEventByUserRow | VoiceQosEventByScopeRow): VoiceQosStoredEvent | null {
	try {
		const parsed = VoiceQosStoredEventSchema.safeParse({
			seq: Number(row.seq),
			kind: row.kind,
			room: row.room,
			user_id: row.user_id.toString(),
			source: row.source,
			from: levelName(row.from_level),
			to: levelName(row.to_level),
			reason: row.reason,
			applied: row.applied,
			measured: JSON.parse(row.measured),
			limits: JSON.parse(row.limits),
			at: row.at.getTime(),
			server_id: row.server_id,
			scope_id: row.scope_id.toString(),
		});
		return parsed.success ? parsed.data : null;
	} catch {
		return null;
	}
}

export interface VoiceQosEventQuery {
	since: number;
	until: number;
	limit: number;
	accept?: (event: VoiceQosStoredEvent) => boolean;
}

function daysOf(query: VoiceQosEventQuery): Array<number> {
	const first = Math.max(voiceQosEventDay(query.since), voiceQosEventDay(query.until) - EVENT_DAYS_MAX);
	const last = voiceQosEventDay(query.until);
	return Array.from({length: Math.max(0, last - first + 1)}, (_unused, index) => first + index);
}

export class VoiceQosEventRepository {
	async write(events: ReadonlyArray<VoiceQosStoredEvent>): Promise<void> {
		const batch = new BatchBuilder();
		for (const event of events) {
			const shared = sharedColumns(event);
			const userId = createUserID(BigInt(event.user_id));
			const scopeId = BigInt(event.scope_id);
			batch.addPrepared(VoiceQosEventsByUser.insert({...shared, user_id: userId, scope_id: scopeId}));
			batch.addPrepared(VoiceQosEventsByScope.insert({...shared, scope_id: scopeId, user_id: userId}));
		}
		await batch.executeChunked(WRITE_CHUNK);
	}

	async listByUser(userId: bigint, query: VoiceQosEventQuery): Promise<Array<VoiceQosStoredEvent>> {
		return this.collect(query, (day, limit) =>
			fetchMany<VoiceQosEventByUserRow>(
				listByUserQuery(limit).bind({
					user_id: createUserID(userId),
					day,
					since: new Date(query.since),
					until: new Date(query.until),
				}),
			),
		);
	}

	async listByScope(scopeId: bigint, query: VoiceQosEventQuery): Promise<Array<VoiceQosStoredEvent>> {
		return this.collect(query, (day, limit) =>
			fetchMany<VoiceQosEventByScopeRow>(
				listByScopeQuery(limit).bind({
					scope_id: scopeId,
					day,
					since: new Date(query.since),
					until: new Date(query.until),
				}),
			),
		);
	}

	private async collect(
		query: VoiceQosEventQuery,
		read: (day: number, limit: number) => Promise<Array<VoiceQosEventByUserRow | VoiceQosEventByScopeRow>>,
	): Promise<Array<VoiceQosStoredEvent>> {
		const events: Array<VoiceQosStoredEvent> = [];
		if (query.limit <= 0) return events;
		for (const day of daysOf(query)) {
			const scan = query.accept === undefined ? query.limit - events.length : VOICE_QOS_EVENT_FILTERED_SCAN_MAX;
			for (const row of await read(day, scan)) {
				const event = eventFromRow(row);
				if (event === null || (query.accept !== undefined && !query.accept(event))) continue;
				events.push(event);
				if (events.length >= query.limit) return events;
			}
		}
		return events;
	}
}

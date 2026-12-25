// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {executeConditional, fetchMany} from '@app/api/database/CassandraQueryExecution';
import {Db} from '@app/api/database/CassandraTypes';
import type {VoiceIdentityKeyRow} from '@app/api/database/types/VoiceTypes';
import {VoiceIdentityKeys} from '@app/api/Tables';

const DELETE_ALL_ATTEMPTS = 3;
const LIST_KEYS_CQL = VoiceIdentityKeys.selectCql({where: VoiceIdentityKeys.where.eq('user_id')});

export class VoiceIdentityKeyRepository {
	async list(userId: UserID): Promise<Array<VoiceIdentityKeyRow>> {
		return fetchMany<VoiceIdentityKeyRow>(LIST_KEYS_CQL, {user_id: userId});
	}

	async insert(row: VoiceIdentityKeyRow): Promise<boolean> {
		return executeConditional(VoiceIdentityKeys.insertIfNotExists(row));
	}

	async replace(existing: VoiceIdentityKeyRow, next: VoiceIdentityKeyRow): Promise<boolean> {
		return executeConditional(
			VoiceIdentityKeys.conditionalPatchByPk(
				{user_id: existing.user_id, slot: existing.slot},
				{
					key_version: Db.set(next.key_version),
					key_id: Db.set(next.key_id),
					public_key: Db.set(next.public_key),
					static_client_session_id: Db.set(next.static_client_session_id),
					created_at: Db.set(next.created_at),
					last_used_at: Db.set(next.last_used_at),
				},
				{static_client_session_id: existing.static_client_session_id, last_used_at: existing.last_used_at},
			),
		);
	}

	async touch(existing: VoiceIdentityKeyRow, lastUsedAt: Date): Promise<boolean> {
		return executeConditional(
			VoiceIdentityKeys.conditionalPatchByPk(
				{user_id: existing.user_id, slot: existing.slot},
				{last_used_at: Db.set(lastUsedAt)},
				{static_client_session_id: existing.static_client_session_id},
			),
		);
	}

	async delete(existing: VoiceIdentityKeyRow): Promise<boolean> {
		return executeConditional(
			VoiceIdentityKeys.conditionalDeleteByPk(
				{user_id: existing.user_id, slot: existing.slot},
				{static_client_session_id: existing.static_client_session_id},
			),
		);
	}

	async deleteAll(userId: UserID): Promise<void> {
		for (let attempt = 0; attempt < DELETE_ALL_ATTEMPTS; attempt += 1) {
			const rows = await this.list(userId);
			if (rows.length === 0) return;
			await Promise.all(rows.map((row) => this.delete(row)));
		}
		if ((await this.list(userId)).length > 0) {
			throw new Error('Voice identity keys changed during revoke-all');
		}
	}
}

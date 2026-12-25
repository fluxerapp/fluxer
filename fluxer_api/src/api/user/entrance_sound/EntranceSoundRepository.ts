// SPDX-License-Identifier: AGPL-3.0-or-later

import type {LegacySoundID, UserID} from '@app/api/BrandedTypes';
import {deleteOneOrMany, fetchMany, fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import type {LegacySoundRow, LegacySoundSelectionRow} from '@app/api/database/types/UserTypes';
import {LegacySound, LegacySoundSelection} from '@app/api/models/LegacySound';
import {LegacySoundSelections, LegacySounds} from '@app/api/Tables';

const LIST_SOUNDS_CQL = LegacySounds.select({
	where: LegacySounds.where.eq('user_id'),
	orderBy: {col: 'sound_id', direction: 'DESC'},
});
const FETCH_SOUND_CQL = LegacySounds.select({
	where: [LegacySounds.where.eq('user_id'), LegacySounds.where.eq('sound_id')],
	limit: 1,
});
const LIST_SELECTIONS_CQL = LegacySoundSelections.select({
	where: LegacySoundSelections.where.eq('user_id'),
});

export class EntranceSoundRepository {
	async listSounds(userId: UserID): Promise<Array<LegacySound>> {
		const rows = await fetchMany<LegacySoundRow>(LIST_SOUNDS_CQL.bind({user_id: userId}));
		return rows.map((row) => new LegacySound(row));
	}

	async getSound(userId: UserID, soundId: LegacySoundID): Promise<LegacySound | null> {
		const row = await fetchOne<LegacySoundRow>(FETCH_SOUND_CQL.bind({user_id: userId, sound_id: soundId}));
		return row ? new LegacySound(row) : null;
	}

	async upsertSound(sound: LegacySound): Promise<LegacySound> {
		await upsertOne(LegacySounds.upsertAll(sound.toRow()));
		return sound;
	}

	async deleteSound(userId: UserID, soundId: LegacySoundID): Promise<void> {
		await deleteOneOrMany(LegacySounds.deleteByPk({user_id: userId, sound_id: soundId}));
	}

	async listSelections(userId: UserID): Promise<Array<LegacySoundSelection>> {
		const rows = await fetchMany<LegacySoundSelectionRow>(LIST_SELECTIONS_CQL.bind({user_id: userId}));
		return rows.map((row) => new LegacySoundSelection(row));
	}

	async upsertSelection(selection: LegacySoundSelection): Promise<LegacySoundSelection> {
		await upsertOne(LegacySoundSelections.upsertAll(selection.toRow()));
		return selection;
	}

	async deleteSelection(userId: UserID, scopeId: string): Promise<void> {
		await deleteOneOrMany(LegacySoundSelections.deleteByPk({user_id: userId, scope_id: scopeId}));
	}

	async deleteAllForUser(userId: UserID): Promise<void> {
		await deleteOneOrMany(LegacySoundSelections.deleteCql({where: LegacySoundSelections.where.eq('user_id')}), {
			user_id: userId,
		});
		await deleteOneOrMany(LegacySounds.deleteCql({where: LegacySounds.where.eq('user_id')}), {
			user_id: userId,
		});
	}

	async deleteSelectionsForSound(userId: UserID, soundId: LegacySoundID): Promise<void> {
		const selections = await this.listSelections(userId);
		for (const selection of selections) {
			if (selection.soundId === soundId) {
				await this.deleteSelection(userId, selection.scopeId);
			}
		}
	}
}

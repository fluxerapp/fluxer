// SPDX-License-Identifier: AGPL-3.0-or-later

import type {LegacySoundID, UserID} from '@app/api/BrandedTypes';
import {deleteOneOrMany, fetchMany, fetchOne, fetchPage} from '@app/api/database/CassandraQueryExecution';
import type {LegacySoundRow, LegacySoundSelectionRow} from '@app/api/database/types/UserTypes';
import {LegacySound, LegacySoundSelection} from '@app/api/models/LegacySound';
import {LegacySoundSelections, LegacySounds} from '@app/api/Tables';
import {BACKGROUND_READ_TIMEOUT_MS} from '@pkgs/cassandra/src/Client';

const FETCH_LEGACY_SOUND_CQL = LegacySounds.select({
	where: [LegacySounds.where.eq('user_id'), LegacySounds.where.eq('sound_id')],
	limit: 1,
});
const LIST_LEGACY_SOUNDS_CQL = LegacySounds.select({
	where: LegacySounds.where.eq('user_id'),
	orderBy: {col: 'sound_id', direction: 'DESC'},
});
const SCAN_LEGACY_SOUNDS_CQL = LegacySounds.selectCql();
const SCAN_LEGACY_SELECTIONS_CQL = LegacySoundSelections.selectCql();

export interface LegacyScanPage<T> {
	items: Array<T>;
	pageState: string | null;
}

export function legacySoundSourceKey(sound: LegacySound): string {
	return `entrance-sounds/${sound.userId}/${sound.hash}.${sound.extension}`;
}

export function legacySoundStorageKey(sound: LegacySound): string {
	return `soundboard-sounds/${sound.soundId}`;
}

export class LegacySoundRepository {
	async getSound(userId: UserID, soundId: LegacySoundID): Promise<LegacySound | null> {
		const row = await fetchOne<LegacySoundRow>(FETCH_LEGACY_SOUND_CQL.bind({user_id: userId, sound_id: soundId}));
		return row ? new LegacySound(row) : null;
	}

	async listSounds(userId: UserID): Promise<Array<LegacySound>> {
		const rows = await fetchMany<LegacySoundRow>(LIST_LEGACY_SOUNDS_CQL.bind({user_id: userId}));
		return rows.map((row) => new LegacySound(row));
	}

	async deleteSound(userId: UserID, soundId: LegacySoundID): Promise<void> {
		await deleteOneOrMany(LegacySounds.deleteByPk({user_id: userId, sound_id: soundId}));
	}

	async deleteAllForUser(userId: UserID): Promise<void> {
		await deleteOneOrMany(LegacySoundSelections.deleteCql({where: LegacySoundSelections.where.eq('user_id')}), {
			user_id: userId,
		});
		await deleteOneOrMany(LegacySounds.deleteCql({where: LegacySounds.where.eq('user_id')}), {
			user_id: userId,
		});
	}

	async scanSounds(pageSize: number, pageState: string | null): Promise<LegacyScanPage<LegacySound>> {
		const page = await fetchPage<LegacySoundRow>(
			SCAN_LEGACY_SOUNDS_CQL,
			{},
			{pageSize, pageState, readTimeout: BACKGROUND_READ_TIMEOUT_MS},
		);
		return {items: page.rows.map((row) => new LegacySound(row)), pageState: page.pageState};
	}

	async scanSelections(pageSize: number, pageState: string | null): Promise<LegacyScanPage<LegacySoundSelection>> {
		const page = await fetchPage<LegacySoundSelectionRow>(
			SCAN_LEGACY_SELECTIONS_CQL,
			{},
			{pageSize, pageState, readTimeout: BACKGROUND_READ_TIMEOUT_MS},
		);
		return {items: page.rows.map((row) => new LegacySoundSelection(row)), pageState: page.pageState};
	}
}

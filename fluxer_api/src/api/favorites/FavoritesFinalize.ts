// SPDX-License-Identifier: AGPL-3.0-or-later

import {enqueueFavoritesBackfillSweep} from '@app/api/favorites/FavoritesJobs';
import type {InstanceConfigRepository} from '@app/api/instance/InstanceConfigRepository';
import {Logger} from '@app/api/Logger';
import {enqueueSavedMessagesBackfillSweep} from '@app/api/saved_messages/SavedMessageJobs';

export async function finalizeFavorites(
	instanceConfigRepository: Pick<InstanceConfigRepository, 'readStoredFavoritesState' | 'finalizeFavoritesState'>,
): Promise<void> {
	const state = await instanceConfigRepository.readStoredFavoritesState();
	if (state.final) return;
	if (state.legacyTruth) {
		await enqueueFavoritesBackfillSweep();
		await enqueueSavedMessagesBackfillSweep();
	}
	await instanceConfigRepository.finalizeFavoritesState();
	Logger.info(
		{backfillEpoch: state.backfillEpoch, fromLegacy: state.legacyTruth},
		'Favorites moved to its final state',
	);
}

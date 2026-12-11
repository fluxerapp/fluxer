// SPDX-License-Identifier: AGPL-3.0-or-later

import type {IFavoritesSearchService} from '@app/api/search/IFavoritesSearchService';
import {SearchAdapterServiceBase} from '@app/api/search/SearchAdapterServiceBase';
import {trackSearchTask} from '@app/api/search/SearchTaskTracker';
import type {ISearchAdapter} from '@fluxer/schema/src/contracts/search/SearchAdapterTypes';
import type {
	FavoriteItemSearchFilters,
	SearchableFavoriteItem,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';

type FavoritesAdapter = ISearchAdapter<FavoriteItemSearchFilters, SearchableFavoriteItem> & {
	deleteByTerm(field: string, value: string): Promise<void>;
};

export class FavoritesSearchIndex
	extends SearchAdapterServiceBase<FavoriteItemSearchFilters, SearchableFavoriteItem, FavoritesAdapter>
	implements IFavoritesSearchService
{
	private initializing: Promise<void> | null = null;

	ready(): Promise<void> {
		if (this.isAvailable()) return Promise.resolve();
		this.initializing ??= this.initialize().catch((error) => {
			this.initializing = null;
			throw error;
		});
		return this.initializing;
	}

	deleteUserDocuments(userId: string): Promise<void> {
		return trackSearchTask(this.adapter.deleteByTerm('userId', userId));
	}
}

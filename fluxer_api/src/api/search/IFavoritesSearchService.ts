// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ISearchAdapter} from '@fluxer/schema/src/contracts/search/SearchAdapterTypes';
import type {
	FavoriteItemSearchFilters,
	SearchableFavoriteItem,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';

export interface IFavoritesSearchService extends ISearchAdapter<FavoriteItemSearchFilters, SearchableFavoriteItem> {
	ready(): Promise<void>;
	deleteUserDocuments(userId: string): Promise<void>;
}

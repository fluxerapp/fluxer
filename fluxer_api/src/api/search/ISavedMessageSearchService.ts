// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ISearchAdapter} from '@fluxer/schema/src/contracts/search/SearchAdapterTypes';
import type {
	SavedMessageSearchFilters,
	SearchableSavedMessage,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';

export interface ISavedMessageSearchService extends ISearchAdapter<SavedMessageSearchFilters, SearchableSavedMessage> {
	ready(): Promise<void>;
	deleteUserDocuments(userId: string): Promise<void>;
}

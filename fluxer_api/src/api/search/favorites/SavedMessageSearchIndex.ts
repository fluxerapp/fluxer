// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ISavedMessageSearchService} from '@app/api/search/ISavedMessageSearchService';
import {SearchAdapterServiceBase} from '@app/api/search/SearchAdapterServiceBase';
import {trackSearchTask} from '@app/api/search/SearchTaskTracker';
import type {ISearchAdapter} from '@fluxer/schema/src/contracts/search/SearchAdapterTypes';
import type {
	SavedMessageSearchFilters,
	SearchableSavedMessage,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';

type SavedMessagesAdapter = ISearchAdapter<SavedMessageSearchFilters, SearchableSavedMessage> & {
	deleteByTerm(field: string, value: string): Promise<void>;
};

export class SavedMessageSearchIndex
	extends SearchAdapterServiceBase<SavedMessageSearchFilters, SearchableSavedMessage, SavedMessagesAdapter>
	implements ISavedMessageSearchService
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

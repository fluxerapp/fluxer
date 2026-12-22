// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {trackSearchTask} from '@app/api/search/SearchTaskTracker';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';
import type {ISearchAdapter, SearchOptions, SearchResult} from '@fluxer/schema/src/contracts/search/SearchAdapterTypes';

const UNAVAILABLE_ERROR_NAMES = new Set(['TimeoutError', 'ConnectionError', 'NoLivingConnectionsError']);

function isSearchBackendUnavailable(error: unknown): error is Error {
	if (!(error instanceof Error)) return false;
	if (UNAVAILABLE_ERROR_NAMES.has(error.name)) return true;
	const statusCode = (error as {statusCode?: unknown}).statusCode;
	return error.name === 'ResponseError' && typeof statusCode === 'number' && (statusCode === 429 || statusCode >= 500);
}

export abstract class SearchAdapterServiceBase<
	TFilters,
	TDocument,
	TAdapter extends ISearchAdapter<TFilters, TDocument>,
> {
	constructor(protected readonly adapter: TAdapter) {}

	initialize(): Promise<void> {
		return this.adapter.initialize();
	}

	shutdown(): Promise<void> {
		return this.adapter.shutdown();
	}

	isAvailable(): boolean {
		return this.adapter.isAvailable();
	}

	indexDocument(doc: TDocument): Promise<void> {
		return trackSearchTask(this.adapter.indexDocument(doc));
	}

	indexDocuments(docs: Array<TDocument>): Promise<void> {
		return trackSearchTask(this.adapter.indexDocuments(docs));
	}

	updateDocument(doc: TDocument): Promise<void> {
		return trackSearchTask(this.adapter.updateDocument(doc));
	}

	deleteDocument(id: string): Promise<void> {
		return trackSearchTask(this.adapter.deleteDocument(id));
	}

	deleteDocuments(ids: Array<string>): Promise<void> {
		return trackSearchTask(this.adapter.deleteDocuments(ids));
	}

	deleteAllDocuments(): Promise<void> {
		return trackSearchTask(this.adapter.deleteAllDocuments());
	}

	bulkIndexDocuments(docs: Array<TDocument>): Promise<void> {
		return trackSearchTask(this.adapter.bulkIndexDocuments(docs));
	}

	refreshIndex(): Promise<void> {
		return this.adapter.refreshIndex();
	}

	search(query: string, filters: TFilters, options?: SearchOptions): Promise<SearchResult<TDocument>> {
		return this.runQuery(() => this.adapter.search(query, filters, options));
	}

	protected async runQuery<TResult>(run: () => Promise<TResult>): Promise<TResult> {
		try {
			return await run();
		} catch (error) {
			if (isSearchBackendUnavailable(error)) {
				Logger.warn({error}, 'Search backend did not respond to a query');
				throw new ServiceUnavailableError({cause: error});
			}
			throw error;
		}
	}
}

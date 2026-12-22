// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Client} from '@elastic/elasticsearch';
import type {SortCombinations} from '@elastic/elasticsearch/lib/api/types';
import type {
	FavoriteItemSearchFilters,
	SearchableFavoriteItem,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';
import type {ElasticsearchDistributedLock} from '@pkgs/elasticsearch_search/src/adapters/ElasticsearchIndexAdapter';
import {ElasticsearchIndexAdapter} from '@pkgs/elasticsearch_search/src/adapters/ElasticsearchIndexAdapter';
import type {ElasticsearchFilter} from '@pkgs/elasticsearch_search/src/ElasticsearchFilterUtils';
import {compactFilters, esTermFilter, esTermsFilter} from '@pkgs/elasticsearch_search/src/ElasticsearchFilterUtils';
import {ELASTICSEARCH_INDEX_DEFINITIONS} from '@pkgs/elasticsearch_search/src/ElasticsearchIndexDefinitions';

function buildFavoritesFilters(filters: FavoriteItemSearchFilters): Array<ElasticsearchFilter | undefined> {
	return compactFilters([
		esTermFilter('userId', filters.userId),
		filters.kinds && filters.kinds.length > 0 ? esTermsFilter('kind', filters.kinds) : undefined,
	]);
}

export interface ElasticsearchFavoritesAdapterOptions {
	client: Client;
	lock?: ElasticsearchDistributedLock;
}

export class ElasticsearchFavoritesAdapter extends ElasticsearchIndexAdapter<
	FavoriteItemSearchFilters,
	SearchableFavoriteItem
> {
	constructor(options: ElasticsearchFavoritesAdapterOptions) {
		super({
			client: options.client,
			index: ELASTICSEARCH_INDEX_DEFINITIONS.favorite_items,
			searchableFields: [
				'name^4',
				'name.prefix^3',
				'tags^3',
				'tags.prefix^2',
				'terms^2',
				'terms.prefix',
				'altText',
				'filename',
				'filename.prefix',
			],
			searchType: 'bool_prefix',
			operator: 'and',
			buildFilters: buildFavoritesFilters,
			buildSort: (): Array<SortCombinations> => [{_score: {order: 'desc'}}, {rankAt: {order: 'desc'}}],
			lock: options.lock,
		});
	}
}

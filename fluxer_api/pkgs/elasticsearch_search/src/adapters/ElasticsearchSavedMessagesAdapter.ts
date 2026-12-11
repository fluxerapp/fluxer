// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Client} from '@elastic/elasticsearch';
import type {SortCombinations} from '@elastic/elasticsearch/lib/api/types';
import type {
	SavedMessageSearchFilters,
	SearchableSavedMessage,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';
import type {ElasticsearchDistributedLock} from '@pkgs/elasticsearch_search/src/adapters/ElasticsearchIndexAdapter';
import {ElasticsearchIndexAdapter} from '@pkgs/elasticsearch_search/src/adapters/ElasticsearchIndexAdapter';
import type {ElasticsearchFilter} from '@pkgs/elasticsearch_search/src/ElasticsearchFilterUtils';
import {compactFilters, esTermFilter} from '@pkgs/elasticsearch_search/src/ElasticsearchFilterUtils';
import {ELASTICSEARCH_INDEX_DEFINITIONS} from '@pkgs/elasticsearch_search/src/ElasticsearchIndexDefinitions';

function buildSavedMessageFilters(filters: SavedMessageSearchFilters): Array<ElasticsearchFilter | undefined> {
	return compactFilters([
		esTermFilter('userId', filters.userId),
		filters.guildId ? esTermFilter('guildId', filters.guildId) : undefined,
		filters.channelId ? esTermFilter('channelId', filters.channelId) : undefined,
		filters.authorId ? esTermFilter('authorId', filters.authorId) : undefined,
		filters.hasAttachment ? esTermFilter('hasAttachment', true) : undefined,
	]);
}

export interface ElasticsearchSavedMessagesAdapterOptions {
	client: Client;
	lock?: ElasticsearchDistributedLock;
}

export class ElasticsearchSavedMessagesAdapter extends ElasticsearchIndexAdapter<
	SavedMessageSearchFilters,
	SearchableSavedMessage
> {
	constructor(options: ElasticsearchSavedMessagesAdapterOptions) {
		super({
			client: options.client,
			index: ELASTICSEARCH_INDEX_DEFINITIONS.saved_messages,
			searchableFields: [
				'name^4',
				'tags^3',
				'content^3',
				'content.prefix^2',
				'authorName^2',
				'authorName.prefix',
				'originName^2',
				'mentionNames',
				'embedText',
				'filename',
			],
			searchType: 'bool_prefix',
			operator: 'and',
			buildFilters: buildSavedMessageFilters,
			buildSort: (): Array<SortCombinations> => [{_score: {order: 'desc'}}, {savedAt: {order: 'desc'}}],
			lock: options.lock,
		});
	}
}

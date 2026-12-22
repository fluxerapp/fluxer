// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Client} from '@elastic/elasticsearch';
import type {SortCombinations} from '@elastic/elasticsearch/lib/api/types';
import type {
	ReportGroupSearchOptions,
	ReportGroupSearchResult,
	ReportSearchFilters,
	SearchableReport,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';
import type {ElasticsearchDistributedLock} from '@pkgs/elasticsearch_search/src/adapters/ElasticsearchIndexAdapter';
import {
	ElasticsearchIndexAdapter,
	SEARCH_QUERY_REQUEST,
} from '@pkgs/elasticsearch_search/src/adapters/ElasticsearchIndexAdapter';
import type {ElasticsearchFilter} from '@pkgs/elasticsearch_search/src/ElasticsearchFilterUtils';
import {
	compactFilters,
	esExistsFilter,
	esNotExistsFilter,
	esTermFilter,
} from '@pkgs/elasticsearch_search/src/ElasticsearchFilterUtils';
import {ELASTICSEARCH_INDEX_DEFINITIONS} from '@pkgs/elasticsearch_search/src/ElasticsearchIndexDefinitions';

function buildReportFilters(filters: ReportSearchFilters): Array<ElasticsearchFilter | undefined> {
	const clauses: Array<ElasticsearchFilter | undefined> = [];
	if (filters.reporterId) clauses.push(esTermFilter('reporterId', filters.reporterId));
	if (filters.status !== undefined) clauses.push(esTermFilter('status', filters.status));
	if (filters.reportType !== undefined) clauses.push(esTermFilter('reportType', filters.reportType));
	if (filters.category) clauses.push(esTermFilter('category', filters.category));
	if (filters.reason) clauses.push(esTermFilter('reason', filters.reason));
	if (filters.reportedUserId) clauses.push(esTermFilter('reportedUserId', filters.reportedUserId));
	if (filters.reportedWebhookId) clauses.push(esTermFilter('reportedWebhookId', filters.reportedWebhookId));
	if (filters.reportedGuildId) clauses.push(esTermFilter('reportedGuildId', filters.reportedGuildId));
	if (filters.reportedMessageId) clauses.push(esTermFilter('reportedMessageId', filters.reportedMessageId));
	if (filters.reportedChannelId) clauses.push(esTermFilter('reportedChannelId', filters.reportedChannelId));
	if (filters.guildContextId) clauses.push(esTermFilter('guildContextId', filters.guildContextId));
	if (filters.resolvedByAdminId) clauses.push(esTermFilter('resolvedByAdminId', filters.resolvedByAdminId));
	if (filters.isResolved !== undefined) {
		clauses.push(filters.isResolved ? esExistsFilter('resolvedAt') : esNotExistsFilter('resolvedAt'));
	}
	if (filters.targetKey) clauses.push(esTermFilter('targetKey', filters.targetKey));
	if (filters.missingTargetKey) clauses.push(esNotExistsFilter('targetKey'));
	return compactFilters(clauses);
}

function buildReportSort(filters: ReportSearchFilters): Array<SortCombinations> | undefined {
	const sortBy = filters.sortBy ?? 'reportedAt';
	if (sortBy === 'relevance') return undefined;
	const sortOrder = filters.sortOrder ?? 'desc';
	return [{[sortBy]: {order: sortOrder}}];
}

const EXACT_CARDINALITY_THRESHOLD = 40000;
const GROUP_TERM_LIMIT = 50;
const GROUP_MESSAGE_LIMIT = 20;

interface TermsBuckets {
	buckets: Array<{key: string | number; doc_count: number}>;
}

interface ReportGroupBucket {
	key: string;
	doc_count: number;
	oldest: {value: number | null};
	newest: {value: number | null};
	reporters: {value: number};
	message_count: {value: number};
	categories: TermsBuckets;
	reasons: TermsBuckets;
	messages: TermsBuckets;
	sample: {hits: {hits: Array<{_id: string}>}};
}

interface ReportGroupAggregations {
	group_count: {value: number};
	groups: {buckets: Array<ReportGroupBucket>};
}

function bucketCounts(terms: TermsBuckets): Record<string, number> {
	return Object.fromEntries(terms.buckets.map((bucket) => [String(bucket.key), bucket.doc_count]));
}

export interface ElasticsearchReportAdapterOptions {
	client: Client;
	lock?: ElasticsearchDistributedLock;
}

export class ElasticsearchReportAdapter extends ElasticsearchIndexAdapter<ReportSearchFilters, SearchableReport> {
	constructor(options: ElasticsearchReportAdapterOptions) {
		super({
			client: options.client,
			index: ELASTICSEARCH_INDEX_DEFINITIONS.reports,
			searchableFields: ['category', 'additionalInfo', 'reportedGuildName', 'reportedChannelName'],
			buildFilters: buildReportFilters,
			buildSort: buildReportSort,
			lock: options.lock,
		});
	}

	async searchGroups(
		query: string,
		filters: ReportSearchFilters,
		options: ReportGroupSearchOptions,
	): Promise<ReportGroupSearchResult> {
		this.assertInitialised();
		const order = options.sortOrder;
		const response = await this.client.search(
			{
				index: this.indexDefinition.indexName,
				size: 0,
				track_total_hits: false,
				query: this.buildSearchQuery(query, filters),
				aggs: {
					group_count: {cardinality: {field: 'targetKey', precision_threshold: EXACT_CARDINALITY_THRESHOLD}},
					groups: {
						terms: {
							field: 'targetKey',
							size: options.offset + options.limit,
							order: [{[order === 'asc' ? 'oldest' : 'newest']: order}, {_key: 'asc'}],
						},
						aggs: {
							oldest: {min: {field: 'reportedAt'}},
							newest: {max: {field: 'reportedAt'}},
							reporters: {cardinality: {field: 'reporterId', precision_threshold: EXACT_CARDINALITY_THRESHOLD}},
							message_count: {
								cardinality: {field: 'reportedMessageId', precision_threshold: EXACT_CARDINALITY_THRESHOLD},
							},
							categories: {terms: {field: 'category.keyword', size: GROUP_TERM_LIMIT}},
							reasons: {terms: {field: 'reason', size: GROUP_TERM_LIMIT}},
							messages: {terms: {field: 'reportedMessageId', size: GROUP_MESSAGE_LIMIT}},
							sample: {
								top_hits: {size: 1, _source: false, sort: [{reportedAt: {order}}, {id: {order: 'asc'}}]},
							},
							page: {bucket_sort: {from: options.offset, size: options.limit}},
						},
					},
				},
			},
			SEARCH_QUERY_REQUEST,
		);
		const aggregations = response.aggregations as unknown as ReportGroupAggregations;
		return {
			total: aggregations.group_count.value,
			groups: aggregations.groups.buckets.map((bucket) => ({
				targetKey: bucket.key,
				reportCount: bucket.doc_count,
				reporterCount: bucket.reporters.value,
				messageCount: bucket.message_count.value,
				oldestReportedAt: bucket.oldest.value ?? 0,
				newestReportedAt: bucket.newest.value ?? 0,
				sampleReportId: bucket.sample.hits.hits[0]?._id ?? '',
				categories: bucketCounts(bucket.categories),
				reasons: bucketCounts(bucket.reasons),
				messages: bucketCounts(bucket.messages),
			})),
		};
	}
}

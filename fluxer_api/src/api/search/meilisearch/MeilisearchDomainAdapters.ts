// SPDX-License-Identifier: AGPL-3.0-or-later

import type {MeilisearchClient} from '@app/api/search/meilisearch/MeilisearchClient';
import {
	compactMeiliFilters,
	joinMeiliFilters,
	type MeilisearchFilter,
	meiliAndTerms,
	meiliExcludeAny,
	meiliExistsFilter,
	meiliNotExistsFilter,
	meiliRangeFilter,
	meiliTermFilter,
	meiliTermsFilter,
} from '@app/api/search/meilisearch/MeilisearchFilterUtils';
import {
	MeilisearchIndexAdapter,
	type MeilisearchSearchResponse,
} from '@app/api/search/meilisearch/MeilisearchIndexAdapter';
import {MEILISEARCH_INDEX_DEFINITIONS} from '@app/api/search/meilisearch/MeilisearchIndexDefinitions';
import {SEARCH_QUERY_TIMEOUT_MS} from '@fluxer/constants/src/Timeouts';
import type {SearchOptions, SearchResult} from '@fluxer/schema/src/contracts/search/SearchAdapterTypes';
import type {
	AuditLogSearchFilters,
	FavoriteItemSearchFilters,
	GuildMemberSearchFilters,
	GuildSearchFilters,
	MessageSearchFilters,
	ReportGroupSearchOptions,
	ReportGroupSearchResult,
	ReportSearchFilters,
	SavedMessageSearchFilters,
	SearchableAuditLog,
	SearchableFavoriteItem,
	SearchableGuild,
	SearchableGuildMember,
	SearchableMessage,
	SearchableReport,
	SearchableSavedMessage,
	SearchableThread,
	SearchableUser,
	ThreadSearchCursor,
	ThreadSearchFilters,
	UserSearchFilters,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';

const HAS_FIELD_MAP: Record<string, string> = {
	image: 'hasImage',
	sound: 'hasSound',
	video: 'hasVideo',
	file: 'hasFile',
	sticker: 'hasSticker',
	embed: 'hasEmbed',
	link: 'hasLink',
	poll: 'hasPoll',
	snapshot: 'hasForward',
};

interface MeilisearchAdapterOptions {
	client: MeilisearchClient;
}

function snowflakeSeconds(snowflake: string): number {
	return Math.floor(snowflakeToDate(BigInt(snowflake)).getTime() / 1000);
}

function buildSort(sortBy: string, sortOrder: 'asc' | 'desc' | undefined): Array<string> | undefined {
	if (sortBy === 'relevance') return undefined;
	const direction = sortOrder ?? 'desc';
	return [`${sortBy}:${direction}`, `id:${direction}`];
}

function buildTimestampSort(filters: MessageSearchFilters | AuditLogSearchFilters): Array<string> | undefined {
	return buildSort(filters.sortBy === 'relevance' ? 'relevance' : 'createdAt', filters.sortOrder);
}

function buildMessageFilters(filters: MessageSearchFilters): Array<MeilisearchFilter | undefined> {
	const clauses: Array<MeilisearchFilter | undefined> = [];
	if (filters.guildId) clauses.push(meiliTermFilter('guildId', filters.guildId));
	if (filters.channelId) clauses.push(meiliTermFilter('channelId', filters.channelId));
	if (filters.channelIds && filters.channelIds.length > 0)
		clauses.push(meiliTermsFilter('channelId', filters.channelIds));
	clauses.push(...meiliExcludeAny('channelId', filters.excludeChannelIds ?? []));
	if (filters.authorId && filters.authorId.length > 0) clauses.push(meiliTermsFilter('authorId', filters.authorId));
	clauses.push(...meiliExcludeAny('authorId', filters.excludeAuthorIds ?? []));
	if (filters.authorType && filters.authorType.length > 0)
		clauses.push(meiliTermsFilter('authorType', filters.authorType));
	clauses.push(...meiliExcludeAny('authorType', filters.excludeAuthorType ?? []));
	clauses.push(...meiliAndTerms('mentionedUserIds', filters.mentions ?? []));
	clauses.push(...meiliExcludeAny('mentionedUserIds', filters.excludeMentions ?? []));
	if (filters.mentionEveryone !== undefined) clauses.push(meiliTermFilter('mentionEveryone', filters.mentionEveryone));
	if (filters.pinned !== undefined) clauses.push(meiliTermFilter('isPinned', filters.pinned));
	for (const hasType of filters.has ?? []) {
		const field = HAS_FIELD_MAP[hasType];
		if (field) clauses.push(meiliTermFilter(field, true));
	}
	for (const hasType of filters.excludeHas ?? []) {
		const field = HAS_FIELD_MAP[hasType];
		if (field) clauses.push(meiliTermFilter(field, false));
	}
	clauses.push(...meiliAndTerms('embedTypes', filters.embedType ?? []));
	clauses.push(...meiliExcludeAny('embedTypes', filters.excludeEmbedTypes ?? []));
	clauses.push(...meiliAndTerms('embedProviders', filters.embedProvider ?? []));
	clauses.push(...meiliExcludeAny('embedProviders', filters.excludeEmbedProviders ?? []));
	clauses.push(...meiliAndTerms('linkHostnames', filters.linkHostname ?? []));
	clauses.push(...meiliExcludeAny('linkHostnames', filters.excludeLinkHostnames ?? []));
	clauses.push(...meiliAndTerms('attachmentFilenames', filters.attachmentFilename ?? []));
	clauses.push(...meiliExcludeAny('attachmentFilenames', filters.excludeAttachmentFilenames ?? []));
	clauses.push(...meiliAndTerms('attachmentExtensions', filters.attachmentExtension ?? []));
	clauses.push(...meiliExcludeAny('attachmentExtensions', filters.excludeAttachmentExtensions ?? []));
	if (filters.maxId != null) clauses.push(meiliRangeFilter('createdAt', {lt: snowflakeSeconds(filters.maxId)}));
	if (filters.minId != null) clauses.push(meiliRangeFilter('createdAt', {gt: snowflakeSeconds(filters.minId)}));
	return compactMeiliFilters(clauses);
}

function buildMessageQuery(query: string, filters: MessageSearchFilters): string {
	const terms = [...(filters.contents ?? []), query].filter((term) => term.trim().length > 0);
	const phrases = (filters.exactPhrases ?? []).map((phrase) => `"${phrase.replaceAll('"', '\\"')}"`);
	return [...terms, ...phrases].join(' ').trim();
}

function buildGuildFilters(filters: GuildSearchFilters): Array<MeilisearchFilter | undefined> {
	const clauses: Array<MeilisearchFilter | undefined> = [];
	if (filters.ownerId) clauses.push(meiliTermFilter('ownerId', filters.ownerId));
	if (filters.verificationLevel !== undefined)
		clauses.push(meiliTermFilter('verificationLevel', filters.verificationLevel));
	if (filters.mfaLevel !== undefined) clauses.push(meiliTermFilter('mfaLevel', filters.mfaLevel));
	if (filters.nsfwLevel !== undefined) clauses.push(meiliTermFilter('nsfwLevel', filters.nsfwLevel));
	clauses.push(...meiliAndTerms('features', filters.hasFeature ?? []));
	if (filters.isDiscoverable !== undefined) clauses.push(meiliTermFilter('isDiscoverable', filters.isDiscoverable));
	if (filters.discoveryCategory !== undefined)
		clauses.push(meiliTermFilter('discoveryCategory', filters.discoveryCategory));
	if (filters.discoveryPrimaryLanguage !== undefined)
		clauses.push(meiliTermFilter('discoveryPrimaryLanguage', filters.discoveryPrimaryLanguage));
	if (filters.discoveryTag !== undefined && filters.discoveryTag.length > 0) {
		clauses.push(meiliTermFilter('discoveryTags', filters.discoveryTag.toLowerCase()));
	}
	return compactMeiliFilters(clauses);
}

function buildUserFilters(filters: UserSearchFilters): Array<MeilisearchFilter | undefined> {
	const clauses: Array<MeilisearchFilter | undefined> = [];
	if (filters.isBot !== undefined) clauses.push(meiliTermFilter('isBot', filters.isBot));
	if (filters.isSystem !== undefined) clauses.push(meiliTermFilter('isSystem', filters.isSystem));
	if (filters.emailVerified !== undefined) clauses.push(meiliTermFilter('emailVerified', filters.emailVerified));
	if (filters.emailBounced !== undefined) clauses.push(meiliTermFilter('emailBounced', filters.emailBounced));
	if (filters.hasPremium !== undefined)
		clauses.push(filters.hasPremium ? meiliExistsFilter('premiumType') : meiliNotExistsFilter('premiumType'));
	if (filters.isTempBanned !== undefined)
		clauses.push(filters.isTempBanned ? meiliExistsFilter('tempBannedUntil') : meiliNotExistsFilter('tempBannedUntil'));
	if (filters.isPendingDeletion !== undefined) {
		clauses.push(
			filters.isPendingDeletion ? meiliExistsFilter('pendingDeletionAt') : meiliNotExistsFilter('pendingDeletionAt'),
		);
	}
	clauses.push(...meiliAndTerms('acls', filters.hasAcl ?? []));
	if (filters.createdAtGreaterThanOrEqual !== undefined) {
		clauses.push(meiliRangeFilter('createdAt', {gte: filters.createdAtGreaterThanOrEqual}));
	}
	if (filters.createdAtLessThanOrEqual !== undefined) {
		clauses.push(meiliRangeFilter('createdAt', {lte: filters.createdAtLessThanOrEqual}));
	}
	return compactMeiliFilters(clauses);
}

function buildReportFilters(filters: ReportSearchFilters): Array<MeilisearchFilter | undefined> {
	const clauses: Array<MeilisearchFilter | undefined> = [];
	if (filters.reporterId) clauses.push(meiliTermFilter('reporterId', filters.reporterId));
	if (filters.status !== undefined) clauses.push(meiliTermFilter('status', filters.status));
	if (filters.reportType !== undefined) clauses.push(meiliTermFilter('reportType', filters.reportType));
	if (filters.category) clauses.push(meiliTermFilter('category', filters.category));
	if (filters.reason) clauses.push(meiliTermFilter('reason', filters.reason));
	if (filters.reportedUserId) clauses.push(meiliTermFilter('reportedUserId', filters.reportedUserId));
	if (filters.reportedWebhookId) clauses.push(meiliTermFilter('reportedWebhookId', filters.reportedWebhookId));
	if (filters.reportedGuildId) clauses.push(meiliTermFilter('reportedGuildId', filters.reportedGuildId));
	if (filters.reportedMessageId) clauses.push(meiliTermFilter('reportedMessageId', filters.reportedMessageId));
	if (filters.reportedChannelId) clauses.push(meiliTermFilter('reportedChannelId', filters.reportedChannelId));
	if (filters.guildContextId) clauses.push(meiliTermFilter('guildContextId', filters.guildContextId));
	if (filters.resolvedByAdminId) clauses.push(meiliTermFilter('resolvedByAdminId', filters.resolvedByAdminId));
	if (filters.isResolved !== undefined)
		clauses.push(filters.isResolved ? meiliExistsFilter('resolvedAt') : meiliNotExistsFilter('resolvedAt'));
	if (filters.targetKey) clauses.push(meiliTermFilter('targetKey', filters.targetKey));
	if (filters.missingTargetKey) clauses.push(meiliNotExistsFilter('targetKey'));
	return compactMeiliFilters(clauses);
}

const GROUP_MESSAGE_LIMIT = 20;

function topCounts(counts: Record<string, number> | undefined, limit: number): Record<string, number> {
	return Object.fromEntries(
		Object.entries(counts ?? {})
			.sort(([leftKey, left], [rightKey, right]) => right - left || leftKey.localeCompare(rightKey))
			.slice(0, limit),
	);
}

function buildAuditLogFilters(filters: AuditLogSearchFilters): Array<MeilisearchFilter | undefined> {
	const clauses: Array<MeilisearchFilter | undefined> = [];
	if (filters.adminUserId) clauses.push(meiliTermFilter('adminUserId', filters.adminUserId));
	if (filters.targetType) clauses.push(meiliTermFilter('targetType', filters.targetType));
	if (filters.targetId) clauses.push(meiliTermFilter('targetId', filters.targetId));
	if (filters.action) clauses.push(meiliTermFilter('action', filters.action));
	if (filters.actions && filters.actions.length > 0) clauses.push(meiliTermsFilter('action', filters.actions));
	clauses.push(...meiliExcludeAny('action', filters.excludeActions ?? []));
	return compactMeiliFilters(clauses);
}

function buildGuildMemberFilters(filters: GuildMemberSearchFilters): Array<MeilisearchFilter | undefined> {
	const clauses: Array<MeilisearchFilter | undefined> = [];
	clauses.push(meiliTermFilter('guildId', filters.guildId));
	clauses.push(...meiliAndTerms('roleIds', filters.roleIds ?? []));
	if (filters.joinedAtGte !== undefined) clauses.push(meiliRangeFilter('joinedAt', {gte: filters.joinedAtGte}));
	if (filters.joinedAtLte !== undefined) clauses.push(meiliRangeFilter('joinedAt', {lte: filters.joinedAtLte}));
	if (filters.joinSourceType && filters.joinSourceType.length > 0) {
		clauses.push(meiliTermsFilter('joinSourceType', filters.joinSourceType));
	}
	if (filters.sourceInviteCode && filters.sourceInviteCode.length > 0) {
		clauses.push(meiliTermsFilter('sourceInviteCode', filters.sourceInviteCode));
	}
	if (filters.userCreatedAtGte !== undefined)
		clauses.push(meiliRangeFilter('userCreatedAt', {gte: filters.userCreatedAtGte}));
	if (filters.userCreatedAtLte !== undefined)
		clauses.push(meiliRangeFilter('userCreatedAt', {lte: filters.userCreatedAtLte}));
	if (filters.isBot !== undefined) clauses.push(meiliTermFilter('isBot', filters.isBot));
	return compactMeiliFilters(clauses);
}

export class MeilisearchMessageAdapter extends MeilisearchIndexAdapter<MessageSearchFilters, SearchableMessage> {
	constructor(options: MeilisearchAdapterOptions) {
		super({
			client: options.client,
			index: MEILISEARCH_INDEX_DEFINITIONS.messages,
			buildFilters: buildMessageFilters,
			buildSort: buildTimestampSort,
			buildQuery: buildMessageQuery,
			matchingStrategy: 'all',
		});
	}

	override async search(
		query: string,
		filters: MessageSearchFilters,
		options?: SearchOptions,
	): Promise<SearchResult<SearchableMessage>> {
		if (filters.channelIds?.length === 0) {
			return {hits: [], total: 0};
		}
		return super.search(query, filters, options);
	}
}

export class MeilisearchGuildAdapter extends MeilisearchIndexAdapter<GuildSearchFilters, SearchableGuild> {
	constructor(options: MeilisearchAdapterOptions) {
		super({
			client: options.client,
			index: MEILISEARCH_INDEX_DEFINITIONS.guilds,
			buildFilters: buildGuildFilters,
			buildSort: (filters) => buildSort(filters.sortBy ?? 'createdAt', filters.sortOrder),
		});
	}
}

export class MeilisearchUserAdapter extends MeilisearchIndexAdapter<UserSearchFilters, SearchableUser> {
	constructor(options: MeilisearchAdapterOptions) {
		super({
			client: options.client,
			index: MEILISEARCH_INDEX_DEFINITIONS.users,
			buildFilters: buildUserFilters,
			buildSearchableAttributes: (filters) =>
				filters.excludeEmail ? ['username', 'id'] : MEILISEARCH_INDEX_DEFINITIONS.users.searchableAttributes,
			buildSort: (filters) => buildSort(filters.sortBy ?? 'createdAt', filters.sortOrder),
		});
	}
}

export class MeilisearchReportAdapter extends MeilisearchIndexAdapter<ReportSearchFilters, SearchableReport> {
	constructor(options: MeilisearchAdapterOptions) {
		super({
			client: options.client,
			index: MEILISEARCH_INDEX_DEFINITIONS.reports,
			buildFilters: buildReportFilters,
			buildSort: (filters) => buildSort(filters.sortBy ?? 'reportedAt', filters.sortOrder),
		});
	}

	async searchGroups(
		query: string,
		filters: ReportSearchFilters,
		options: ReportGroupSearchOptions,
	): Promise<ReportGroupSearchResult> {
		this.assertInitialised();
		const indexUid = this.indexDefinition.uid;
		const path = `/indexes/${encodeURIComponent(indexUid)}/search`;
		const filterClauses = this.buildFilters(filters);
		const base = {
			q: query,
			attributesToSearchOn: this.indexDefinition.searchableAttributes,
			showRankingScore: false,
		};
		const filter = joinMeiliFilters(filterClauses);
		const [page, count] = await Promise.all([
			this.client.request<MeilisearchSearchResponse<Pick<SearchableReport, 'id' | 'targetKey'>>>(
				'POST',
				path,
				{
					...base,
					filter,
					distinct: 'targetKey',
					sort: [`reportedAt:${options.sortOrder}`, 'id:asc'],
					offset: options.offset,
					limit: options.limit,
					attributesToRetrieve: ['id', 'targetKey'],
				},
				SEARCH_QUERY_TIMEOUT_MS,
			),
			this.client.request<MeilisearchSearchResponse<never>>(
				'POST',
				path,
				{...base, filter, distinct: 'targetKey', page: 1, hitsPerPage: 0},
				SEARCH_QUERY_TIMEOUT_MS,
			),
		]);
		if (page.hits.length === 0) {
			return {groups: [], total: count.totalHits ?? 0};
		}
		const queries = page.hits.flatMap((hit) => {
			const groupFilter = joinMeiliFilters([...filterClauses, meiliTermFilter('targetKey', hit.targetKey)]);
			return [
				{
					indexUid,
					...base,
					filter: groupFilter,
					page: 1,
					hitsPerPage: 0,
					facets: ['category', 'reason', 'reportedMessageId', 'reportedAt'],
				},
				{indexUid, ...base, filter: groupFilter, distinct: 'reporterId', page: 1, hitsPerPage: 0},
			];
		});
		const {results} = await this.client.request<{results: Array<MeilisearchSearchResponse<never>>}>(
			'POST',
			'/multi-search',
			{queries},
			SEARCH_QUERY_TIMEOUT_MS,
		);
		return {
			total: count.totalHits ?? 0,
			groups: page.hits.map((hit, index) => {
				const stats = results[index * 2]!;
				const reporters = results[index * 2 + 1]!;
				const reportedAt = stats.facetStats?.['reportedAt'];
				const messages = stats.facetDistribution?.['reportedMessageId'] ?? {};
				return {
					targetKey: hit.targetKey,
					reportCount: stats.totalHits ?? 0,
					reporterCount: reporters.totalHits ?? 0,
					messageCount: Object.keys(messages).length,
					oldestReportedAt: reportedAt?.min ?? 0,
					newestReportedAt: reportedAt?.max ?? 0,
					sampleReportId: hit.id,
					categories: stats.facetDistribution?.['category'] ?? {},
					reasons: stats.facetDistribution?.['reason'] ?? {},
					messages: topCounts(messages, GROUP_MESSAGE_LIMIT),
				};
			}),
		};
	}
}

export class MeilisearchAuditLogAdapter extends MeilisearchIndexAdapter<AuditLogSearchFilters, SearchableAuditLog> {
	constructor(options: MeilisearchAdapterOptions) {
		super({
			client: options.client,
			index: MEILISEARCH_INDEX_DEFINITIONS.audit_logs,
			buildFilters: buildAuditLogFilters,
			buildSort: buildTimestampSort,
		});
	}
}

export class MeilisearchGuildMemberAdapter extends MeilisearchIndexAdapter<
	GuildMemberSearchFilters,
	SearchableGuildMember
> {
	constructor(options: MeilisearchAdapterOptions) {
		super({
			client: options.client,
			index: MEILISEARCH_INDEX_DEFINITIONS.guild_members,
			buildFilters: buildGuildMemberFilters,
			buildSort: (filters) => buildSort(filters.sortBy ?? 'joinedAt', filters.sortOrder),
		});
	}
}

const THREAD_SORT_FIELDS = {
	last_message_time: 'lastMessageAt',
	archive_time: 'archivedAt',
	creation_time: 'createdAt',
} as const;

function threadCursorFilter(cursor: ThreadSearchCursor, op: '>' | '<'): MeilisearchFilter {
	return `(createdAt ${op} ${cursor.createdAt} OR (createdAt = ${cursor.createdAt} AND idSequence ${op} ${cursor.idSequence}))`;
}

function buildThreadFilters(filters: ThreadSearchFilters): Array<MeilisearchFilter | undefined> {
	const clauses: Array<MeilisearchFilter | undefined> = [
		meiliTermFilter('guildId', filters.guildId),
		meiliTermFilter('parentId', filters.parentId),
	];
	if (filters.publicOnly) {
		const privateIds = meiliTermsFilter('id', filters.privateThreadIds ?? []);
		const publicTypes = meiliTermsFilter('type', [10, 11]);
		clauses.push(privateIds ? `(${publicTypes} OR ${privateIds})` : publicTypes);
	}
	if (filters.archived !== undefined) clauses.push(meiliTermFilter('archived', filters.archived));
	if (filters.tagIds && filters.tagIds.length > 0) {
		if (filters.tagSetting === 'match_all') clauses.push(...meiliAndTerms('appliedTagIds', filters.tagIds));
		else clauses.push(meiliTermsFilter('appliedTagIds', filters.tagIds));
	}
	if (filters.after) clauses.push(threadCursorFilter(filters.after, '>'));
	if (filters.before) clauses.push(threadCursorFilter(filters.before, '<'));
	return compactMeiliFilters(clauses);
}

export class MeilisearchThreadAdapter extends MeilisearchIndexAdapter<ThreadSearchFilters, SearchableThread> {
	constructor(options: MeilisearchAdapterOptions) {
		super({
			client: options.client,
			index: MEILISEARCH_INDEX_DEFINITIONS.threads,
			buildFilters: buildThreadFilters,
			buildSort: (filters) => {
				const sortBy = filters.sortBy ?? 'last_message_time';
				if (sortBy === 'relevance') return undefined;
				const direction = filters.sortOrder ?? 'desc';
				return [...new Set([THREAD_SORT_FIELDS[sortBy], 'createdAt', 'idSequence'])].map(
					(field) => `${field}:${direction}`,
				);
			},
		});
	}
}

function buildFavoritesFilters(filters: FavoriteItemSearchFilters): Array<MeilisearchFilter | undefined> {
	return compactMeiliFilters([
		meiliTermFilter('userId', filters.userId),
		filters.kinds && filters.kinds.length > 0 ? meiliTermsFilter('kind', filters.kinds) : undefined,
	]);
}

export class MeilisearchFavoritesAdapter extends MeilisearchIndexAdapter<
	FavoriteItemSearchFilters,
	SearchableFavoriteItem
> {
	constructor(options: MeilisearchAdapterOptions) {
		super({
			client: options.client,
			index: MEILISEARCH_INDEX_DEFINITIONS.favorite_items,
			buildFilters: buildFavoritesFilters,
			buildSort: () => ['rankAt:desc'],
			matchingStrategy: 'all',
		});
	}
}

function buildSavedMessageFilters(filters: SavedMessageSearchFilters): Array<MeilisearchFilter | undefined> {
	return compactMeiliFilters([
		meiliTermFilter('userId', filters.userId),
		filters.guildId ? meiliTermFilter('guildId', filters.guildId) : undefined,
		filters.channelId ? meiliTermFilter('channelId', filters.channelId) : undefined,
		filters.authorId ? meiliTermFilter('authorId', filters.authorId) : undefined,
		filters.hasAttachment ? meiliTermFilter('hasAttachment', true) : undefined,
	]);
}

export class MeilisearchSavedMessagesAdapter extends MeilisearchIndexAdapter<
	SavedMessageSearchFilters,
	SearchableSavedMessage
> {
	constructor(options: MeilisearchAdapterOptions) {
		super({
			client: options.client,
			index: MEILISEARCH_INDEX_DEFINITIONS.saved_messages,
			buildFilters: buildSavedMessageFilters,
			buildSort: () => ['savedAt:desc'],
			matchingStrategy: 'all',
		});
	}
}

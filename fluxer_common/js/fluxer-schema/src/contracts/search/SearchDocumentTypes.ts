// SPDX-License-Identifier: AGPL-3.0-or-later

import type {JoinSourceType} from '@fluxer/constants/src/GuildConstants';

export interface SearchableMessage {
	readonly [key: string]: unknown;
	id: string;
	channelId: string;
	guildId: string | null;
	authorId: string | null;
	authorType: 'user' | 'bot' | 'webhook';
	content: string | null;
	createdAt: number;
	editedAt: number | null;
	isPinned: boolean;
	mentionedUserIds: Array<string>;
	mentionEveryone: boolean;
	hasLink: boolean;
	hasEmbed: boolean;
	hasPoll: boolean;
	hasFile: boolean;
	hasVideo: boolean;
	hasImage: boolean;
	hasSound: boolean;
	hasSticker: boolean;
	hasForward: boolean;
	embedTypes: Array<string>;
	embedProviders: Array<string>;
	embedContent: Array<string>;
	linkHostnames: Array<string>;
	attachmentFilenames: Array<string>;
	attachmentExtensions: Array<string>;
}

export interface MessageSearchFilters {
	maxId?: string;
	minId?: string;
	content?: string;
	contents?: Array<string>;
	exactPhrases?: Array<string>;
	guildId?: string;
	channelId?: string;
	channelIds?: Array<string>;
	excludeChannelIds?: Array<string>;
	authorId?: Array<string>;
	authorType?: Array<string>;
	excludeAuthorType?: Array<string>;
	excludeAuthorIds?: Array<string>;
	mentions?: Array<string>;
	excludeMentions?: Array<string>;
	mentionEveryone?: boolean;
	pinned?: boolean;
	has?: Array<string>;
	excludeHas?: Array<string>;
	embedType?: Array<'image' | 'video' | 'sound' | 'article'>;
	excludeEmbedTypes?: Array<'image' | 'video' | 'sound' | 'article'>;
	embedProvider?: Array<string>;
	excludeEmbedProviders?: Array<string>;
	linkHostname?: Array<string>;
	excludeLinkHostnames?: Array<string>;
	attachmentFilename?: Array<string>;
	excludeAttachmentFilenames?: Array<string>;
	attachmentExtension?: Array<string>;
	excludeAttachmentExtensions?: Array<string>;
	sortBy?: 'timestamp' | 'relevance';
	sortOrder?: 'asc' | 'desc';
	includeNsfw?: boolean;
}

export interface SearchableGuild {
	id: string;
	ownerId: string;
	name: string;
	vanityUrlCode: string | null;
	iconHash: string | null;
	bannerHash: string | null;
	splashHash: string | null;
	features: Array<string>;
	badgeIds?: Array<string>;
	verificationLevel: number;
	mfaLevel: number;
	nsfwLevel: number;
	createdAt: number;
	memberCount: number;
	discoveryDescription: string | null;
	discoveryCategory: number | null;
	discoveryPrimaryLanguage: string | null;
	discoveryTags: Array<string>;
	isDiscoverable: boolean;
}

export interface GuildSearchFilters {
	ownerId?: string;
	verificationLevel?: number;
	mfaLevel?: number;
	nsfwLevel?: number;
	hasFeature?: Array<string>;
	isDiscoverable?: boolean;
	discoveryCategory?: number;
	discoveryPrimaryLanguage?: string;
	discoveryTag?: string;
	sortBy?: 'createdAt' | 'memberCount' | 'relevance';
	sortOrder?: 'asc' | 'desc';
}

export interface SearchableUser {
	id: string;
	username: string;
	discriminator: number;
	email: string | null;
	isBot: boolean;
	isSystem: boolean;
	flags: string;
	premiumType: number | null;
	emailVerified: boolean;
	emailBounced: boolean;
	acls: Array<string>;
	createdAt: number;
	lastActiveAt: number | null;
	tempBannedUntil: number | null;
	pendingDeletionAt: number | null;
	stripeSubscriptionId: string | null;
	stripeCustomerId: string | null;
}

export interface UserSearchFilters {
	isBot?: boolean;
	isSystem?: boolean;
	emailVerified?: boolean;
	emailBounced?: boolean;
	hasPremium?: boolean;
	isTempBanned?: boolean;
	isPendingDeletion?: boolean;
	hasAcl?: Array<string>;
	createdAtGreaterThanOrEqual?: number;
	createdAtLessThanOrEqual?: number;
	excludeEmail?: boolean;
	sortBy?: 'createdAt' | 'lastActiveAt' | 'relevance';
	sortOrder?: 'asc' | 'desc';
}

export interface SearchableReport {
	id: string;
	reporterId: string;
	reportedAt: number;
	status: number;
	reportType: number;
	category: string;
	reason: string | null;
	additionalInfo: string | null;
	reportedUserId: string | null;
	reportedWebhookId: string | null;
	reportedGuildId: string | null;
	reportedGuildName: string | null;
	reportedMessageId: string | null;
	reportedChannelId: string | null;
	reportedChannelName: string | null;
	guildContextId: string | null;
	resolvedAt: number | null;
	resolvedByAdminId: string | null;
	publicComment: string | null;
	createdAt: number;
	targetKey: string;
}

export interface ReportSearchFilters {
	reporterId?: string;
	status?: number;
	reportType?: number;
	category?: string;
	reason?: string;
	reportedUserId?: string;
	reportedWebhookId?: string;
	reportedGuildId?: string;
	reportedMessageId?: string;
	reportedChannelId?: string;
	guildContextId?: string;
	resolvedByAdminId?: string;
	isResolved?: boolean;
	targetKey?: string;
	missingTargetKey?: boolean;
	sortBy?: 'createdAt' | 'reportedAt' | 'resolvedAt' | 'relevance';
	sortOrder?: 'asc' | 'desc';
}

export interface ReportGroupSearchOptions {
	limit: number;
	offset: number;
	sortOrder: 'asc' | 'desc';
}

export interface ReportSearchGroup {
	targetKey: string;
	reportCount: number;
	reporterCount: number;
	messageCount: number;
	oldestReportedAt: number;
	newestReportedAt: number;
	sampleReportId: string;
	categories: Record<string, number>;
	reasons: Record<string, number>;
	messages: Record<string, number>;
}

export interface ReportGroupSearchResult {
	groups: Array<ReportSearchGroup>;
	total: number;
}

export interface SearchableAuditLog {
	id: string;
	logId: string;
	adminUserId: string;
	targetType: string;
	targetId: string;
	action: string;
	auditLogReason: string | null;
	createdAt: number;
}

export interface AuditLogSearchFilters {
	adminUserId?: string;
	targetType?: string;
	targetId?: string;
	action?: string;
	actions?: Array<string>;
	excludeActions?: Array<string>;
	sortBy?: 'createdAt' | 'relevance';
	sortOrder?: 'asc' | 'desc';
}

export interface SearchableGuildMember {
	readonly [key: string]: unknown;
	id: string;
	guildId: string;
	userId: string;
	username: string;
	usernameSearch: string;
	discriminator: string;
	globalName: string | null;
	nickname: string | null;
	roleIds: Array<string>;
	joinedAt: number;
	joinSourceType: JoinSourceType | null;
	sourceInviteCode: string | null;
	inviterId: string | null;
	userCreatedAt: number;
	isBot: boolean;
}

export interface GuildMemberSearchFilters {
	guildId: string;
	query?: string;
	roleIds?: Array<string>;
	joinedAtGte?: number;
	joinedAtLte?: number;
	joinSourceType?: Array<JoinSourceType>;
	sourceInviteCode?: Array<string>;
	userCreatedAtGte?: number;
	userCreatedAtLte?: number;
	isBot?: boolean;
	sortBy?: 'joinedAt' | 'relevance';
	sortOrder?: 'asc' | 'desc';
}

export interface SearchableThread {
	id: string;
	guildId: string;
	parentId: string;
	type: number;
	name: string;
	ownerId: string | null;
	archived: boolean;
	locked: boolean;
	appliedTagIds: Array<string>;
	createdAt: number;
	idSequence: number;
	lastMessageAt: number;
	archivedAt: number;
}

export interface ThreadSearchCursor {
	createdAt: number;
	idSequence: number;
}

export interface ThreadSearchFilters {
	guildId: string;
	parentId: string;
	publicOnly?: boolean;
	privateThreadIds?: Array<string>;
	archived?: boolean;
	tagIds?: Array<string>;
	tagSetting?: 'match_some' | 'match_all';
	after?: ThreadSearchCursor;
	before?: ThreadSearchCursor;
	sortBy?: 'last_message_time' | 'archive_time' | 'relevance' | 'creation_time';
	sortOrder?: 'asc' | 'desc';
}

export interface SearchableFavoriteItem {
	id: string;
	userId: string;
	kind: string;
	name: string;
	tags: Array<string>;
	altText: string;
	filename: string;
	terms: string;
	nsfw: boolean;
	size: number;
	favoritedAt: number;
	lastUsedAt: number;
	rankAt: number;
}

export interface FavoriteItemSearchFilters {
	userId: string;
	kinds?: Array<string>;
}

export interface SearchableSavedMessage {
	id: string;
	userId: string;
	name: string;
	tags: Array<string>;
	content: string;
	mentionNames: string;
	mentionUserIds: Array<string>;
	embedText: string;
	authorId: string;
	authorName: string;
	guildId: string;
	channelId: string;
	originName: string;
	filename: Array<string>;
	hasAttachment: boolean;
	messageAt: number;
	savedAt: number;
}

export interface SavedMessageSearchFilters {
	userId: string;
	guildId?: string;
	channelId?: string;
	authorId?: string;
	hasAttachment?: boolean;
}

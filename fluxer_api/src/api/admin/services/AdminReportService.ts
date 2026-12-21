// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import {buildAdminDownloadUrl} from '@app/api/admin/AdminSignedDownloads';
import {
	claimReportReview,
	clearReportReview,
	readReportReviewClaims,
	releaseReportReview,
} from '@app/api/admin/ReportReviewClaims';
import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {
	describeReporterNotice,
	type ReporterResolutionNotifier,
} from '@app/api/admin/services/ReporterResolutionNotifier';
import {supportResourcesSentKey} from '@app/api/admin/support/SupportResourcesSent';
import {
	type ChannelID,
	createReportID,
	createUserID,
	type GuildID,
	type ReportID,
	type UserID,
} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {makeAttachmentCdnKey} from '@app/api/channel/services/message/MessageHelpers';
import {
	adminMessageResponseAccess,
	createMessageResponseDataService,
} from '@app/api/channel/services/message/MessageResponseDataService';
import {resolveNsfwScopeChannel} from '@app/api/channel/utils/ThreadNsfwScope';
import type {MessageAttachment, MessageEmbed} from '@app/api/database/types/MessageTypes';
import type {IARReportNoteRow} from '@app/api/database/types/ReportTypes';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import {Logger} from '@app/api/Logger';
import {requireGrantedAdminACLs} from '@app/api/middleware/AdminMiddleware';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import {createRequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import type {Guild} from '@app/api/models/Guild';
import {describeReportFlowAnswers} from '@app/api/report/flows/ReportFlowRegistry';
import {findReportReason, listReportReasons} from '@app/api/report/flows/ReportReasonCatalog';
import {type IARMessageContext, type IARSubmission, ReportStatus, ReportType} from '@app/api/report/ReportModels';
import type {ReportRepository} from '@app/api/report/ReportRepository';
import type {ReportService} from '@app/api/report/ReportService';
import {getReportSearchService} from '@app/api/SearchFactory';
import {isHiddenPartial} from '@app/api/user/ProfileVisibility';
import {formatUserTag} from '@app/api/user/UserTag';
import {assertSafeByteSize} from '@app/api/utils/ByteSizeUtils';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import {DELETED_USER_DISCRIMINATOR, DELETED_USER_USERNAME} from '@fluxer/constants/src/UserConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {ReportAlreadyResolvedError} from '@fluxer/errors/src/domains/moderation/ReportAlreadyResolvedError';
import {UnknownReportError} from '@fluxer/errors/src/domains/moderation/UnknownReportError';
import type {ReportSearchFilters} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';
import type {ReportNoteListResponse, ReportNoteResponse} from '@fluxer/schema/src/domains/admin/AdminReportNoteSchemas';
import type {
	AdminReportReasonsResponse,
	ReportAdminResponseSchema,
	ReportItemOutcome,
	ResolveReportsResponse,
	SearchReportsRequest,
	UpdateReportRequest,
} from '@fluxer/schema/src/domains/admin/AdminSchemas';
import type {MessageResponse} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import type {ReportProfileAssetSnapshot} from '@fluxer/schema/src/domains/report/ReportProfileSnapshotSchemas';
import type {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {seconds} from 'itty-time';
import type {z} from 'zod';

interface AdminReportServiceDeps {
	apiContext: ApiContext;
	reportService: ReportService;
	reportRepository: ReportRepository;
	guildRepository: GuildRepository;
	channelRepository: ChannelRepository;
	storageService: IStorageService;
	auditService: AdminAuditService;
	userCacheService: UserCacheService;
	reporterResolutionNotifier: ReporterResolutionNotifier;
}

interface StaffReportResolution {
	adminUserId: UserID;
	acls: ReadonlySet<string>;
	publicComment: string | null;
	auditLogReason: string | null;
	notifyReporter: boolean;
	resolution: UpdateReportRequest['resolution'];
	outcome?: ReportItemOutcome;
	duplicateOf?: ReportID;
}

const LEFT_UP_OUTCOMES: ReadonlySet<ReportItemOutcome> = new Set(['no_violation', 'support_offered']);

const SUPPORT_OFFERED_UNFIT_CATEGORIES: ReadonlySet<string> = new Set(['child_safety', 'underage_user']);

export function supportOfferedFits(report: Pick<IARSubmission, 'reportType' | 'category' | 'reason'>): boolean {
	if (report.reportType === ReportType.GUILD || SUPPORT_OFFERED_UNFIT_CATEGORIES.has(report.category)) return false;
	const reason = report.reason ? findReportReason(report.reason) : null;
	return reason === null || reason.key === 'wellbeing_concern' || !reason.highestPriority;
}

function refuse(path: 'outcome' | 'duplicate_of'): never {
	throw InputValidationError.fromCode(path, ValidationErrorCodes.REPORT_OUTCOME_INVALID);
}

function staffOutcome(
	resolution: UpdateReportRequest['resolution'],
	outcome: ReportItemOutcome | undefined,
	duplicateOf: ReportID | undefined,
): ReportItemOutcome | null {
	if (resolution !== 'duplicate' && duplicateOf !== undefined) refuse('duplicate_of');
	switch (resolution) {
		case 'no_violation':
			if (outcome === undefined) return 'no_violation';
			if (!LEFT_UP_OUTCOMES.has(outcome)) refuse('outcome');
			return outcome;
		case 'actioned':
			if (outcome === undefined || LEFT_UP_OUTCOMES.has(outcome)) refuse('outcome');
			return outcome;
		case 'duplicate':
			if (outcome !== undefined) refuse('outcome');
			if (duplicateOf === undefined) refuse('duplicate_of');
			return null;
	}
}

interface ChannelContext {
	nsfw: boolean | null;
	contentWarningLevel: number;
	contentWarningText: string | null;
	guildId: GuildID | null;
}

interface ReportLookupCache {
	channelContextByChannelId: Map<string, ChannelContext | null>;
	guildByGuildId: Map<string, Guild | null>;
	reporterEmailByReporterId: Map<string, Promise<string | null>>;
}

function createReportLookupCache(): ReportLookupCache {
	return {
		channelContextByChannelId: new Map(),
		guildByGuildId: new Map(),
		reporterEmailByReporterId: new Map(),
	};
}

function mapUserPartialBotFlag(user: UserPartialResponse): boolean | null {
	if (user.bot) {
		return true;
	}
	const isUnresolved =
		user.username === DELETED_USER_USERNAME &&
		user.discriminator === DELETED_USER_DISCRIMINATOR.toString().padStart(4, '0');
	return isUnresolved ? null : false;
}

function mapMissingAttachmentToResponse(attachment: MessageAttachment) {
	return {
		id: attachment.attachment_id.toString(),
		filename: String(attachment.filename),
		nsfw: attachment.nsfw ?? null,
		content_type: attachment.content_type ?? null,
		width: attachment.width ?? null,
		height: attachment.height ?? null,
		size: attachment.size != null ? assertSafeByteSize(attachment.size, 'admin report attachment size') : null,
	};
}

function toReportNoteResponse(note: IARReportNoteRow): ReportNoteResponse {
	return {
		note_id: note.note_id.toString(),
		author_id: note.author_id.toString(),
		body: note.body,
		created_at: note.created_at.toISOString(),
	};
}

function mapReportReasonFields(report: IARSubmission) {
	const reason = report.reason ? findReportReason(report.reason) : null;
	const flow =
		report.flowSteps && report.flowRevision && report.flowSurface
			? describeReportFlowAnswers({
					revisionHash: report.flowRevision,
					surface: report.flowSurface,
					locale: report.flowLocale,
					steps: report.flowSteps,
				})
			: null;
	return {
		reason: report.reason,
		reason_label: reason?.label ?? report.reason,
		reason_highest_priority: reason?.highestPriority ?? null,
		flow,
		reporter_good_faith_confirmed: report.reporterGoodFaithConfirmed,
	};
}

export class AdminReportService {
	constructor(private readonly deps: AdminReportServiceDeps) {}

	listReportReasons(): AdminReportReasonsResponse {
		return {
			reasons: listReportReasons().map((reason) => ({
				key: reason.key,
				label: reason.label,
				highest_priority: reason.highestPriority,
				legacy_category_message: reason.legacyCategories.message,
				legacy_category_user: reason.legacyCategories.user,
				legacy_category_guild: reason.legacyCategories.guild,
			})),
		};
	}

	async getReport(reportId: ReportID, acls: ReadonlySet<string>) {
		const {reportService} = this.deps;
		const report = await reportService.getReport(reportId);
		const requestCache = createRequestCache();
		const reportLookupCache = createReportLookupCache();
		const [response, notes, claims] = await Promise.all([
			this.mapReportToResponse(report, true, requestCache, acls, reportLookupCache),
			this.deps.reportRepository.listNotes(reportId),
			readReportReviewClaims(this.deps.apiContext.services.kv, [reportId.toString()]),
		]);
		return {...response, notes: notes.map(toReportNoteResponse), review_claim: claims.get(reportId.toString()) ?? null};
	}

	async claimReview(reportId: ReportID, adminUserId: UserID) {
		const report = await this.deps.reportService.getReport(reportId);
		if (report.status !== ReportStatus.PENDING) {
			throw new ReportAlreadyResolvedError();
		}
		const admin = await this.deps.apiContext.services.users.findUniqueAssert(adminUserId);
		return claimReportReview(this.deps.apiContext.services.kv, reportId.toString(), {
			id: adminUserId.toString(),
			tag: formatUserTag(admin),
		});
	}

	async releaseReview(reportId: ReportID, adminUserId: UserID) {
		await releaseReportReview(this.deps.apiContext.services.kv, reportId.toString(), adminUserId.toString());
	}

	async listNotes(reportId: ReportID): Promise<ReportNoteListResponse> {
		await this.deps.reportService.getReport(reportId);
		const notes = await this.deps.reportRepository.listNotes(reportId);
		return {notes: notes.map(toReportNoteResponse)};
	}

	async addNote(reportId: ReportID, body: string, authorId: UserID): Promise<ReportNoteResponse> {
		await this.deps.reportService.getReport(reportId);
		const note: IARReportNoteRow = {
			report_id: reportId,
			note_id: await this.deps.apiContext.services.snowflake.generate(),
			author_id: authorId,
			body,
			created_at: new Date(),
		};
		await this.deps.reportRepository.addNote(note);
		return toReportNoteResponse(note);
	}

	async resolveReport(
		reportId: ReportID,
		{
			adminUserId,
			acls,
			publicComment,
			auditLogReason,
			notifyReporter,
			resolution,
			outcome,
			duplicateOf,
		}: StaffReportResolution,
	) {
		const {reportService, auditService, reporterResolutionNotifier} = this.deps;
		const reporterOutcome =
			staffOutcome(resolution, outcome, duplicateOf) ?? (await this.duplicatedOutcome(reportId, duplicateOf));
		await this.refuseUnbackedSupportOffered([reportId], reporterOutcome, {acls, duplicateOf});
		const sentComment = notifyReporter ? publicComment : null;
		const internalComment = notifyReporter ? null : publicComment;
		const resolvedReport = await reportService.resolveReport(reportId, adminUserId, sentComment, auditLogReason, {
			outcome: resolution,
			resolvedBy: 'staff',
			reporterOutcome,
		});
		await clearReportReview(this.deps.apiContext.services.kv, reportId.toString());
		const notice = reporterOutcome
			? await reporterResolutionNotifier.notifyReporterOfResolution(resolvedReport, sentComment, reporterOutcome)
			: null;
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'report',
			targetId: BigInt(reportId),
			action: 'resolve_report',
			auditLogReason,
			metadata: new Map([
				['report_id', reportId.toString()],
				['report_type', resolvedReport.reportType.toString()],
				['notify_reporter', notifyReporter ? 'true' : 'false'],
				...(internalComment ? [['internal_comment', internalComment] as [string, string]] : []),
				...(notice
					? describeReporterNotice(notice)
					: [['reporter_notice_skipped', 'duplicate_outcome_unknown'] as [string, string]]),
				['resolution', resolution],
				...(duplicateOf ? [['duplicate_of', duplicateOf.toString()] as [string, string]] : []),
				...(reporterOutcome ? [['outcome', reporterOutcome] as [string, string]] : []),
			]),
		});
		return {
			report_id: resolvedReport.reportId.toString(),
			status: resolvedReport.status,
			resolved_at: resolvedReport.resolvedAt?.toISOString() ?? null,
			public_comment: resolvedReport.publicComment,
		};
	}

	private async refuseUnbackedSupportOffered(
		reportIds: Array<ReportID>,
		outcome: ReportItemOutcome | null,
		{acls, duplicateOf}: Pick<StaffReportResolution, 'acls' | 'duplicateOf'>,
	) {
		if (outcome !== 'support_offered') return;
		const original = duplicateOf === undefined ? null : await this.deps.reportService.getReport(duplicateOf);
		if (original === null) requireGrantedAdminACLs(acls, [AdminACLs.SUPPORT_RESOURCES_SEND]);
		const reports = (
			await Promise.all([...new Set(reportIds)].map((reportId) => this.deps.reportRepository.getReport(reportId)))
		).filter((report): report is IARSubmission => report !== null);
		if (reports.some((report) => !supportOfferedFits(report))) refuse('outcome');
		for (const report of reports) {
			const sent = original
				? original.reportedUserId !== null && original.reportedUserId === report.reportedUserId
				: await this.supportSentTo(report.reportedUserId);
			if (!sent) {
				throw InputValidationError.fromCode('outcome', ValidationErrorCodes.SUPPORT_RESOURCES_NOT_SENT);
			}
		}
	}

	private async supportSentTo(userId: UserID | null): Promise<boolean> {
		if (userId === null) return false;
		return (await this.deps.apiContext.services.cache.get<string>(supportResourcesSentKey(userId))) !== null;
	}

	private async duplicatedOutcome(
		reportId: ReportID,
		duplicateOf: ReportID | undefined,
	): Promise<ReportItemOutcome | null> {
		if (duplicateOf === undefined) return null;
		if (duplicateOf === reportId) refuse('duplicate_of');
		const original = await this.deps.reportService.getReport(duplicateOf);
		return original.reporterOutcome;
	}

	async searchReports(data: SearchReportsRequest, acls: ReadonlySet<string>) {
		const reportSearchService = getReportSearchService();
		if (!reportSearchService) {
			throw new FeatureTemporarilyDisabledError();
		}
		const filters: ReportSearchFilters = {
			...toReportSearchFilters(data),
			sortBy: data.sort_by,
			sortOrder: data.sort_order,
		};
		const {hits, total} = await reportSearchService.searchReports(data.query || '', filters, {
			limit: data.limit,
			offset: data.offset,
		});
		const requestCache = createRequestCache();
		const reportLookupCache = createReportLookupCache();
		const reportIds = hits.map((hit) => createReportID(BigInt(hit.id)));
		const loaded = await this.loadReportsInSearchOrder(reportIds);
		const orderedReports = loaded.filter((report): report is IARSubmission => report !== null);
		const orphanedReportIds = reportIds.filter((_, index) => loaded[index] === null).map((id) => id.toString());
		if (orphanedReportIds.length > 0) {
			Logger.warn(
				{orphanedReportIds},
				'Report search index lists reports that are no longer stored, run refresh_search_index reports',
			);
		}
		const [reports, claims] = await Promise.all([
			Promise.all(
				orderedReports.map((report) => this.mapReportToResponse(report, false, requestCache, acls, reportLookupCache)),
			),
			readReportReviewClaims(
				this.deps.apiContext.services.kv,
				orderedReports.map((report) => report.reportId.toString()),
			),
		]);
		return {
			reports: reports.map((report) => ({...report, review_claim: claims.get(report.report_id) ?? null})),
			total,
			offset: data.offset,
			limit: data.limit,
		};
	}

	async listReportGroups(
		data: ReportGroupFilterRequest,
		page: {limit: number; offset: number; sortOrder: 'asc' | 'desc'},
		acls: ReadonlySet<string>,
	) {
		const reportSearchService = getReportSearchService();
		if (!reportSearchService) {
			throw new FeatureTemporarilyDisabledError();
		}
		const filters = toReportSearchFilters(data);
		const [{groups, total}, ungrouped] = await Promise.all([
			reportSearchService.searchReportGroups(data.query || '', filters, page),
			reportSearchService.searchReports(data.query || '', {...filters, missingTargetKey: true}, {limit: 1}),
		]);
		const requestCache = createRequestCache();
		const reportLookupCache = createReportLookupCache();
		const samples = await this.loadReportsInSearchOrder(
			groups.map((group) => createReportID(BigInt(group.sampleReportId))),
		);
		const responses = await Promise.all(
			groups.map(async (group, index) => {
				const sample = samples[index];
				const [targetType, targetId] = splitTargetKey(group.targetKey);
				return {
					target_key: group.targetKey,
					target_type: targetType,
					target_id: targetId,
					report_count: group.reportCount,
					reporter_count: group.reporterCount,
					oldest_reported_at: new Date(group.oldestReportedAt * 1000).toISOString(),
					newest_reported_at: new Date(group.newestReportedAt * 1000).toISOString(),
					categories: sortedCounts(group.categories),
					reasons: sortedCounts(group.reasons).map((entry) => {
						const reason = findReportReason(entry.value);
						return {
							...entry,
							label: reason?.label ?? entry.value,
							highest_priority: reason?.highestPriority ?? false,
						};
					}),
					messages: sortedCounts(group.messages),
					message_count: group.messageCount,
					sample_report: sample
						? await this.mapReportToResponse(sample, false, requestCache, acls, reportLookupCache)
						: null,
				};
			}),
		);
		return {groups: responses, total, ungrouped_count: ungrouped.total, offset: page.offset, limit: page.limit};
	}

	async resolveReports(reportIds: Array<ReportID>, resolution: StaffReportResolution): Promise<ResolveReportsResponse> {
		let outcome = staffOutcome(resolution.resolution, resolution.outcome, resolution.duplicateOf);
		if (resolution.duplicateOf !== undefined) {
			if (reportIds.includes(resolution.duplicateOf)) refuse('duplicate_of');
			outcome = (await this.deps.reportService.getReport(resolution.duplicateOf)).reporterOutcome;
		}
		await this.refuseUnbackedSupportOffered(reportIds, outcome, resolution);
		const results: ResolveReportsResponse['results'] = [];
		for (const reportId of new Set(reportIds)) {
			results.push({report_id: reportId.toString(), result: await this.resolveOneOf(reportId, resolution)});
		}
		return {results};
	}

	private async resolveOneOf(
		reportId: ReportID,
		resolution: StaffReportResolution,
	): Promise<ResolveReportsResponse['results'][number]['result']> {
		try {
			await this.resolveReport(reportId, resolution);
			return 'resolved';
		} catch (error) {
			if (error instanceof ReportAlreadyResolvedError) return 'already_resolved';
			if (error instanceof UnknownReportError) return 'not_found';
			Logger.warn({reportId: reportId.toString(), error}, 'Failed to resolve a report in a batch');
			return 'failed';
		}
	}

	private loadReportsInSearchOrder(reportIds: Array<ReportID>): Promise<Array<IARSubmission | null>> {
		return Promise.all(
			reportIds.map(async (reportId) => {
				try {
					return await this.deps.reportService.getReport(reportId);
				} catch (error) {
					if (error instanceof UnknownReportError) {
						return null;
					}
					throw error;
				}
			}),
		);
	}

	private async mapReportToResponse(
		report: IARSubmission,
		includeContext: boolean,
		requestCache: RequestCache,
		acls: ReadonlySet<string>,
		reportLookupCache: ReportLookupCache,
	) {
		const reporterInfo = await this.buildUserTag(report.reporterId, requestCache);
		const reportedUserInfo = await this.buildUserTag(report.reportedUserId, requestCache);
		const canViewReporterPii = acls.has(AdminACLs.REPORT_VIEW_REPORTER_PII) || acls.has(AdminACLs.WILDCARD);
		let reportedGuildNsfwLevel: number | null;
		if (report.reportedGuildNsfw !== null) {
			reportedGuildNsfwLevel = report.reportedGuildNsfw ? 3 : 0;
		} else {
			const channel = await this.getChannelContext(report.reportedChannelId, reportLookupCache);
			const guild = await this.getGuild(
				report.reportedGuildId ?? report.guildContextId ?? channel?.guildId ?? null,
				reportLookupCache,
			);
			reportedGuildNsfwLevel = guild?.nsfwLevel ?? null;
		}
		const reportedChannelNsfw =
			report.reportedChannelEffectiveNsfw !== null
				? report.reportedChannelEffectiveNsfw
				: ((await this.getChannelContext(report.reportedChannelId, reportLookupCache))?.nsfw ?? null);
		const baseResponse = {
			report_id: report.reportId.toString(),
			reporter_id: report.reporterId?.toString() ?? null,
			reporter_tag: reporterInfo?.tag ?? null,
			reporter_username: reporterInfo?.username ?? null,
			reporter_global_name: reporterInfo?.global_name ?? null,
			reporter_discriminator: reporterInfo?.discriminator ?? null,
			reporter_email: canViewReporterPii ? await this.getReporterEmail(report, reportLookupCache) : null,
			reporter_full_legal_name: canViewReporterPii ? report.reporterFullLegalName : null,
			reporter_country_of_residence: canViewReporterPii ? report.reporterCountryOfResidence : null,
			reported_at: report.reportedAt.toISOString(),
			status: report.status,
			report_type: report.reportType,
			category: report.category,
			...mapReportReasonFields(report),
			additional_info: report.additionalInfo,
			reported_user_id: report.reportedUserId?.toString() ?? null,
			reported_user_tag: reportedUserInfo?.tag ?? null,
			reported_user_username: reportedUserInfo?.username ?? null,
			reported_user_global_name: reportedUserInfo?.global_name ?? null,
			reported_user_discriminator: reportedUserInfo?.discriminator ?? null,
			reported_user_avatar_hash: report.reportedUserAvatarHash,
			reported_user_bot: reportedUserInfo?.bot ?? null,
			reported_webhook_id: report.reportedWebhookId?.toString() ?? null,
			reported_webhook_name: report.reportedWebhookName,
			reported_webhook_avatar_hash: report.reportedWebhookAvatarHash,
			reported_webhook_default_name: report.reportedWebhookDefaultName,
			reported_webhook_default_avatar_hash: report.reportedWebhookDefaultAvatarHash,
			reported_webhook_type: report.reportedWebhookType,
			reported_webhook_application_id: report.reportedWebhookApplicationId?.toString() ?? null,
			reported_webhook_channel_id: report.reportedWebhookChannelId?.toString() ?? null,
			reported_webhook_guild_id: report.reportedWebhookGuildId?.toString() ?? null,
			reported_webhook_created_at: report.reportedWebhookCreatedAt?.toISOString() ?? null,
			...mapWebhookCreatorFields(report),
			reported_guild_id: report.reportedGuildId?.toString() ?? null,
			reported_guild_name: report.reportedGuildName,
			reported_guild_icon_hash: report.reportedGuildIconHash,
			reported_message_id: report.reportedMessageId?.toString() ?? null,
			reported_channel_id: report.reportedChannelId?.toString() ?? null,
			reported_channel_name: report.reportedChannelName,
			reported_channel_nsfw: reportedChannelNsfw,
			reported_guild_invite_code: report.reportedGuildInviteCode,
			reported_guild_nsfw_level: reportedGuildNsfwLevel,
			reported_guild_nsfw: report.reportedGuildNsfw,
			reported_guild_content_warning_level: report.reportedGuildContentWarningLevel,
			reported_guild_content_warning_text: report.reportedGuildContentWarningText,
			reported_channel_nsfw_override: report.reportedChannelNsfwOverride,
			reported_channel_content_warning_level: report.reportedChannelContentWarningLevel,
			reported_channel_content_warning_text: report.reportedChannelContentWarningText,
			reported_channel_effective_nsfw: report.reportedChannelEffectiveNsfw,
			reported_channel_effective_content_warning_level: report.reportedChannelEffectiveContentWarningLevel,
			reported_channel_effective_content_warning_text: report.reportedChannelEffectiveContentWarningText,
			resolved_at: report.resolvedAt?.toISOString() ?? null,
			resolved_by_admin_id: report.resolvedByAdminId?.toString() ?? null,
			public_comment: report.publicComment,
			reporter_outcome: report.reporterOutcome,
		};
		if (!includeContext) {
			return baseResponse;
		}
		const authors = await this.getContextAuthors(report, requestCache);
		const messageContext = (
			await Promise.all(
				(report.messageContext ?? []).map((message) =>
					this.mapReportMessageContextToResponse(
						message,
						report.reportedChannelId ?? null,
						report.reportedGuildId ?? report.guildContextId ?? null,
						reportLookupCache,
						authors,
					),
				),
			)
		).filter((message) => message !== null);
		const messageResponses = await this.getLiveMessageResponsesForContext(report);
		const mutualDmChannelId = await this.getMutualDmChannelId(report);
		return {
			...baseResponse,
			mutual_dm_channel_id: mutualDmChannelId,
			message_context: messageContext,
			message_responses: messageResponses,
			reported_profile_snapshot: await this.mapProfileSnapshotToResponse(report),
			legal_hold_until: report.legalHoldUntil?.toISOString() ?? null,
			legal_hold_reason: report.legalHoldReason,
		};
	}

	private getReporterEmail(report: IARSubmission, reportLookupCache: ReportLookupCache): Promise<string | null> {
		const reporterId = report.reporterId;
		if (!reporterId) {
			return Promise.resolve(report.reporterEmail);
		}
		const key = reporterId.toString();
		const cached = reportLookupCache.reporterEmailByReporterId.get(key);
		if (cached) {
			return cached;
		}
		const email = this.deps.apiContext.services.users.findUnique(reporterId).then((user) => user?.email ?? null);
		reportLookupCache.reporterEmailByReporterId.set(key, email);
		return email;
	}

	private async getContextAuthors(
		report: IARSubmission,
		requestCache: RequestCache,
	): Promise<Map<string, UserPartialResponse>> {
		const authorIds = [
			...new Set(
				(report.messageContext ?? []).flatMap((message) => [
					...(message.authorId ? [message.authorId.toString()] : []),
					...reportContextMentionIds(message),
				]),
			),
		].map((id) => createUserID(BigInt(id)));
		if (authorIds.length === 0) {
			return new Map();
		}
		try {
			const partials = await this.deps.userCacheService.getUserPartialResponses(authorIds, requestCache);
			return new Map([...partials].map(([userId, partial]) => [userId.toString(), partial]));
		} catch (error) {
			Logger.warn({reportId: report.reportId.toString(), error}, 'Failed to resolve context authors for report');
			return new Map();
		}
	}

	private async mapProfileSnapshotToResponse(report: IARSubmission) {
		const snapshot = report.reportedProfileSnapshot;
		if (!snapshot) {
			return null;
		}
		const asset = (value: ReportProfileAssetSnapshot | null) => this.mapProfileSnapshotAsset(report.reportId, value);
		const {user, member, guild} = snapshot;
		const capturedAt = snapshot.captured_at;
		let userResponse: NonNullable<z.infer<typeof ReportAdminResponseSchema>['reported_profile_snapshot']>['user'] =
			null;
		if (user) {
			userResponse = {
				id: user.id,
				username: user.username,
				discriminator: user.discriminator === null ? null : user.discriminator.toString().padStart(4, '0'),
				global_name: user.global_name,
				bio: user.bio,
				pronouns: user.pronouns,
				custom_status: user.custom_status,
				avatar: await asset(user.avatar),
				banner: await asset(user.banner),
			};
		}
		return {
			captured_at: capturedAt,
			user: userResponse,
			member: member
				? {
						guild_id: member.guild_id,
						nick: member.nick,
						bio: member.bio,
						pronouns: member.pronouns,
						joined_at: member.joined_at,
						avatar: await asset(member.avatar),
						banner: await asset(member.banner),
					}
				: null,
			guild: guild
				? {
						id: guild.id,
						name: guild.name,
						vanity_url_code: guild.vanity_url_code,
						icon: await asset(guild.icon),
						banner: await asset(guild.banner),
						splash: await asset(guild.splash),
					}
				: null,
		};
	}

	private async mapProfileSnapshotAsset(
		reportId: ReportID,
		asset: ReportProfileAssetSnapshot | null,
	): Promise<{hash: string; url: string | null} | null> {
		if (!asset) {
			return null;
		}
		if (!asset.key) {
			return {hash: asset.hash, url: null};
		}
		try {
			const url = await buildAdminDownloadUrl(this.deps.storageService, {
				bucket: 'reports',
				key: asset.key,
				filename: asset.key.split('/').at(-1) ?? asset.hash,
				expiresInSeconds: seconds('5 minutes'),
			});
			return {hash: asset.hash, url};
		} catch (error) {
			Logger.error(
				{error, reportId: reportId.toString(), key: asset.key},
				'Failed to generate presigned URL for report profile asset',
			);
			return {hash: asset.hash, url: null};
		}
	}

	private async getLiveMessageResponsesForContext(report: IARSubmission): Promise<Array<MessageResponse>> {
		const contexts = report.messageContext ?? [];
		if (contexts.length === 0) return [];
		const responses = await Promise.all(
			contexts.map(async (message) => {
				const channelId = message.channelId ?? report.reportedChannelId;
				if (!channelId) return null;
				try {
					const access = await adminMessageResponseAccess(this.deps.channelRepository, channelId);
					return await createMessageResponseDataService().getMessage({
						userId: createUserID(0n),
						channelId,
						messageId: message.messageId,
						access,
					});
				} catch (error) {
					Logger.warn(
						{
							error,
							reportId: report.reportId.toString(),
							channelId: channelId.toString(),
							messageId: message.messageId.toString(),
						},
						'Failed to resolve live admin report message response',
					);
					return null;
				}
			}),
		);
		return responses.filter((message): message is MessageResponse => message !== null);
	}

	private async getMutualDmChannelId(report: IARSubmission): Promise<string | null> {
		if (report.reportType !== 1 || !report.reporterId || !report.reportedUserId) {
			return null;
		}
		const {users: userRepository} = this.deps.apiContext.services;
		const mutualDmChannel = await userRepository.findExistingDmState(report.reporterId, report.reportedUserId);
		return mutualDmChannel ? mutualDmChannel.id.toString() : null;
	}

	private async mapReportMessageContextToResponse(
		message: IARMessageContext,
		fallbackChannelId: ChannelID | null,
		fallbackGuildId: GuildID | null,
		reportLookupCache: ReportLookupCache,
		authors: Map<string, UserPartialResponse>,
	) {
		const channelId = message.channelId ?? fallbackChannelId;
		if (!channelId) {
			return null;
		}
		const authorId = (message.authorId ?? message.webhookId ?? 0n).toString();
		const channel = await this.getChannelContext(channelId, reportLookupCache);
		const guild = await this.getGuild(fallbackGuildId ?? channel?.guildId ?? null, reportLookupCache);
		const author = authors.get(authorId);
		const attachments =
			message.attachments && message.attachments.length > 0
				? (
						await Promise.all(
							message.attachments.map((attachment) => this.mapReportAttachmentToResponse(attachment, channelId)),
						)
					).filter(
						(
							attachment,
						): attachment is {
							id: string;
							filename: string;
							url: string;
							nsfw: boolean | null;
							content_type: string | null;
							width: number | null;
							height: number | null;
							size: number | null;
						} => attachment !== null,
					)
				: [];
		return {
			id: message.messageId.toString(),
			channel_id: channelId.toString(),
			channel_nsfw: channel?.nsfw ?? null,
			channel_content_warning_level: channel?.contentWarningLevel ?? null,
			channel_content_warning_text: channel?.contentWarningText ?? null,
			guild_id: fallbackGuildId ? fallbackGuildId.toString() : null,
			guild_nsfw_level: guild?.nsfwLevel ?? null,
			guild_nsfw: guild?.nsfw ?? null,
			guild_content_warning_level: guild?.contentWarningLevel ?? null,
			guild_content_warning_text: guild?.contentWarningText ?? null,
			content: message.content ?? '',
			timestamp: message.timestamp.toISOString(),
			attachments,
			author_id: authorId,
			author_username: message.authorUsername,
			author_global_name: author?.global_name ?? null,
			author_discriminator: message.authorDiscriminator.toString().padStart(4, '0'),
			author_avatar: message.authorAvatarHash,
			webhook_id: message.webhookId?.toString() ?? null,
			author_bot: author ? mapUserPartialBotFlag(author) : null,
			missing_attachments: message.missingAttachments
				.filter((attachment) => attachment.attachment_id != null && attachment.filename)
				.map(mapMissingAttachmentToResponse),
			embeds: message.embeds.map(mapReportEmbedText),
			type: message.type,
			flags: message.flags,
			mention_everyone: message.mentionEveryone,
			mentions: reportContextMentionIds(message).map((id) => {
				const user = authors.get(id);
				return {id, username: user?.username ?? null, global_name: user?.global_name ?? null};
			}),
			stickers: message.stickers.map((sticker) => ({id: sticker.sticker_id.toString(), name: sticker.name})),
		};
	}

	private async getChannelContext(
		channelId: ChannelID | null,
		reportLookupCache: ReportLookupCache,
	): Promise<ChannelContext | null> {
		if (!channelId) {
			return null;
		}
		const channelIdString = channelId.toString();
		if (reportLookupCache.channelContextByChannelId.has(channelIdString)) {
			return reportLookupCache.channelContextByChannelId.get(channelIdString) ?? null;
		}
		const channel = await this.deps.channelRepository.channelData.findUnique(channelId);
		const scope = channel
			? await resolveNsfwScopeChannel(channel, (id) => this.deps.channelRepository.channelData.findUnique(id))
			: null;
		const context = channel
			? {
					nsfw: scope?.isNsfw ?? null,
					contentWarningLevel: channel.contentWarningLevel,
					contentWarningText: channel.contentWarningText,
					guildId: channel.guildId ?? null,
				}
			: null;
		reportLookupCache.channelContextByChannelId.set(channelIdString, context);
		return context;
	}

	private async getGuild(guildId: GuildID | null, reportLookupCache: ReportLookupCache): Promise<Guild | null> {
		if (!guildId) {
			return null;
		}
		const guildIdString = guildId.toString();
		if (reportLookupCache.guildByGuildId.has(guildIdString)) {
			return reportLookupCache.guildByGuildId.get(guildIdString) ?? null;
		}
		const guild = await this.deps.guildRepository.findUnique(guildId);
		reportLookupCache.guildByGuildId.set(guildIdString, guild);
		return guild;
	}

	private async mapReportAttachmentToResponse(
		attachment: MessageAttachment,
		channelId: ChannelID | null,
	): Promise<{
		id: string;
		filename: string;
		url: string;
		nsfw: boolean | null;
		content_type: string | null;
		width: number | null;
		height: number | null;
		size: number | null;
	} | null> {
		if (!attachment || attachment.attachment_id == null || !attachment.filename || !channelId) {
			return null;
		}
		const {storageService} = this.deps;
		const attachmentId = attachment.attachment_id;
		const filename = String(attachment.filename);
		const key = makeAttachmentCdnKey(channelId, attachmentId, filename);
		try {
			const url = await buildAdminDownloadUrl(storageService, {
				bucket: 'reports',
				key,
				filename,
				expiresInSeconds: seconds('5 minutes'),
			});
			return {
				id: attachment.attachment_id.toString(),
				filename,
				url,
				nsfw: attachment.nsfw ?? null,
				content_type: attachment.content_type ?? null,
				width: attachment.width ?? null,
				height: attachment.height ?? null,
				size: attachment.size != null ? assertSafeByteSize(attachment.size, 'admin report attachment size') : null,
			};
		} catch (error) {
			Logger.error(
				{error, attachmentId, filename, channelId},
				'Failed to generate presigned URL for report attachment',
			);
		}
		return null;
	}

	private async buildUserTag(userId: UserID | null, requestCache: RequestCache): Promise<UserTagInfo | null> {
		if (!userId) {
			return null;
		}
		try {
			const cached = await this.deps.userCacheService.getUserPartialResponse(userId, requestCache);
			const stored = isHiddenPartial(cached) ? await this.deps.apiContext.services.users.findUnique(userId) : null;
			const user = stored
				? {
						...cached,
						username: stored.username,
						global_name: stored.globalName,
						discriminator: stored.discriminator.toString(),
						bot: stored.isBot,
					}
				: cached;
			const discriminator = user.discriminator?.padStart(4, '0') ?? '0000';
			return {
				tag: formatUserTag({
					username: user.username,
					discriminator: Number.parseInt(discriminator, 10),
					isBot: user.bot ?? false,
				}),
				username: user.username,
				global_name: user.global_name ?? null,
				discriminator,
				bot: mapUserPartialBotFlag(user),
			};
		} catch (error) {
			Logger.warn({userId: userId.toString(), error}, 'Failed to resolve user tag for report');
			return null;
		}
	}
}

type ReportGroupFilterRequest = Omit<SearchReportsRequest, 'limit' | 'offset' | 'sort_by' | 'sort_order'>;

function toReportSearchFilters(data: ReportGroupFilterRequest): ReportSearchFilters {
	return {
		reporterId: data.reporter_id?.toString(),
		status: data.status,
		reportType: data.report_type,
		category: data.category,
		reason: data.reason,
		reportedUserId: data.reported_user_id?.toString(),
		reportedWebhookId: data.reported_webhook_id?.toString(),
		reportedGuildId: data.reported_guild_id?.toString(),
		reportedChannelId: data.reported_channel_id?.toString(),
		guildContextId: data.guild_context_id?.toString(),
		resolvedByAdminId: data.resolved_by_admin_id?.toString(),
		targetKey: data.target_key,
	};
}

const REPORT_TARGET_TYPES = ['user', 'webhook', 'guild', 'message', 'report'] as const;

function splitTargetKey(targetKey: string): [(typeof REPORT_TARGET_TYPES)[number], string] {
	const [type, id] = targetKey.split(':');
	const targetType = REPORT_TARGET_TYPES.find((candidate) => candidate === type);
	if (!targetType || !id) throw new Error(`Report search index holds an unknown target key: ${targetKey}`);
	return [targetType, id];
}

function sortedCounts(counts: Record<string, number>): Array<{value: string; count: number}> {
	return Object.entries(counts)
		.map(([value, count]) => ({value, count}))
		.sort((left, right) => right.count - left.count || left.value.localeCompare(right.value));
}

function mapWebhookCreatorFields(report: IARSubmission) {
	const creatorDiscriminator = report.reportedWebhookCreatorDiscriminator;
	const discriminator = creatorDiscriminator === null ? null : creatorDiscriminator.toString().padStart(4, '0');
	const username = report.reportedWebhookCreatorUsername;
	const creatorId = report.reportedWebhookCreatorId;
	return {
		reported_webhook_creator_id: creatorId?.toString() ?? null,
		reported_webhook_creator_tag:
			username !== null && creatorDiscriminator !== null
				? formatUserTag({
						username,
						discriminator: creatorDiscriminator,
						isBot: creatorId !== null && creatorId.toString() === report.reportedWebhookApplicationId?.toString(),
					})
				: null,
		reported_webhook_creator_username: username,
		reported_webhook_creator_global_name: report.reportedWebhookCreatorGlobalName,
		reported_webhook_creator_discriminator: discriminator,
		reported_webhook_creator_avatar_hash: report.reportedWebhookCreatorAvatarHash,
	};
}

interface UserTagInfo {
	tag: string;
	username: string;
	global_name: string | null;
	discriminator: string;
	bot: boolean | null;
}

function reportContextMentionIds(message: IARMessageContext): Array<string> {
	if (message.type !== MessageTypes.RECIPIENT_ADD && message.type !== MessageTypes.RECIPIENT_REMOVE) {
		return [];
	}
	return message.mentionUsers.map((id) => id.toString());
}

function mapReportEmbedText(embed: MessageEmbed) {
	return {
		title: embed.title,
		url: embed.url,
		description: embed.description,
		author: embed.author ? {name: embed.author.name} : null,
		footer: embed.footer ? {text: embed.footer.text} : null,
		fields: (embed.fields ?? []).map((field) => ({name: field.name, value: field.value, inline: field.inline})),
	};
}

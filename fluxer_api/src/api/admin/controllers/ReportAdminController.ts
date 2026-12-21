// SPDX-License-Identifier: AGPL-3.0-or-later

import {AdminAuditReadActions} from '@app/api/admin/AdminAuditActions';
import {recordAdminRead, recordAdminWrite} from '@app/api/admin/AdminAuditRecorder';
import {createReportID} from '@app/api/BrandedTypes';
import {requireAdminACL} from '@app/api/middleware/AdminMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {getReportRepository} from '@app/api/middleware/ServiceSingletons';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import {deleteReportNow} from '@app/api/report/ReportDeletion';
import {getReportSearchService} from '@app/api/SearchFactory';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {
	ReportLegalHoldRequest,
	ReportLegalHoldResponse,
} from '@fluxer/schema/src/domains/admin/AdminReportLegalHoldSchemas';
import {
	ReportNoteListResponse,
	ReportNoteRequest,
	ReportNoteResponse,
} from '@fluxer/schema/src/domains/admin/AdminReportNoteSchemas';
import {
	AdminReportGroupListResponse,
	AdminReportListResponse,
	AdminReportReasonsResponse,
	ListReportGroupsQuery,
	ListReportsQuery,
	ReportAdminResponseSchema,
	ReportReviewClaimResponse,
	ResolveReportResponse,
	ResolveReportsRequest,
	ResolveReportsResponse,
	type SearchReportsRequest,
	UpdateReportRequest,
} from '@fluxer/schema/src/domains/admin/AdminSchemas';
import {ReportIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';

const REPORT_STATUS_BY_FILTER = {
	pending: 0,
	resolved: 1,
} as const;

const REPORT_TYPE_BY_FILTER = {
	message: 0,
	user: 1,
	guild: 2,
} as const;

const REPORT_SORT_FIELD_BY_QUERY = {
	created_at: 'createdAt',
	reported_at: 'reportedAt',
	resolved_at: 'resolvedAt',
} as const;

function toReportFilterRequest(query: ListReportGroupsQuery) {
	return {
		query: query.q,
		reporter_id: query.reporter_id,
		status: query.status === undefined ? undefined : REPORT_STATUS_BY_FILTER[query.status],
		report_type: query.report_type === undefined ? undefined : REPORT_TYPE_BY_FILTER[query.report_type],
		category: query.category,
		reason: query.reason,
		reported_user_id: query.reported_user_id,
		reported_webhook_id: query.reported_webhook_id,
		reported_guild_id: query.reported_guild_id,
		reported_channel_id: query.reported_channel_id,
		guild_context_id: query.guild_context_id,
		resolved_by_admin_id: query.resolved_by_admin_id,
		target_key: query.target_key,
	};
}

function toSearchReportsRequest(query: ListReportsQuery): SearchReportsRequest {
	return {
		...toReportFilterRequest(query),
		limit: query.limit,
		offset: query.offset,
		sort_by: REPORT_SORT_FIELD_BY_QUERY[query.sort_by],
		sort_order: query.sort_order,
	};
}

function reportFilterMetadata(query: ListReportGroupsQuery) {
	return {
		has_query: query.q === undefined ? undefined : true,
		status: query.status,
		report_type: query.report_type,
		category: query.category,
		reason: query.reason,
		reporter_user_id: query.reporter_id,
		reported_user_id: query.reported_user_id,
		reported_webhook_id: query.reported_webhook_id,
		reported_guild_id: query.reported_guild_id,
		reported_channel_id: query.reported_channel_id,
		context_guild_id: query.guild_context_id,
		resolved_by_admin_user_id: query.resolved_by_admin_id,
		target_key: query.target_key,
		sort_order: query.sort_order,
		limit: query.limit,
		offset: query.offset,
	};
}

export function ReportAdminController(app: HonoApp) {
	app.get(
		'/admin/reports',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_VIEW),
		Validator('query', ListReportsQuery),
		OpenAPI({
			operationId: 'list_admin_reports',
			summary: 'List reports',
			description: 'Lists reports with search and filters. Requires the REPORT_VIEW permission.',
			responseSchema: AdminReportListResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserAcls = ctx.get('adminUserAcls');
			const query = ctx.req.valid('query');
			const response = await adminService.reportServiceAggregate.searchReports(
				toSearchReportsRequest(query),
				adminUserAcls,
			);
			await recordAdminRead(ctx, {
				targetType: 'report',
				targetId: 0n,
				action: AdminAuditReadActions.SEARCH_REPORTS,
				metadata: {
					...reportFilterMetadata(query),
					sort_by: query.sort_by,
					result_count: response.reports.length,
					total: response.total,
				},
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/admin/report-groups',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_VIEW),
		Validator('query', ListReportGroupsQuery),
		OpenAPI({
			operationId: 'list_admin_report_groups',
			summary: 'List reports grouped by target',
			description: 'Lists reports grouped by reported target. Requires the REPORT_VIEW permission.',
			responseSchema: AdminReportGroupListResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			const response = await ctx
				.get('adminService')
				.reportServiceAggregate.listReportGroups(
					toReportFilterRequest(query),
					{limit: query.limit, offset: query.offset, sortOrder: query.sort_order},
					ctx.get('adminUserAcls'),
				);
			await recordAdminRead(ctx, {
				targetType: 'report',
				targetId: 0n,
				action: AdminAuditReadActions.LIST_REPORT_GROUPS,
				metadata: {
					...reportFilterMetadata(query),
					result_count: response.groups.length,
					total: response.total,
				},
			});
			return ctx.json(response);
		},
	);
	app.post(
		'/admin/reports/resolve',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_RESOLVE),
		Validator('json', ResolveReportsRequest),
		OpenAPI({
			operationId: 'resolve_admin_reports',
			summary: 'Resolve several reports',
			description:
				'Resolves several reports with the same outcome. Requires the REPORT_RESOLVE permission, and SUPPORT_RESOURCES_SEND for the outcome support offered.',
			responseSchema: ResolveReportsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {report_ids, public_comment, notify_reporter, resolution, outcome, duplicate_of} = ctx.req.valid('json');
			return ctx.json(
				await ctx.get('adminService').reportServiceAggregate.resolveReports(report_ids.map(createReportID), {
					adminUserId: ctx.get('adminUserId'),
					acls: ctx.get('adminUserAcls'),
					publicComment: public_comment || null,
					auditLogReason: ctx.get('auditLogReason'),
					notifyReporter: notify_reporter,
					resolution,
					outcome,
					duplicateOf: duplicate_of === undefined ? undefined : createReportID(duplicate_of),
				}),
			);
		},
	);
	app.get(
		'/admin/report-reasons',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_VIEW),
		OpenAPI({
			operationId: 'list_admin_report_reasons',
			summary: 'List report reasons',
			description: 'Lists every report reason with its label. Requires the REPORT_VIEW permission.',
			responseSchema: AdminReportReasonsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const response = adminService.reportServiceAggregate.listReportReasons();
			await recordAdminRead(ctx, {
				targetType: 'report',
				targetId: 0n,
				action: AdminAuditReadActions.LIST_REPORT_REASONS,
				metadata: {result_count: response.reasons.length},
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/admin/reports/:report_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_VIEW),
		Validator('param', ReportIdParam),
		OpenAPI({
			operationId: 'get_admin_report',
			summary: 'Get report',
			description: 'Returns a report with its context and notes. Requires the REPORT_VIEW permission.',
			responseSchema: ReportAdminResponseSchema,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserAcls = ctx.get('adminUserAcls');
			const {report_id} = ctx.req.valid('param');
			const report = await adminService.reportServiceAggregate.getReport(createReportID(report_id), adminUserAcls);
			await recordAdminRead(ctx, {
				targetType: 'report',
				targetId: report_id,
				action: AdminAuditReadActions.GET_REPORT,
				metadata: {
					report_type: report.report_type,
					status: report.status,
				},
			});
			return ctx.json(report);
		},
	);
	app.patch(
		'/admin/reports/:report_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_RESOLVE),
		Validator('param', ReportIdParam),
		Validator('json', UpdateReportRequest),
		OpenAPI({
			operationId: 'update_admin_report',
			summary: 'Update report',
			description:
				'Resolves a report and notifies the reporter. Requires the REPORT_RESOLVE permission, and SUPPORT_RESOURCES_SEND for the outcome support offered.',
			responseSchema: ResolveReportResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {report_id} = ctx.req.valid('param');
			const {public_comment, notify_reporter, resolution, outcome, duplicate_of} = ctx.req.valid('json');
			return ctx.json(
				await adminService.reportServiceAggregate.resolveReport(createReportID(report_id), {
					adminUserId,
					acls: ctx.get('adminUserAcls'),
					publicComment: public_comment || null,
					auditLogReason,
					notifyReporter: notify_reporter,
					resolution,
					outcome,
					duplicateOf: duplicate_of === undefined ? undefined : createReportID(duplicate_of),
				}),
			);
		},
	);
	app.get(
		'/admin/reports/:report_id/notes',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_VIEW),
		Validator('param', ReportIdParam),
		OpenAPI({
			operationId: 'list_admin_report_notes',
			summary: 'List report notes',
			description: 'Lists the internal notes on a report. Requires the REPORT_VIEW permission.',
			responseSchema: ReportNoteListResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {report_id} = ctx.req.valid('param');
			const result = await ctx.get('adminService').reportServiceAggregate.listNotes(createReportID(report_id));
			await recordAdminRead(ctx, {
				targetType: 'report',
				targetId: report_id,
				action: AdminAuditReadActions.LIST_REPORT_NOTES,
				metadata: {result_count: result.notes.length},
			});
			return ctx.json(result);
		},
	);
	app.post(
		'/admin/reports/:report_id/notes',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.REPORT_RESOLVE),
		Validator('param', ReportIdParam),
		Validator('json', ReportNoteRequest),
		OpenAPI({
			operationId: 'annotate_admin_report',
			summary: 'Add a note to a report',
			description: 'Adds an internal note to a report. Requires the REPORT_RESOLVE permission.',
			responseSchema: ReportNoteResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {report_id} = ctx.req.valid('param');
			const reportId = createReportID(report_id);
			const note = await ctx
				.get('adminService')
				.reportServiceAggregate.addNote(reportId, ctx.req.valid('json').body, ctx.get('adminUserId'));
			await recordAdminWrite(ctx, {
				targetType: 'report',
				targetId: report_id,
				action: 'annotate_report',
				metadata: {report_id: reportId.toString(), note_id: note.note_id},
			});
			return ctx.json(note);
		},
	);
	app.post(
		'/admin/reports/:report_id/review-claim',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_RESOLVE),
		Validator('param', ReportIdParam),
		OpenAPI({
			operationId: 'claim_admin_report_review',
			summary: 'Claim a report for review',
			description:
				'Marks a pending report as being reviewed by the calling staff member for 10 minutes, or renews their claim. When someone else already reviews the report, returns their claim unchanged. Requires the REPORT_RESOLVE permission.',
			responseSchema: ReportReviewClaimResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {report_id} = ctx.req.valid('param');
			const claim = await ctx
				.get('adminService')
				.reportServiceAggregate.claimReview(createReportID(report_id), ctx.get('adminUserId'));
			await recordAdminWrite(ctx, {
				targetType: 'report',
				targetId: report_id,
				action: 'claim_report_review',
				metadata: {report_id: report_id.toString(), held_by: claim.admin_user_id},
			});
			return ctx.json(claim);
		},
	);
	app.delete(
		'/admin/reports/:report_id/review-claim',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_RESOLVE),
		Validator('param', ReportIdParam),
		OpenAPI({
			operationId: 'release_admin_report_review',
			summary: 'Release a report review claim',
			description:
				'Ends the review claim of the calling staff member on a report. A claim held by someone else stays. Requires the REPORT_RESOLVE permission.',
			responseSchema: null,
			statusCode: 204,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {report_id} = ctx.req.valid('param');
			await ctx
				.get('adminService')
				.reportServiceAggregate.releaseReview(createReportID(report_id), ctx.get('adminUserId'));
			await recordAdminWrite(ctx, {
				targetType: 'report',
				targetId: report_id,
				action: 'release_report_review',
				metadata: {report_id: report_id.toString()},
			});
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/admin/reports/:report_id/legal-hold',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_RESOLVE),
		Validator('param', ReportIdParam),
		Validator('json', ReportLegalHoldRequest),
		OpenAPI({
			operationId: 'set_admin_report_legal_hold',
			summary: 'Set report legal hold',
			description: 'Places or clears a legal hold on a report. Requires the REPORT_RESOLVE permission.',
			responseSchema: ReportLegalHoldResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {report_id} = ctx.req.valid('param');
			const {legal_hold_until, legal_hold_reason} = ctx.req.valid('json');
			const until = legal_hold_until === null ? null : new Date(legal_hold_until);
			const reason = until === null ? null : (legal_hold_reason ?? null);
			if (until !== null && until.getTime() <= Date.now()) {
				throw InputValidationError.create('legal_hold_until', 'The hold must end in the future');
			}
			if (until !== null && reason === null) {
				throw InputValidationError.create('legal_hold_reason', 'A reason is required to place a hold');
			}
			const reportId = createReportID(report_id);
			const reportRepository = getReportRepository();
			const previous = await reportRepository.getReport(reportId);
			const report = await reportRepository.setReportLegalHold(reportId, until, reason);
			const metadata = {
				report_id: reportId.toString(),
				report_type: report.reportType.toString(),
				legal_hold_until: until !== null && reason !== null ? until.toISOString() : undefined,
				legal_hold_reason: until !== null && reason !== null ? reason : undefined,
				previous_legal_hold_until: previous?.legalHoldUntil?.toISOString(),
			};
			await recordAdminWrite(ctx, {
				targetType: 'report',
				targetId: BigInt(reportId),
				action: until === null ? 'clear_report_legal_hold' : 'set_report_legal_hold',
				metadata,
			});
			return ctx.json({
				report_id: reportId.toString(),
				legal_hold_until: report.legalHoldUntil?.toISOString() ?? null,
				legal_hold_reason: report.legalHoldReason,
			});
		},
	);
	app.delete(
		'/admin/reports/:report_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.REPORT_DELETE),
		Validator('param', ReportIdParam),
		OpenAPI({
			operationId: 'delete_admin_report',
			summary: 'Delete report',
			description: 'Permanently deletes a report and its evidence. Requires the REPORT_DELETE permission.',
			responseSchema: null,
			statusCode: 204,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {report_id} = ctx.req.valid('param');
			const reportId = createReportID(report_id);
			const deleted = await deleteReportNow(
				{
					reportRepository: getReportRepository(),
					storageService: ctx.get('storageService'),
					reportSearchService: getReportSearchService(),
				},
				reportId,
				new Date(),
			);
			await recordAdminWrite(ctx, {
				targetType: 'report',
				targetId: BigInt(reportId),
				action: 'delete_report',
				metadata: {
					report_id: reportId.toString(),
					report_type: deleted.report.reportType.toString(),
					status: deleted.report.status.toString(),
					objects_deleted: deleted.objectsDeleted.toString(),
					shared_objects_kept: deleted.sharedObjectsKept.toString(),
				},
			});
			return ctx.body(null, 204);
		},
	);
}

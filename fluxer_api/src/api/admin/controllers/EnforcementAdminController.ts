// SPDX-License-Identifier: AGPL-3.0-or-later

import {AdminAuditReadActions} from '@app/api/admin/AdminAuditActions';
import {recordAdminRead} from '@app/api/admin/AdminAuditRecorder';
import {enforcementActor} from '@app/api/enforcement/EnforcementActor';
import {requireAdminACL} from '@app/api/middleware/AdminMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {
	EnforcementDecisionEndRequest,
	EnforcementDecisionIdParam,
	EnforcementDecisionListQuery,
	EnforcementDecisionListResponse,
	EnforcementDecisionNoteRequest,
	EnforcementDecisionNoteResponse,
	EnforcementDecisionResponse,
	EnforcementDecisionSupersedeRequest,
	NetworkBlockCandidatesResponse,
} from '@fluxer/schema/src/domains/admin/EnforcementSchemas';
import {UserIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';

export function EnforcementAdminController(app: HonoApp) {
	app.get(
		'/admin/users/:user_id/network-block-candidates',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_VIEW_IP),
		Validator('param', UserIdParam),
		OpenAPI({
			operationId: 'list_admin_user_network_block_candidates',
			summary: 'List networks a suspension or closure can block',
			responseSchema: NetworkBlockCandidatesResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists the recent addresses of an account that a suspension or closure can block. Requires the USER_VIEW_IP permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			const result = await ctx.get('adminService').enforcementService.listNetworkBlockCandidates(userId);
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: userId,
				action: AdminAuditReadActions.LIST_NETWORK_BLOCK_CANDIDATES,
				metadata: {result_count: result.networks.length},
			});
			return ctx.json(result);
		},
	);
	app.get(
		'/admin/enforcement-decisions',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.ENFORCEMENT_VIEW),
		Validator('query', EnforcementDecisionListQuery),
		OpenAPI({
			operationId: 'list_admin_enforcement_decisions',
			summary: 'List enforcement decisions',
			responseSchema: EnforcementDecisionListResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists enforcement decisions for a user or guild, or the review queue. Requires the ENFORCEMENT_VIEW permission.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			const result = await ctx.get('adminService').enforcementService.list(query, ctx.get('adminUserAcls'));
			await recordAdminRead(
				ctx,
				query.review_queue || query.subject_type === undefined || query.subject_id === undefined
					? {
							targetType: 'enforcement_decision',
							targetId: 0n,
							action: AdminAuditReadActions.LIST_ENFORCEMENT_DECISIONS,
							metadata: {list: 'review_queue', result_count: result.decisions.length},
						}
					: {
							targetType: query.subject_type,
							targetId: query.subject_id,
							action: AdminAuditReadActions.LIST_ENFORCEMENT_DECISIONS,
							metadata: {list: 'subject', result_count: result.decisions.length},
						},
			);
			return ctx.json(result);
		},
	);
	app.get(
		'/admin/enforcement-decisions/:decision_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.ENFORCEMENT_VIEW),
		Validator('param', EnforcementDecisionIdParam),
		OpenAPI({
			operationId: 'get_admin_enforcement_decision',
			summary: 'Get enforcement decision',
			responseSchema: EnforcementDecisionResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Returns an enforcement decision with its notes and evidence. Requires the ENFORCEMENT_VIEW permission.',
		}),
		async (ctx) => {
			const {decision_id: decisionId} = ctx.req.valid('param');
			const result = await ctx.get('adminService').enforcementService.get(decisionId, ctx.get('adminUserAcls'));
			await recordAdminRead(ctx, {
				targetType: 'enforcement_decision',
				targetId: decisionId,
				action: AdminAuditReadActions.VIEW_ENFORCEMENT_DECISION,
				metadata: {decision_id: decisionId, kind: result.kind},
			});
			return ctx.json(result);
		},
	);
	app.post(
		'/admin/enforcement-decisions/:decision_id/notes',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.ENFORCEMENT_ANNOTATE),
		Validator('param', EnforcementDecisionIdParam),
		Validator('json', EnforcementDecisionNoteRequest),
		OpenAPI({
			operationId: 'annotate_admin_enforcement_decision',
			summary: 'Add a note to an enforcement decision',
			responseSchema: EnforcementDecisionNoteResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Adds an internal note to an enforcement decision. Requires the ENFORCEMENT_ANNOTATE permission.',
		}),
		async (ctx) => {
			const {decision_id: decisionId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.enforcementService.addNote(decisionId, ctx.req.valid('json').body, enforcementActor(ctx)),
			);
		},
	);
	app.post(
		'/admin/enforcement-decisions/:decision_id/end',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.ENFORCEMENT_VIEW),
		Validator('param', EnforcementDecisionIdParam),
		Validator('json', EnforcementDecisionEndRequest),
		OpenAPI({
			operationId: 'end_admin_enforcement_decision',
			summary: 'End an enforcement decision',
			responseSchema: EnforcementDecisionResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Lifts or reverses an active enforcement decision.',
		}),
		async (ctx) => {
			const {decision_id: decisionId} = ctx.req.valid('param');
			return ctx.json(
				await ctx.get('adminService').enforcementService.end(decisionId, ctx.req.valid('json'), enforcementActor(ctx)),
			);
		},
	);
	app.post(
		'/admin/enforcement-decisions/:decision_id/supersede',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.ENFORCEMENT_VIEW),
		Validator('param', EnforcementDecisionIdParam),
		Validator('json', EnforcementDecisionSupersedeRequest),
		OpenAPI({
			operationId: 'supersede_admin_enforcement_decision',
			summary: 'Change the reason for an enforcement decision',
			responseSchema: EnforcementDecisionResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: 'Replaces an active enforcement decision with one that has a new reason.',
		}),
		async (ctx) => {
			const {decision_id: decisionId} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.enforcementService.supersede(decisionId, ctx.req.valid('json'), enforcementActor(ctx)),
			);
		},
	);
}

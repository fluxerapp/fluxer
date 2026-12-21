// SPDX-License-Identifier: AGPL-3.0-or-later

import {AdminAuditReadActions} from '@app/api/admin/AdminAuditActions';
import {recordAdminRead} from '@app/api/admin/AdminAuditRecorder';
import {countrySourceFor} from '@app/api/admin/support/SupportResourcesService';
import {createUserID} from '@app/api/BrandedTypes';
import {requireAdminACL} from '@app/api/middleware/AdminMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {
	SendSupportResourcesRequest,
	SendSupportResourcesResponse,
	SupportResourcesQuery,
	SupportResourcesResponse,
} from '@fluxer/schema/src/domains/admin/AdminSupportSchemas';
import {UserIdParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';

export function SupportResourcesAdminController(app: HonoApp) {
	app.get(
		'/admin/users/:user_id/support-resources',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.SUPPORT_RESOURCES_SEND),
		Validator('param', UserIdParam),
		Validator('query', SupportResourcesQuery),
		OpenAPI({
			operationId: 'get_admin_user_support_resources',
			summary: 'Get support resources for a user',
			responseSchema: SupportResourcesResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Works out the country of a user, lists the helplines for a topic and builds the support message in the chosen language. Lists open reports about the user with REPORT_VIEW. Requires the SUPPORT_RESOURCES_SEND permission.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			const query = ctx.req.valid('query');
			const response = await ctx
				.get('adminService')
				.supportResources.view(createUserID(userId), query, ctx.get('adminUserAcls'));
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: userId,
				action: AdminAuditReadActions.GET_USER_SUPPORT_RESOURCES,
				metadata: {
					topic: response.topic,
					country: response.country ?? 'unknown',
					country_source: countrySourceFor(response.country, response.detected_country),
					can_send: response.can_send,
				},
			});
			return ctx.json(response);
		},
	);
	app.post(
		'/admin/users/:user_id/support-resources',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_SUPPORT_RESOURCES),
		requireAdminACL(AdminACLs.SUPPORT_RESOURCES_SEND),
		Validator('param', UserIdParam),
		Validator('json', SendSupportResourcesRequest),
		OpenAPI({
			operationId: 'send_admin_user_support_resources',
			summary: 'Send support resources to a user',
			responseSchema: SendSupportResourcesResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Sends the support message as a system direct message, records it in the audit log without its text and closes the listed reports as support offered. Requires the SUPPORT_RESOURCES_SEND permission, and REPORT_RESOLVE to close reports.',
		}),
		async (ctx) => {
			const {user_id: userId} = ctx.req.valid('param');
			return ctx.json(
				await ctx.get('adminService').supportResources.send(createUserID(userId), ctx.req.valid('json'), {
					adminUserId: ctx.get('adminUserId'),
					acls: ctx.get('adminUserAcls'),
					auditLogReason: ctx.get('auditLogReason'),
				}),
			);
		},
	);
}

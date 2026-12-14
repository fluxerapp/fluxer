// SPDX-License-Identifier: AGPL-3.0-or-later

import {requireAdminACL} from '@app/api/middleware/AdminMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {
	IndexRefreshStatusResponse,
	RefreshSearchIndexRequest,
	RefreshSearchIndexResponse,
	SearchIndexNameParam,
	SearchIndexRefreshIdParam,
} from '@fluxer/schema/src/domains/admin/AdminSchemas';

export function SearchAdminController(app: HonoApp) {
	app.post(
		'/admin/search/indexes/:index_name/refreshes',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.GUILD_LOOKUP),
		Validator('param', SearchIndexNameParam),
		Validator('json', RefreshSearchIndexRequest),
		OpenAPI({
			operationId: 'create_admin_search_index_refresh',
			summary: 'Refresh a search index',
			description: 'Queues a rebuild of a search index. Requires the GUILD_LOOKUP permission.',
			responseSchema: RefreshSearchIndexResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {index_name} = ctx.req.valid('param');
			const {guild_id} = ctx.req.valid('json');
			return ctx.json(
				await adminService.searchService.refreshSearchIndex(
					{index_type: index_name, guild_id},
					adminUserId,
					auditLogReason,
				),
			);
		},
	);
	app.get(
		'/admin/search/index-refreshes/:job_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.GUILD_LOOKUP),
		Validator('param', SearchIndexRefreshIdParam),
		OpenAPI({
			operationId: 'get_admin_search_index_refresh',
			summary: 'Get search index refresh',
			description: 'Returns the progress of a search index rebuild. Requires the GUILD_LOOKUP permission.',
			responseSchema: IndexRefreshStatusResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const {job_id} = ctx.req.valid('param');
			return ctx.json(await adminService.searchService.getIndexRefreshStatus(job_id));
		},
	);
}

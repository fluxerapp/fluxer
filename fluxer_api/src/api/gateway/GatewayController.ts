// SPDX-License-Identifier: AGPL-3.0-or-later

import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {GatewayBotResponse} from '@fluxer/schema/src/domains/gateway/GatewaySchemas';

export function GatewayController(app: HonoApp) {
	app.get(
		'/gateway/bot',
		RateLimitMiddleware(RateLimitConfigs.GATEWAY_BOT_INFO),
		OpenAPI({
			operationId: 'get_gateway_bot',
			summary: 'Get gateway information',
			responseSchema: GatewayBotResponse,
			statusCode: 200,
			security: [],
			tags: ['Gateway'],
			description: 'Returns the gateway URL and recommended shard count.',
		}),
		async (ctx) => {
			const gatewayRequestService = ctx.get('gatewayRequestService');
			return ctx.json(await gatewayRequestService.getBotGatewayInfo(ctx.req.header('Authorization') ?? null));
		},
	);
}

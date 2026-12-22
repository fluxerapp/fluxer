// SPDX-License-Identifier: AGPL-3.0-or-later

import {viewerFromCtx} from '@app/api/experiment/ChannelThreadsGate';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {isFluxerIosAppRequest} from '@app/api/utils/SessionClientIdentity';
import {Validator} from '@app/api/Validator';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {GlobalSearchMessagesRequest, WithSavedQuery} from '@fluxer/schema/src/domains/message/MessageRequestSchemas';
import {MessageSearchResponse} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';

export function SearchController(app: HonoApp) {
	app.post(
		'/search/messages',
		RateLimitMiddleware(RateLimitConfigs.SEARCH_MESSAGES),
		LoginRequired,
		OpenAPI({
			operationId: 'search_messages',
			summary: 'Search messages',
			description: 'Searches messages across the guilds and channels the user can access.',
			responseSchema: MessageSearchResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Search',
		}),
		Validator('query', WithSavedQuery),
		Validator('json', GlobalSearchMessagesRequest),
		async (ctx) => {
			const params = ctx.req.valid('json');
			const user = ctx.get('user');
			if (user.isBot && (params.scope ?? 'current') !== 'current') {
				throw InputValidationError.fromCode('scope', ValidationErrorCodes.BOT_SEARCH_SCOPE_UNAVAILABLE);
			}
			const userId = user.id;
			const requestCache = ctx.get('requestCache');
			const iosApp = isFluxerIosAppRequest(
				ctx.req.header('user-agent') ?? null,
				ctx.req.header('x-fluxer-client-properties') ?? null,
			);
			const result = await ctx.get('searchService').searchMessages({
				viewer: viewerFromCtx(ctx),
				userId,
				iosApp,
				requestCache,
				data: params,
				includeSaved: ctx.req.valid('query').with_saved && !user.isBot,
			});
			return ctx.json(result);
		},
	);
}

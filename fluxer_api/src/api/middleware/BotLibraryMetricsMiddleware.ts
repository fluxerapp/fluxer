// SPDX-License-Identifier: AGPL-3.0-or-later

import type {HonoEnv} from '@app/api/types/HonoEnv';
import {botLibraryFromUserAgent} from '@app/api/utils/BotLibraryUserAgent';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import {createMiddleware} from 'hono/factory';

const botRequestsTotal = registerCounter(
	'fluxer_api_bot_requests_total',
	'Bot-authenticated HTTP requests, by client library and version',
);

export const BotLibraryMetricsMiddleware = createMiddleware<HonoEnv>(async (ctx, next) => {
	await next();
	if (ctx.get('authTokenType') !== 'bot') return;
	const {library, version} = botLibraryFromUserAgent(ctx.req.header('user-agent'));
	botRequestsTotal.inc(`library="${library}",version="${version}"`);
});

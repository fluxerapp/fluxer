// SPDX-License-Identifier: AGPL-3.0-or-later

import * as AuthSession from '@app/api/auth/AuthSession';
import {isIpBlockExemptUser} from '@app/api/ban/IpBlockExemptEmails';
import {createNetworkBlockError} from '@app/api/enforcement/NetworkBlockError';
import {parseAuthHeader} from '@app/api/middleware/UserMiddleware';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {parseAcceptLanguage} from '@fluxer/i18n/src/locale/resolution/AcceptLanguageNegotiation';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';

async function isExemptSessionRequest(ctx: Context<HonoEnv>): Promise<boolean> {
	const parsed = parseAuthHeader(ctx.req.header('Authorization'));
	if (parsed?.type !== 'session') return false;
	const apiContext = ctx.get('apiContext');
	const authSession = await AuthSession.getAuthSessionByToken(apiContext, parsed.token);
	if (!authSession) return false;
	const user = await apiContext.services.users.findUnique(authSession.userId);
	return user !== null && isIpBlockExemptUser(user);
}

export const NetworkBlockExemptionMiddleware = createMiddleware<HonoEnv>(async (ctx, next) => {
	const block = ctx.get('pendingNetworkBlock');
	if (block && !(await isExemptSessionRequest(ctx))) {
		throw createNetworkBlockError(block, parseAcceptLanguage(ctx.req.header('accept-language')));
	}
	await next();
});

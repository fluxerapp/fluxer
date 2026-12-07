// SPDX-License-Identifier: AGPL-3.0-or-later

import {isOperatorRequest} from '@app/api/admin/operator/OperatorRequests';
import type {UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {Logger} from '@app/api/Logger';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {UnauthorizedError} from '@fluxer/errors/src/domains/core/UnauthorizedError';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import type {Context} from 'hono';

type AdminRequestPort = 'public' | 'operator';
type AdminRequestOutcome = 'allowed' | 'logged' | 'refused';

const adminRequestsTotal = registerCounter(
	'fluxer_api_admin_requests_total',
	'Requests to admin routes and admin sign-in steps, by token type, port and outcome',
);

function countAdminRequest(tokenType: string, port: AdminRequestPort, outcome: AdminRequestOutcome): void {
	adminRequestsTotal.inc(`token_type="${tokenType}",port="${port}",outcome="${outcome}"`);
}

function requestPort(request: Request): AdminRequestPort {
	return isOperatorRequest(request) ? 'operator' : 'public';
}

export function checkAdminSessionToken(ctx: Context<HonoEnv>, userId: UserID, tokenType: string): void {
	const port = requestPort(ctx.req.raw);
	const mode = tokenType === 'session' ? Config.adminAccess.sessionTokens : 'allow';
	if (mode === 'allow') {
		countAdminRequest(tokenType, port, 'allowed');
		return;
	}
	Logger.warn(
		{user_id: userId.toString(), method: ctx.req.method, route: ctx.req.routePath, mode},
		'Admin route used with a session token',
	);
	if (mode === 'refuse') {
		countAdminRequest(tokenType, port, 'refused');
		throw new UnauthorizedError();
	}
	countAdminRequest(tokenType, port, 'logged');
}

export function adminAuthorizationCodeRefused(userId: UserID, step: 'consent' | 'exchange'): boolean {
	const mode = Config.adminAccess.sessionTokens;
	if (mode === 'allow') return false;
	Logger.warn({user_id: userId.toString(), step, mode}, 'Admin sign-in started from a session token');
	countAdminRequest('authorization_code', 'public', mode === 'refuse' ? 'refused' : 'logged');
	return mode === 'refuse';
}

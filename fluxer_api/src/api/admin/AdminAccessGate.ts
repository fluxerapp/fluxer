// SPDX-License-Identifier: AGPL-3.0-or-later

import {isAdminPortRequest} from '@app/api/admin/AdminPort';
import {isAdminPath, isOperatorRequest} from '@app/api/admin/operator/OperatorRequests';
import type {UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {Logger} from '@app/api/Logger';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {AppNotFoundHandler} from '@fluxer/errors/src/domains/core/ErrorHandlers';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';

type AdminRequestPort = 'public' | 'admin' | 'operator';
type AdminRequestOutcome = 'allowed' | 'logged' | 'refused';

const adminRequestsTotal = registerCounter(
	'fluxer_api_admin_requests_total',
	'Requests to admin routes and admin sign-in steps, by token type, port and outcome',
);

function requestPort(ctx: Context<HonoEnv>): AdminRequestPort {
	if (isOperatorRequest(ctx)) return 'operator';
	return isAdminPortRequest(ctx) ? 'admin' : 'public';
}

function countAdminRequest(tokenType: string, port: AdminRequestPort, outcome: AdminRequestOutcome): void {
	adminRequestsTotal.inc(`token_type="${tokenType}",port="${port}",outcome="${outcome}"`);
}

export function countAdminRequestOutcome(ctx: Context<HonoEnv>, tokenType: string, outcome: AdminRequestOutcome): void {
	countAdminRequest(tokenType, requestPort(ctx), outcome);
}

export function adminPortOutcome(ctx: Context<HonoEnv>): AdminRequestOutcome {
	const mode = requestPort(ctx) === 'public' ? Config.adminAccess.publicPort : 'allow';
	if (mode === 'allow') return 'allowed';
	if (mode === 'log') {
		Logger.warn(
			{method: ctx.req.method, route: ctx.req.routePath, token_type: ctx.get('authTokenType') ?? 'none'},
			'Admin route called on the public port',
		);
		return 'logged';
	}
	return 'refused';
}

export function sessionTokenOutcome(ctx: Context<HonoEnv>, userId: UserID, tokenType: string): AdminRequestOutcome {
	const mode = tokenType === 'session' ? Config.adminAccess.sessionTokens : 'allow';
	if (mode === 'allow') return 'allowed';
	Logger.warn(
		{user_id: userId.toString(), method: ctx.req.method, route: ctx.req.routePath, mode},
		'Admin route used with a session token',
	);
	return mode === 'refuse' ? 'refused' : 'logged';
}

export const PublicPortAdminPathMiddleware = createMiddleware<HonoEnv>(async (ctx, next) => {
	if (Config.adminAccess.publicPort === 'refuse' && requestPort(ctx) === 'public' && isAdminPath(ctx.req.path)) {
		countAdminRequest('unchecked', 'public', 'refused');
		return AppNotFoundHandler(ctx);
	}
	return next();
});

export const AdminPortOnlyMiddleware = createMiddleware<HonoEnv>(async (ctx, next) => {
	const outcome = adminPortOutcome(ctx);
	countAdminRequestOutcome(ctx, 'sso', outcome);
	if (outcome === 'refused') return AppNotFoundHandler(ctx);
	return next();
});

export function adminAuthorizationCodeRefused(userId: UserID, step: 'consent' | 'exchange'): boolean {
	const mode = Config.adminAccess.sessionTokens;
	if (mode === 'allow') return false;
	Logger.warn({user_id: userId.toString(), step, mode}, 'Admin sign-in started from a session token');
	countAdminRequest('authorization_code', 'public', mode === 'refuse' ? 'refused' : 'logged');
	return mode === 'refuse';
}

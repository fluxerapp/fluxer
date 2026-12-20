// SPDX-License-Identifier: AGPL-3.0-or-later

import {isAdminPath} from '@app/api/admin/operator/OperatorRequests';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {stripApiPrefix} from '@app/api/utils/RequestPathUtils';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import type {HttpBindings} from '@hono/node-server';
import {type Context, Hono} from 'hono';
import {getPath} from 'hono/utils/url';

const ADMIN_PORT_EXTRA_PATHS = new Set([
	'/_health',
	'/.well-known/fluxer',
	'/oauth2/token',
	'/oauth2/token/revoke',
	'/users/@me',
]);

const adminPortMessages = new WeakSet<object>();

function incomingMessage(ctx: Context): object | undefined {
	return (ctx.env as Partial<HttpBindings> | undefined)?.incoming;
}

export function isAdminPortRequest(ctx: Context<HonoEnv>): boolean {
	const incoming = incomingMessage(ctx);
	return incoming !== undefined && adminPortMessages.has(incoming);
}

function isServedOnAdminPort(request: Request): boolean {
	const path = getPath(request);
	return isAdminPath(path) || ADMIN_PORT_EXTRA_PATHS.has(stripApiPrefix(path));
}

export function createAdminPortApp(app: HonoApp): Hono {
	const adminPort = new Hono();
	adminPort.all('*', async (ctx) => {
		const incoming = incomingMessage(ctx);
		if (incoming === undefined || !isServedOnAdminPort(ctx.req.raw)) {
			return ctx.json({code: APIErrorCodes.NOT_FOUND, message: 'Only admin routes are served here.'}, 404);
		}
		adminPortMessages.add(incoming);
		return await app.fetch(ctx.req.raw, ctx.env);
	});
	return adminPort;
}

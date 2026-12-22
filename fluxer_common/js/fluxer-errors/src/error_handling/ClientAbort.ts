// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Context} from 'hono';

export const CLIENT_CLOSED_REQUEST_STATUS = 499;

export class ClientClosedRequestError extends Error {
	constructor() {
		super('Client closed the request');
		this.name = 'ClientClosedRequestError';
	}
}

export function isRequestBodyAborted(ctx: Context): boolean {
	const incoming = (ctx.env as {incoming?: {aborted?: unknown}} | null | undefined)?.incoming;
	return incoming?.aborted === true;
}

function isConnectionResetAbort(err: Error): boolean {
	return err.message === 'aborted' && (err as {code?: unknown}).code === 'ECONNRESET';
}

export function isClientAbort(err: Error, ctx: Context): boolean {
	if (err instanceof ClientClosedRequestError) {
		return true;
	}
	return isConnectionResetAbort(err) && isRequestBodyAborted(ctx);
}

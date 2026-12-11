// SPDX-License-Identifier: AGPL-3.0-or-later

import {stripApiPrefix} from '@app/api/utils/RequestPathUtils';
import type {HttpBindings} from '@hono/node-server';
import type {Context} from 'hono';

export const OPERATOR_SOCKET_PATH = process.env.FLUXER_OPERATOR_SOCKET || '/run/fluxer/operator.sock';
export const OPERATOR_HOST_USER_HEADER = 'X-Fluxer-Operator-Host-User';
const OPERATOR_CLIENT_HEADER = 'X-Fluxer-Operator-Client';
export const OPERATOR_PEER_ADDRESS = '127.0.0.1';

const HOST_USER_MAX_LENGTH = 64;
const HOST_USER_PATTERN = /^[\p{L}\p{N}._@\\-]+$/u;

const operatorMessages = new WeakSet<object>();

export function markOperatorMessage(incoming: object): void {
	operatorMessages.add(incoming);
}

export function isOperatorRequest(ctx: Context): boolean {
	const incoming = (ctx.env as Partial<HttpBindings> | undefined)?.incoming;
	return incoming !== undefined && operatorMessages.has(incoming);
}

export function isOperatorPath(path: string): boolean {
	const stripped = stripApiPrefix(path);
	return stripped === '/admin' || stripped.startsWith('/admin/');
}

export function readOperatorHostUser(request: Request): string | null {
	const value = request.headers.get(OPERATOR_HOST_USER_HEADER)?.trim();
	if (!value || value.length > HOST_USER_MAX_LENGTH || !HOST_USER_PATTERN.test(value)) {
		return null;
	}
	return value;
}

export function readOperatorClient(request: Request): 'rexctl' | 'fluxerd' {
	return request.headers.get(OPERATOR_CLIENT_HEADER)?.trim() === 'fluxerd' ? 'fluxerd' : 'rexctl';
}

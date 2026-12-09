// SPDX-License-Identifier: AGPL-3.0-or-later

import type {HonoEnv} from '@app/api/types/HonoEnv';
import {AppNotFoundHandler} from '@fluxer/errors/src/domains/core/ErrorHandlers';
import type {HttpBindings} from '@hono/node-server';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';

const INTERNAL_ROOTS: ReadonlySet<string> = new Set(['internal', 'test']);
const VERSION_SEGMENT = /^v\d+$/i;
const ENCODED_RUN = /(?:%[0-9A-Fa-f]{2})+/g;

function requestTargetPath(ctx: Context<HonoEnv>): string {
	const target = (ctx.env as Partial<HttpBindings> | undefined)?.incoming?.url;
	const path = target?.startsWith('/') ? target : new URL(ctx.req.url).pathname;
	return path.split('?', 1)[0]!;
}

function decodePath(path: string): string {
	return path.replace(ENCODED_RUN, (run) => {
		try {
			return decodeURIComponent(run);
		} catch {
			return run;
		}
	});
}

function routedSegments(path: string): Array<string> {
	const segments: Array<string> = [];
	for (const segment of decodePath(path).split('/')) {
		if (segment === '' || segment === '.') continue;
		if (segment === '..') segments.pop();
		else segments.push(segment);
	}
	while (segments.length > 0 && VERSION_SEGMENT.test(segments[0]!)) segments.shift();
	return segments;
}

export const InternalPathMiddleware = createMiddleware<HonoEnv>(async (ctx, next) => {
	const path = requestTargetPath(ctx);
	const segments = routedSegments(path);
	if (INTERNAL_ROOTS.has(segments[0] ?? '') && path !== `/${segments.join('/')}`) {
		return AppNotFoundHandler(ctx);
	}
	return next();
});

// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {webOriginKind} from '@app/api/instance/LegacyWebOrigins';
import {InvalidApiOriginError} from '@fluxer/errors/src/domains/core/InvalidApiOriginError';
import type {Context, Next} from 'hono';

export async function BlockAppOriginMiddleware(ctx: Context, next: Next) {
	const origin = ctx.req.header('origin');
	if (origin !== undefined && (webOriginKind(origin) === 'legacy' || Config.endpoints.webAppOrigins.includes(origin))) {
		throw new InvalidApiOriginError();
	}
	await next();
}

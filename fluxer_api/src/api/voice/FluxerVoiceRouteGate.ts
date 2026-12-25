// SPDX-License-Identifier: AGPL-3.0-or-later

import {getKVClient} from '@app/api/middleware/ServiceRegistry';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {fluxerVoiceUserHoldsGrant} from '@app/api/voice/ops/VoiceOpsConnGrants';
import {AppNotFoundHandler} from '@fluxer/errors/src/domains/core/ErrorHandlers';
import {createMiddleware} from 'hono/factory';

export const FluxerVoiceRouteGate = createMiddleware<HonoEnv>(async (ctx, next) => {
	if ((await getInstanceConfigRepository().getFluxerVoiceConfig()).enabled) return next();
	const user = ctx.get('user');
	if (user && (await fluxerVoiceUserHoldsGrant(getKVClient(), user.id))) return next();
	return AppNotFoundHandler(ctx);
});

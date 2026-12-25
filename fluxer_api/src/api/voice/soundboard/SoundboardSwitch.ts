// SPDX-License-Identifier: AGPL-3.0-or-later

import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {SOUNDBOARD_DEFAULT_PERMISSIONS} from '@fluxer/constants/src/ChannelConstants';
import {AppNotFoundHandler} from '@fluxer/errors/src/domains/core/ErrorHandlers';
import {createMiddleware} from 'hono/factory';

export async function isSoundboardEnabled(): Promise<boolean> {
	return (await getInstanceConfigRepository().getFluxerVoiceConfig()).soundboard_enabled;
}

export const SoundboardRouteGate = createMiddleware<HonoEnv>(async (ctx, next) => {
	if (await isSoundboardEnabled()) return next();
	return AppNotFoundHandler(ctx);
});

export async function soundboardEveryonePermissions(): Promise<bigint> {
	return (await isSoundboardEnabled()) ? SOUNDBOARD_DEFAULT_PERMISSIONS : 0n;
}

export async function soundboardPermissionMask(mask: bigint): Promise<bigint> {
	return (await isSoundboardEnabled()) ? mask : mask & ~SOUNDBOARD_DEFAULT_PERMISSIONS;
}

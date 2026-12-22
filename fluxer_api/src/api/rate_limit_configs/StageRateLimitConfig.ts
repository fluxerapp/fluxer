// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RouteRateLimitConfig} from '@app/api/middleware/RateLimitMiddleware';
import {ms} from 'itty-time';

export const StageRateLimitConfigs = {
	STAGE_INSTANCE_CREATE: {
		bucket: 'stage_instance:create',
		config: {limit: 10, windowMs: ms('60 seconds')},
	} as RouteRateLimitConfig,
	STAGE_INSTANCE_READ: {
		bucket: 'stage_instance:read::channel_id',
		config: {limit: 50, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	STAGE_INSTANCE_WRITE: {
		bucket: 'stage_instance::channel_id',
		config: {limit: 10, windowMs: ms('60 seconds')},
	} as RouteRateLimitConfig,
	GUILD_VOICE_STATE_READ: {
		bucket: 'guild:voice_state:get::guild_id',
		config: {limit: 30, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_VOICE_STATE_SELF_UPDATE: {
		bucket: 'guild:voice_state:update_self::guild_id',
		config: {limit: 5, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_VOICE_STATE_USER_UPDATE: {
		bucket: 'guild:voice_state:update::guild_id',
		config: {limit: 30, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
} as const;

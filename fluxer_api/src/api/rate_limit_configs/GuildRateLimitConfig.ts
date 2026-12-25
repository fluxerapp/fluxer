// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RouteRateLimitConfig} from '@app/api/middleware/RateLimitMiddleware';
import {ms} from 'itty-time';

export const GuildRateLimitConfigs = {
	GUILD_CREATE: {
		bucket: 'guild:create',
		config: {limit: 10, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_LIST: {
		bucket: 'guild:list',
		config: {limit: 40, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_GET: {
		bucket: 'guild:read::guild_id',
		config: {limit: 100, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_UPDATE: {
		bucket: 'guild:update::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_DELETE: {
		bucket: 'guild:delete::guild_id',
		config: {limit: 10, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_LEAVE: {
		bucket: 'guild:leave::guild_id',
		config: {limit: 10, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_VANITY_URL_GET: {
		bucket: 'guild:vanity_url:get::guild_id',
		config: {limit: 100, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_VANITY_URL_PATCH: {
		bucket: 'guild:vanity_url:patch::guild_id',
		config: {limit: 10, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_MEMBERS: {
		bucket: 'guild:members::guild_id',
		config: {limit: 40, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_MEMBER_UPDATE: {
		bucket: 'guild:member:update::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_MEMBER_REMOVE: {
		bucket: 'guild:member:remove::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_MEMBER_ROLE_ADD: {
		bucket: 'guild:member:role:add::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_MEMBER_ROLE_REMOVE: {
		bucket: 'guild:member:role:remove::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_MEMBER_SELF_ROLE_UPDATE: {
		bucket: 'guild:member:self_role:update::guild_id',
		config: {limit: 10, windowMs: ms('30 seconds')},
	} as RouteRateLimitConfig,
	GUILD_SELF_ASSIGNABLE_ROLES_UPDATE: {
		bucket: 'guild:self_assignable_roles:update::guild_id',
		config: {limit: 10, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_CHANNELS_LIST: {
		bucket: 'guild:channels:list::guild_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_THREADS_ACTIVE: {
		bucket: 'guild:threads:active::guild_id',
		config: {limit: 5, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_CHANNEL_CREATE: {
		bucket: 'guild:channel:create::guild_id',
		config: {limit: 10, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_CHANNEL_POSITIONS: {
		bucket: 'guild:channel:positions::guild_id',
		config: {limit: 30, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_AUDIT_LOGS: {
		bucket: 'guild:audit_logs::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_ROLE_CREATE: {
		bucket: 'guild:role:create::guild_id',
		config: {limit: 10, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_ROLE_UPDATE: {
		bucket: 'guild:role:update::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_ROLE_DELETE: {
		bucket: 'guild:role:delete::guild_id',
		config: {limit: 10, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_ROLE_POSITIONS: {
		bucket: 'guild:role:positions::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_ROLE_LIST: {
		bucket: 'guild:role:list::guild_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_ROLE_MEMBER_COUNTS: {
		bucket: 'guild:role:member_counts::guild_id',
		config: {limit: 10, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_ROLE_HOIST_POSITIONS: {
		bucket: 'guild:role:hoist_positions::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_ROLE_HOIST_POSITIONS_RESET: {
		bucket: 'guild:role:hoist_positions_reset::guild_id',
		config: {limit: 10, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_EMOJIS_LIST: {
		bucket: 'guild:emojis:list::guild_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_EMOJI_CREATE: {
		bucket: 'guild:emoji:create::guild_id',
		config: {limit: 10, windowMs: ms('30 seconds')},
	} as RouteRateLimitConfig,
	GUILD_EMOJI_BULK_CREATE: {
		bucket: 'guild:emoji:bulk_create::guild_id',
		config: {limit: 6, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_EMOJI_CLONE: {
		bucket: 'guild:emoji:clone::guild_id',
		config: {limit: 10, windowMs: ms('30 seconds')},
	} as RouteRateLimitConfig,
	GUILD_EMOJI_UPDATE: {
		bucket: 'guild:emoji:update::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_EMOJI_DELETE: {
		bucket: 'guild:emoji:delete::guild_id',
		config: {limit: 10, windowMs: ms('30 seconds')},
	} as RouteRateLimitConfig,
	GUILD_EMOJI_DELETE_DAILY: {
		bucket: 'guild:emoji:delete:daily::guild_id',
		config: {limit: 300, windowMs: ms('1 day')},
	} as RouteRateLimitConfig,
	GUILD_EMOJI_METADATA: {
		bucket: 'guild:emoji:metadata::user_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_EMOJI_SOURCE: {
		bucket: 'guild:emoji:source::user_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_STICKERS_LIST: {
		bucket: 'guild:sticker:list::guild_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_STICKER_CREATE: {
		bucket: 'guild:sticker:create::guild_id',
		config: {limit: 10, windowMs: ms('30 seconds')},
	} as RouteRateLimitConfig,
	GUILD_STICKER_BULK_CREATE: {
		bucket: 'guild:sticker:bulk_create::guild_id',
		config: {limit: 6, windowMs: ms('1 minute')},
	} as RouteRateLimitConfig,
	GUILD_STICKER_CLONE: {
		bucket: 'guild:sticker:clone::guild_id',
		config: {limit: 10, windowMs: ms('30 seconds')},
	} as RouteRateLimitConfig,
	GUILD_STICKER_UPDATE: {
		bucket: 'guild:sticker:update::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_STICKER_DELETE: {
		bucket: 'guild:sticker:delete::guild_id',
		config: {limit: 10, windowMs: ms('30 seconds')},
	} as RouteRateLimitConfig,
	GUILD_STICKER_DELETE_DAILY: {
		bucket: 'guild:sticker:delete:daily::guild_id',
		config: {limit: 300, windowMs: ms('1 day')},
	} as RouteRateLimitConfig,
	GUILD_STICKER_METADATA: {
		bucket: 'guild:sticker:metadata::user_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_STICKER_SOURCE: {
		bucket: 'guild:sticker:source::user_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_SOUNDBOARD_SOUNDS_LIST: {
		bucket: 'guild:soundboard:list::guild_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_SOUNDBOARD_SOUND_CREATE: {
		bucket: 'guild:soundboard:create::guild_id',
		config: {limit: 10, windowMs: ms('30 seconds')},
	} as RouteRateLimitConfig,
	GUILD_SOUNDBOARD_SOUND_UPDATE: {
		bucket: 'guild:soundboard:update::guild_id',
		config: {limit: 20, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	GUILD_SOUNDBOARD_SOUND_DELETE: {
		bucket: 'guild:soundboard:delete::guild_id',
		config: {limit: 10, windowMs: ms('30 seconds')},
	} as RouteRateLimitConfig,
	GUILD_SOUNDBOARD_SOUND_SOURCE: {
		bucket: 'guild:soundboard:source::user_id',
		config: {limit: 60, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
	SOUNDBOARD_DEFAULT_SOUNDS_LIST: {
		bucket: 'soundboard:default:list::user_id',
		config: {limit: 30, windowMs: ms('10 seconds')},
	} as RouteRateLimitConfig,
} as const;

// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {THREAD_CHANNEL_TYPES} from '@fluxer/constants/src/ThreadConstants';

export const POLLS_CLIENT_FEATURE = 'polls';

export const PollLayoutTypes = {
	DEFAULT: 1,
} as const;

export const POLL_DEFAULT_DURATION_HOURS = 24;
export const POLL_RESULT_EMBED_TYPE = 'poll_result';
export const POLL_FINALIZE_GRACE_MS = 3_000;

export const POLL_CHANNEL_TYPES: ReadonlySet<number> = new Set<number>([
	ChannelTypes.GUILD_TEXT,
	ChannelTypes.GUILD_VOICE,
	ChannelTypes.GUILD_ANNOUNCEMENT,
	ChannelTypes.DM,
	ChannelTypes.GROUP_DM,
	...THREAD_CHANNEL_TYPES,
]);

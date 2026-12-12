// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {THREAD_CHANNEL_TYPES, THREAD_ONLY_CHANNEL_TYPES} from '@fluxer/constants/src/ThreadConstants';

export const POLLS_CLIENT_FEATURE = 'polls';

export const PollLayoutTypes = {
	DEFAULT: 1,
} as const;

export const PollResultsVisibility = {
	ALWAYS: 0,
	AFTER_VOTING: 1,
	AFTER_END: 2,
} as const;

export type PollResultsVisibility = (typeof PollResultsVisibility)[keyof typeof PollResultsVisibility];

export function pollResultsVisible(visibility: number, ended: boolean, voted: boolean): boolean {
	if (ended || visibility === PollResultsVisibility.ALWAYS) return true;
	return visibility === PollResultsVisibility.AFTER_VOTING && voted;
}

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

export const MODERATOR_VOTES_SETTING_CHANNEL_TYPES: ReadonlySet<number> = new Set<number>([
	ChannelTypes.GUILD_TEXT,
	ChannelTypes.GUILD_VOICE,
	ChannelTypes.GUILD_ANNOUNCEMENT,
	...THREAD_ONLY_CHANNEL_TYPES,
]);

// SPDX-License-Identifier: AGPL-3.0-or-later

interface StreamWatchHoverActionInput {
	readonly isOwnLocalStream: boolean;
	readonly isConnectedToChannel: boolean;
	readonly isWatching: boolean;
	readonly watchedStreamCount: number;
	readonly canWatch: boolean;
	readonly isPendingJoin: boolean;
}

interface StreamWatchHoverActions {
	readonly watchDisabled: boolean;
	readonly canAddStream: boolean;
}

export function selectStreamWatchHoverActions(input: StreamWatchHoverActionInput): StreamWatchHoverActions {
	const watchDisabled = input.isOwnLocalStream || !input.canWatch || input.isPendingJoin || input.isWatching;
	return {
		watchDisabled,
		canAddStream: !watchDisabled && input.isConnectedToChannel && input.watchedStreamCount > 0,
	};
}

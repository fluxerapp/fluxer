// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GoLiveStreamKeyParts} from '@app/features/voice/state/GoLiveStreamKeys';

export interface StreamOwnerState {
	readonly user_id: string;
	readonly connection_id?: string | null;
	readonly session_id?: string | null;
	readonly self_stream: boolean;
}

export function takesOverStream(previous: StreamOwnerState, next: StreamOwnerState): boolean {
	if (previous.user_id !== next.user_id || !previous.self_stream) return false;
	if (!previous.connection_id || previous.connection_id === next.connection_id) return false;
	return next.self_stream || (Boolean(next.session_id) && previous.session_id === next.session_id);
}

export function streamStillListed(
	streams: ReadonlyArray<GoLiveStreamKeyParts>,
	guildId: string | null,
	channelId: string,
	ownerId: string,
): boolean {
	return streams.some(
		(stream) => stream.guildId === guildId && stream.channelId === channelId && stream.ownerId === ownerId,
	);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {parseStreamKey} from '@app/features/voice/components/StreamKeys';
import {
	type GoLiveStreamKeyParts,
	goLiveStreamKey,
	parseGoLiveStreamKey,
} from '@app/features/voice/state/GoLiveStreamKeys';
import {ME} from '@fluxer/constants/src/AppConstants';

export interface SpectatorScope {
	guildId: string | null;
	channelId: string;
	userId: string;
	connectionId: string;
	watchedStreamKeys: ReadonlyArray<string>;
	ownerOfConnection: (connectionId: string) => string | null;
	streams: (stream: GoLiveStreamKeyParts) => boolean;
}

export type SpectatorSound = 'join' | 'leave';

function streamIdentity(streamKey: string, scope: SpectatorScope): string | null {
	const goLive = parseGoLiveStreamKey(streamKey);
	if (goLive !== null) return goLiveStreamKey(goLive);
	const parsed = parseStreamKey(streamKey);
	if (parsed === null) return null;
	const ownerId =
		parsed.connectionId === scope.connectionId ? scope.userId : scope.ownerOfConnection(parsed.connectionId);
	if (ownerId === null) return null;
	if (parsed.channelId === null) return goLiveStreamKey({guildId: scope.guildId, channelId: scope.channelId, ownerId});
	const guildId = parsed.guildId === ME ? null : parsed.guildId;
	return goLiveStreamKey({guildId, channelId: parsed.channelId, ownerId});
}

export function spectatorSound(
	previousKeys: ReadonlyArray<string>,
	nextKeys: ReadonlyArray<string>,
	scope: SpectatorScope,
): SpectatorSound | null {
	const own = goLiveStreamKey({guildId: scope.guildId, channelId: scope.channelId, ownerId: scope.userId});
	const watched = new Set(scope.watchedStreamKeys.map((key) => streamIdentity(key, scope)));
	const relevant = (keys: ReadonlyArray<string>): Set<string> => {
		const found = new Set<string>();
		for (const key of keys) {
			const identity = streamIdentity(key, scope);
			if (identity !== null && (identity === own || watched.has(identity))) found.add(identity);
		}
		return found;
	};
	const before = relevant(previousKeys);
	const after = relevant(nextKeys);
	for (const identity of after) if (!before.has(identity)) return 'join';
	for (const identity of before) {
		if (after.has(identity)) continue;
		const stream = parseGoLiveStreamKey(identity);
		if (stream === null || !scope.streams(stream)) continue;
		return 'leave';
	}
	return null;
}

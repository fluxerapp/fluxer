// SPDX-License-Identifier: AGPL-3.0-or-later

import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';

interface ScreenShareTileRef {
	readonly participant: {readonly identity: string};
}

interface VisibleScreenShareTrackOptions {
	readonly showScreenSharePreviews: boolean;
	readonly showMyOwnScreenShare: boolean;
	readonly localConnectionId: string | null;
	readonly watchedStreamKeys: ReadonlyArray<string>;
	readonly streamKeyFor: (connectionId: string) => string;
	readonly hiddenStreamTileUserIds: ReadonlySet<string>;
}

interface WatchedStreamUserIdsOptions {
	readonly watchedStreamKeys: ReadonlyArray<string>;
	readonly voiceStatesByConnectionId: Readonly<Record<string, {readonly user_id: string}>>;
	readonly streamKeyFor: (connectionId: string) => string;
}

export function selectVisibleScreenShareTracks<T extends ScreenShareTileRef>(
	tracks: ReadonlyArray<T>,
	options: VisibleScreenShareTrackOptions,
): Array<T> {
	return tracks.filter((trackRef) => {
		const {userId, connectionId} = parseVoiceParticipantIdentity(trackRef.participant.identity);
		const isOwn = connectionId !== '' && connectionId === options.localConnectionId;
		if (isOwn) return options.showMyOwnScreenShare;
		if (options.hiddenStreamTileUserIds.has(userId)) return false;
		if (options.showScreenSharePreviews || !connectionId) return true;
		return options.watchedStreamKeys.includes(options.streamKeyFor(connectionId));
	});
}

export function selectWatchedStreamUserIds(options: WatchedStreamUserIdsOptions): ReadonlySet<string> {
	const watched = new Set(options.watchedStreamKeys);
	const userIds = new Set<string>();
	for (const [connectionId, voiceState] of Object.entries(options.voiceStatesByConnectionId)) {
		if (watched.has(options.streamKeyFor(connectionId))) userIds.add(voiceState.user_id);
	}
	return userIds;
}

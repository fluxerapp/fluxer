// SPDX-License-Identifier: AGPL-3.0-or-later

import {parseStreamKey} from '@app/features/voice/components/StreamKeys';

interface StreamTileVoiceState {
	readonly channel_id?: string | null;
	readonly self_stream?: boolean;
}

export function selectStreamTileConnectionIds(
	viewerStreamKeys: ReadonlyArray<string>,
	connectionVoiceStates: Readonly<Record<string, StreamTileVoiceState | undefined>>,
	channel: {readonly id: string; readonly guildId?: string | null},
): Array<string> {
	const channelGuildId = channel.guildId ?? null;
	const connectionIds = new Set<string>();
	for (const viewerStreamKey of viewerStreamKeys) {
		const parsed = parseStreamKey(viewerStreamKey);
		if (parsed && parsed.channelId === channel.id && parsed.guildId === channelGuildId) {
			connectionIds.add(parsed.connectionId);
		}
	}
	for (const [connectionId, voiceState] of Object.entries(connectionVoiceStates)) {
		if (voiceState?.self_stream === true && voiceState.channel_id === channel.id) {
			connectionIds.add(connectionId);
		}
	}
	return [...connectionIds];
}

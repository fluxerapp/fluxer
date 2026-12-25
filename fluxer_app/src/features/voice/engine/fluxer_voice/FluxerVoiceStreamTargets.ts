// SPDX-License-Identifier: AGPL-3.0-or-later

import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import {getStreamKey} from '@app/features/voice/components/StreamKeys';
import voiceEngineV2AppVoiceStateAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppVoiceStateAdapter';
import GoLiveStreams, {type GoLiveStream} from '@app/features/voice/state/GoLiveStreams';
import {ME} from '@fluxer/constants/src/AppConstants';
import type {FluxerVoiceStreamConnection, FluxerVoiceStreamTarget} from '@fluxer/voice_client/livekit';
import {compareStructural} from 'mobx';

export interface FluxerVoiceStreamTargetScope {
	readonly guildId: string | null;
	readonly channelId: string;
	readonly connectionId: string;
}

const SNOWFLAKE = /^[1-9][0-9]{0,19}$/;

export function fluxerVoiceStreamDaveGroupId(rtcServerId: string): string | null {
	if (!SNOWFLAKE.test(rtcServerId)) return null;
	const groupId = BigInt(rtcServerId) - 1n;
	return groupId > 0n ? groupId.toString() : null;
}

function streamConnection(stream: GoLiveStream): FluxerVoiceStreamConnection | null {
	const server = stream.server;
	if (server === null || server.endpoint === null || stream.rtcServerId === null) return null;
	const daveGroupId = fluxerVoiceStreamDaveGroupId(stream.rtcServerId);
	return daveGroupId === null
		? null
		: {endpoint: server.endpoint, token: server.token, daveGroupId, grantReceivedAt: server.receivedAt};
}

export function fluxerVoiceStreamTargets(scope: FluxerVoiceStreamTargetScope): ReadonlyArray<FluxerVoiceStreamTarget> {
	GoLiveStreams.getMobxSnapshot();
	const voiceStates = Object.values(
		voiceEngineV2AppVoiceStateAdapter.getAllVoiceStatesInChannel(scope.guildId ?? ME, scope.channelId),
	);
	const targets: Array<FluxerVoiceStreamTarget> = [];
	for (const stream of GoLiveStreams.all()) {
		if (stream.channelId !== scope.channelId || stream.guildId !== scope.guildId) continue;
		const owner =
			voiceStates.find((state) => state.user_id === stream.ownerId && state.self_stream === true) ??
			voiceStates.find((state) => state.user_id === stream.ownerId);
		if (owner === undefined) continue;
		const own = owner.connection_id === scope.connectionId;
		targets.push({
			streamKey: stream.streamKey,
			watchKey: own ? null : getStreamKey(scope.guildId, scope.channelId, owner.connection_id),
			owner: {userId: owner.user_id, sessionId: owner.connection_id},
			own,
			connection: streamConnection(stream),
		});
	}
	return targets;
}

export function subscribeFluxerVoiceStreamTargets(
	scope: FluxerVoiceStreamTargetScope,
	listener: () => void,
): () => void {
	return safeReaction(() => fluxerVoiceStreamTargets(scope), listener, {equals: compareStructural});
}

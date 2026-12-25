// SPDX-License-Identifier: AGPL-3.0-or-later

import {SoundType} from '@app/features/notification/utils/SoundUtils';
import Permission from '@app/features/permissions/state/Permission';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as SoundCommands from '@app/features/ui/commands/SoundCommands';
import * as VoiceCallLayoutCommands from '@app/features/voice/commands/VoiceCallLayoutCommands';
import {parseStreamKey} from '@app/features/voice/components/StreamKeys';
import {useStoreVersion} from '@app/features/voice/engine/Store';
import {selectVoiceMediaGraphViewerStreamKeys} from '@app/features/voice/engine/VoiceMediaGraph';
import {voiceMediaGraphStore} from '@app/features/voice/engine/VoiceMediaGraphStore';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {
	addWatchedStreamKey,
	replaceWatchedStreamKeys,
	stopWatchingStreamKey,
} from '@app/features/voice/engine/VoiceStreamWatchState';
import {VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import voiceStates from '@app/features/voice/engine/v2/VoiceEngineV2AppVoiceStateAdapter';
import {usePendingVoiceConnection} from '@app/features/voice/hooks/usePendingVoiceConnection';
import {useVoiceJoinEligibility} from '@app/features/voice/hooks/useVoiceJoinEligibility';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {buildVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {useCallback, useMemo} from 'react';

interface StreamWatchState {
	isConnectedToChannel: boolean;
	isWatching: boolean;
	isPendingJoin: boolean;
	canWatch: boolean;
	watchedStreamCount: number;
	startWatching: (inputTimeStamp?: number) => void;
	addStream: () => void;
	stopWatching: () => void;
}

const logger = new Logger('useStreamWatchState');

function focusStreamBeforeJoin(streamKey: string): void {
	const connectionId = parseStreamKey(streamKey)?.connectionId;
	if (connectionId === undefined) return;
	const owner = voiceStates.getVoiceStateByConnectionId(connectionId);
	if (owner === null) return;
	VoiceCallLayoutCommands.setPinnedParticipant(
		buildVoiceParticipantIdentity(owner.user_id, connectionId),
		VoiceTrackSource.ScreenShare,
	);
}

export function useStreamWatchState({
	streamKey,
	guildId,
	channelId,
}: {
	streamKey: string;
	guildId: string | null | undefined;
	channelId: string | null | undefined;
}): StreamWatchState {
	useVoiceRuntimeVersion();
	useStoreVersion(voiceMediaGraphStore);
	const {canJoin} = useVoiceJoinEligibility({
		guildId: guildId ?? null,
		channelId: channelId ?? null,
	});
	const isConnectedToChannel = useMemo(() => {
		if (!channelId) return false;
		return VoiceRuntime.channelId === channelId && VoiceRuntime.guildId === (guildId ?? null);
	}, [channelId, guildId, VoiceRuntime.channelId, VoiceRuntime.guildId]);
	const replaceViewerStreamKeys = useCallback(
		(keys: Array<string>) => {
			const result = replaceWatchedStreamKeys(keys);
			logger.debug('Replacing viewer stream keys', {
				streamKey,
				isConnectedToChannel,
				previousKeys: result.previousKeys,
				keys: result.keys,
			});
			if (!result.membershipChanged) return;
			if (result.hadStreams && !result.hasStreams) {
				SoundCommands.playSound(SoundType.ViewerLeave);
				return;
			}
			if (!result.hadStreams && result.hasStreams) {
				SoundCommands.playSound(SoundType.ViewerJoin);
				return;
			}
			if (result.hadStreams && result.hasStreams) {
				SoundCommands.playSound(SoundType.ViewerJoin);
			}
		},
		[isConnectedToChannel, streamKey],
	);
	const handleStreamConnected = useCallback(() => {
		replaceViewerStreamKeys([streamKey]);
	}, [streamKey, replaceViewerStreamKeys]);
	const {
		isPending: isPendingJoin,
		startConnection,
		cancel: cancelPendingJoin,
	} = usePendingVoiceConnection({
		guildId,
		channelId,
		onConnected: handleStreamConnected,
	});
	const watchedStreamKeys = isConnectedToChannel
		? selectVoiceMediaGraphViewerStreamKeys(voiceMediaGraphStore.getGraphSnapshot())
		: [];
	const isWatching = watchedStreamKeys.includes(streamKey);
	const watchedStreamCount = watchedStreamKeys.length;
	const hasConnectPermission = !guildId || !channelId || Permission.can(Permissions.CONNECT, {guildId, channelId});
	const canWatch = isConnectedToChannel || (canJoin && hasConnectPermission);
	const startWatching = useCallback(
		(inputTimeStamp?: number) => {
			if (!streamKey) return;
			if (isConnectedToChannel) {
				logger.debug('Starting stream watch in active call', {
					streamKey,
					channelId,
					guildId,
					previousKeys: selectVoiceMediaGraphViewerStreamKeys(voiceMediaGraphStore.getGraphSnapshot()),
				});
				replaceViewerStreamKeys([streamKey]);
				return;
			}
			if (!channelId || !canJoin || !hasConnectPermission) return;
			logger.debug('Starting stream watch with pending voice join', {streamKey, channelId, guildId});
			if (isFluxerVoiceSwitchOn()) focusStreamBeforeJoin(streamKey);
			startConnection({initialViewerStreamKeys: [streamKey], skipConfirm: true, inputTimeStamp});
		},
		[
			isConnectedToChannel,
			streamKey,
			channelId,
			canJoin,
			hasConnectPermission,
			startConnection,
			replaceViewerStreamKeys,
			guildId,
		],
	);
	const addStream = useCallback(() => {
		if (!streamKey) return;
		if (!isConnectedToChannel) {
			logger.debug('Add stream requested while disconnected, falling back to startWatching', {
				streamKey,
				channelId,
				guildId,
			});
			startWatching();
			return;
		}
		const result = addWatchedStreamKey(streamKey);
		logger.debug('Adding stream to watcher set', {
			streamKey,
			channelId,
			guildId,
			previousKeys: result.previousKeys,
			updatedKeys: result.keys,
		});
		if (!result.membershipChanged) return;
		SoundCommands.playSound(SoundType.ViewerJoin);
	}, [streamKey, isConnectedToChannel, startWatching, channelId, guildId]);
	const stopWatching = useCallback(() => {
		cancelPendingJoin();
		if (!streamKey) return;
		logger.debug('Stopping stream watch', {
			streamKey,
			channelId,
			guildId,
			previousKeys: selectVoiceMediaGraphViewerStreamKeys(voiceMediaGraphStore.getGraphSnapshot()),
		});
		if (stopWatchingStreamKey(streamKey, {guildId, channelId})) {
			SoundCommands.playSound(SoundType.ViewerLeave);
		}
	}, [streamKey, cancelPendingJoin, channelId, guildId]);
	return {
		isConnectedToChannel,
		isWatching,
		isPendingJoin,
		canWatch,
		watchedStreamCount,
		startWatching,
		addStream,
		stopWatching,
	};
}

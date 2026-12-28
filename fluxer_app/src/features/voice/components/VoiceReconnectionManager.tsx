// SPDX-License-Identifier: AGPL-3.0-or-later

import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {useAudioPlayback} from '@app/features/voice/call/CallHooks';
import type {Room} from '@app/features/voice/call/CallModel';
import {AudioPlaybackPermissionModal} from '@app/features/voice/components/modals/AudioPlaybackPermissionModal';
import {withVoiceRoomScope} from '@app/features/voice/components/VoiceRoomScope';
import MediaEngine, {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {observer} from 'mobx-react-lite';
import {useEffect, useRef} from 'react';

const logger = new Logger('VoiceReconnectionManager');
const LIVEKIT_RECONNECT_DELAY_MS = 1500;

function reconnectNow(guildId: string, channelId: string, fluxerVoice: boolean): void {
	if (fluxerVoice) {
		MediaEngine.markReconnectionAttempted();
		MediaEngine.connectToVoiceChannel(guildId, channelId);
		return;
	}
	MediaEngine.connectToVoiceChannel(guildId, channelId);
	MediaEngine.markReconnectionAttempted();
}

const AutoReconnectHandler = observer(() => {
	useMediaEngineVersion();
	const socket = GatewaySessions.foregroundConnection.socket;
	const hasAttemptedLiveKitReconnection = useRef(false);
	const lastChannel = MediaEngine.getLastConnectedChannel();
	const shouldReconnect = MediaEngine.getShouldReconnect();
	const lastChannelGuildId = lastChannel?.guildId ?? null;
	const lastChannelId = lastChannel?.channelId ?? null;
	useEffect(() => {
		if (!socket) {
			return;
		}
		const fluxerVoice = isFluxerVoiceSwitchOn();
		if (!fluxerVoice && hasAttemptedLiveKitReconnection.current) {
			return;
		}
		if (!lastChannelGuildId || !lastChannelId || !shouldReconnect) {
			return;
		}
		const lastChannel = {guildId: lastChannelGuildId, channelId: lastChannelId};
		const delay = fluxerVoice ? MediaEngine.getReconnectDelay() : LIVEKIT_RECONNECT_DELAY_MS;
		logger.info('Attempting to reconnect to last voice channel', {...lastChannel, delay});
		if (!fluxerVoice) hasAttemptedLiveKitReconnection.current = true;
		const timerId = setTimeout(() => {
			const stillShouldReconnect = MediaEngine.getShouldReconnect();
			if (stillShouldReconnect) {
				reconnectNow(lastChannel.guildId, lastChannel.channelId, fluxerVoice);
			} else {
				logger.debug('Reconnection was cancelled, skipping');
			}
		}, delay);
		return () => clearTimeout(timerId);
	}, [lastChannelGuildId, lastChannelId, shouldReconnect, socket]);
	return null;
});
const AudioPlaybackHandler = observer(({room}: {room: Room}) => {
	useMediaEngineVersion();
	const {canPlayAudio, startAudio} = useAudioPlayback(room);
	const hasShownAudioModal = useRef(false);
	useEffect(() => {
		if (hasShownAudioModal.current) {
			return;
		}
		if (!canPlayAudio && MediaEngine.connected) {
			hasShownAudioModal.current = true;
			logger.debug('Audio playback not allowed, showing permission modal');
			ModalCommands.pushWithKey(
				modal(() => (
					<AudioPlaybackPermissionModal
						onStartAudio={async () => {
							try {
								await startAudio();
								logger.debug('Audio playback enabled');
							} catch (error) {
								logger.error('Failed to enable audio playback', error);
							}
						}}
						data-flx="voice.voice-reconnection-manager.audio-playback-handler.audio-playback-permission-modal"
					/>
				)),
				'audio-playback-permission',
			);
		}
	}, [canPlayAudio, startAudio]);
	return null;
});
const VoiceReconnectionManagerUnscoped = observer(() => {
	useMediaEngineVersion();
	const room = MediaEngine.room;
	return (
		<>
			<AutoReconnectHandler data-flx="voice.voice-reconnection-manager.auto-reconnect-handler" />
			{room && <AudioPlaybackHandler room={room} data-flx="voice.voice-reconnection-manager.audio-playback-handler" />}
		</>
	);
});

export const VoiceReconnectionManager = withVoiceRoomScope(VoiceReconnectionManagerUnscoped);

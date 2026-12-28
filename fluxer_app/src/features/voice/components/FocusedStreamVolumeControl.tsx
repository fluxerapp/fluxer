// SPDX-License-Identifier: AGPL-3.0-or-later

import {STREAM_VOLUME_DESCRIPTOR} from '@app/features/ui/action_menu/items/voice_participant_menu_data/shared';
import type {TrackReferenceOrPlaceholder} from '@app/features/voice/call/CallHooks';
import {MediaVerticalVolumeControl} from '@app/features/voice/components/media_player/components/MediaVerticalVolumeControl';
import {getStreamKey} from '@app/features/voice/components/StreamKeys';
import {withVoiceRoomScope} from '@app/features/voice/components/VoiceRoomScope';
import {isActiveRoomFluxerVoice} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import MediaEngine, {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import {
	asVoiceTrackSource,
	isScreenShareAudioPublicationLike,
	VoiceTrackSource,
} from '@app/features/voice/engine/VoiceTrackSource';
import {isFluxerVoiceUiActive} from '@app/features/voice/state/FluxerVoiceUi';
import StreamAudioPrefs from '@app/features/voice/state/StreamAudioPrefs';
import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {clampRemoteVoiceVolumePercent, voiceVolumeMaxPercent} from '@app/features/voice/utils/VoiceVolumeUtils';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback} from 'react';

interface FocusedStreamVolumeControlProps {
	track: TrackReferenceOrPlaceholder | null;
	guildId: string | null | undefined;
	channelId: string;
	className?: string;
}

const FocusedStreamVolumeControlUnscoped: React.FC<FocusedStreamVolumeControlProps> = observer(
	function FocusedStreamVolumeControl({track, guildId, channelId, className}) {
		const {i18n} = useLingui();
		useMediaEngineVersion();
		const isRemoteScreenShare =
			track != null && asVoiceTrackSource(track.source) === VoiceTrackSource.ScreenShare && !track.participant.isLocal;
		const {userId, connectionId} = isRemoteScreenShare
			? parseVoiceParticipantIdentity(track.participant.identity)
			: {userId: null, connectionId: null};
		const streamKey = connectionId ? getStreamKey(guildId, channelId, connectionId) : '';
		const hasStreamAudio =
			isRemoteScreenShare &&
			[...track.participant.audioTrackPublications.values()].some((publication) =>
				isScreenShareAudioPublicationLike(publication),
			);
		const isMuted = streamKey ? StreamAudioPrefs.isMuted(streamKey, userId) : false;
		const handleToggleMute = useCallback(() => {
			if (!streamKey || !userId) return;
			StreamAudioPrefs.setMuted(streamKey, userId, !StreamAudioPrefs.isMuted(streamKey, userId));
			MediaEngine.applyLocalAudioPreferencesForUser(userId);
		}, [streamKey, userId]);
		const handleVolumeChange = useCallback(
			(volume: number) => {
				if (!streamKey || !userId) return;
				StreamAudioPrefs.setVolume(streamKey, userId, Math.round(volume * 100));
				MediaEngine.applyLocalAudioPreferencesForUser(userId);
			},
			[streamKey, userId],
		);
		if (!streamKey || !userId || !hasStreamAudio) return null;
		const fluxerVoiceRoomActive = isActiveRoomFluxerVoice();
		return (
			<MediaVerticalVolumeControl
				volume={
					clampRemoteVoiceVolumePercent(StreamAudioPrefs.getVolume(streamKey, userId), fluxerVoiceRoomActive) / 100
				}
				isMuted={isMuted}
				mutedDisplay={isFluxerVoiceUiActive() ? 'dimmed' : 'zero'}
				maxVolume={voiceVolumeMaxPercent(fluxerVoiceRoomActive) / 100}
				onVolumeChange={handleVolumeChange}
				onToggleMute={handleToggleMute}
				iconSize={18}
				className={className}
				position="above"
				ariaLabel={i18n._(STREAM_VOLUME_DESCRIPTOR)}
				data-flx="voice.focused-stream-volume-control.media-vertical-volume-control"
			/>
		);
	},
);

export const FocusedStreamVolumeControl: React.FC<FocusedStreamVolumeControlProps> = withVoiceRoomScope(
	FocusedStreamVolumeControlUnscoped,
);

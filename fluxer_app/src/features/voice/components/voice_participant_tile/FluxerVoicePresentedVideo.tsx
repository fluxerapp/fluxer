// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Room} from '@app/features/voice/call/CallModel';
import {
	type FluxerVoicePresentedVideoSource,
	presentFluxerVoiceRemoteVideo,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import type React from 'react';
import {useLayoutEffect} from 'react';

interface FluxerVoicePresentedVideoProps {
	ref: React.RefObject<HTMLVideoElement | null>;
	room: Room;
	identity: string;
	source: FluxerVoicePresentedVideoSource;
	onTrack: (track: MediaStreamTrack | null) => void;
	className?: string;
	'data-flx'?: string;
}

export function FluxerVoicePresentedVideo({
	ref,
	room,
	identity,
	source,
	onTrack,
	className,
	'data-flx': dataFlx,
}: FluxerVoicePresentedVideoProps) {
	useLayoutEffect(() => {
		const video = ref.current;
		if (video === null) return;
		const show = (track: MediaStreamTrack | null): void => {
			video.srcObject = track === null ? null : new MediaStream([track]);
			onTrack(track);
		};
		const stop = presentFluxerVoiceRemoteVideo(room, identity, source, video.ownerDocument, show);
		return () => {
			stop?.();
			video.srcObject = null;
			onTrack(null);
		};
	}, [ref, room, identity, source, onTrack]);
	return <video ref={ref} className={className} autoPlay muted playsInline data-flx={dataFlx} />;
}

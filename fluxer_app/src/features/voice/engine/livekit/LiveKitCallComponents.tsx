// SPDX-License-Identifier: AGPL-3.0-or-later

import type {TrackReference, TrackReferenceOrPlaceholder} from '@app/features/voice/call/CallHooks';
import type {Room} from '@app/features/voice/call/CallModel';
import {liveKitRoomOf} from '@app/features/voice/engine/livekit/LiveKitCallRoom';
import {
	RoomContext as LiveKitRoomContext,
	type TrackReference as LiveKitTrackReference,
	type TrackReferenceOrPlaceholder as LiveKitTrackReferenceOrPlaceholder,
	RoomAudioRenderer,
	type RoomAudioRendererProps,
	useParticipantTile,
	VideoTrack,
	type VideoTrackProps,
} from '@livekit/components-react';
import type React from 'react';
import {forwardRef} from 'react';

const RemoteAudioRenderer: React.ComponentType<RoomAudioRendererProps & {'data-flx'?: string}> = RoomAudioRenderer;

let nextRoomAudioKey = 0;
const roomAudioKeys = new WeakMap<Room, number>();

function roomAudioKey(room: Room): number {
	let key = roomAudioKeys.get(room);
	if (key === undefined) {
		key = nextRoomAudioKey++;
		roomAudioKeys.set(room, key);
	}
	return key;
}

export function LiveKitRoomAudio({room}: {room: Room}): React.ReactElement | null {
	const liveKitRoom = liveKitRoomOf(room);
	if (liveKitRoom === null) return null;
	return (
		<LiveKitRoomContext.Provider value={liveKitRoom} key={roomAudioKey(room)}>
			<RemoteAudioRenderer data-flx="app.app.app-wrapper.room-audio-renderer" />
		</LiveKitRoomContext.Provider>
	);
}

export function LiveKitRoomScope({room, children}: {room: Room | undefined; children: React.ReactNode}) {
	return <LiveKitRoomContext.Provider value={liveKitRoomOf(room) ?? undefined}>{children}</LiveKitRoomContext.Provider>;
}

function liveKitTrackReference(trackRef: TrackReference): LiveKitTrackReference {
	return trackRef as unknown as LiveKitTrackReference;
}

function liveKitTrackReferenceOrPlaceholder(
	trackRef: TrackReferenceOrPlaceholder | undefined,
): LiveKitTrackReferenceOrPlaceholder | undefined {
	return trackRef as unknown as LiveKitTrackReferenceOrPlaceholder | undefined;
}

export function useLiveKitParticipantTileProps(
	trackRef: TrackReferenceOrPlaceholder | undefined,
): React.HTMLAttributes<HTMLElement> {
	return useParticipantTile({trackRef: liveKitTrackReferenceOrPlaceholder(trackRef), htmlProps: {}}).elementProps;
}

interface LiveKitVideoTrackProps extends Omit<VideoTrackProps, 'trackRef'> {
	trackRef: TrackReference;
	'data-flx'?: string;
}

export const LiveKitVideoTrack = forwardRef<HTMLVideoElement, LiveKitVideoTrackProps>(function LiveKitVideoTrack(
	{trackRef, ...props},
	ref,
) {
	return (
		<VideoTrack
			ref={ref}
			trackRef={liveKitTrackReference(trackRef)}
			data-flx="voice.engine.livekit.live-kit-call-components.live-kit-video-track.video-track"
			{...props}
		/>
	);
});

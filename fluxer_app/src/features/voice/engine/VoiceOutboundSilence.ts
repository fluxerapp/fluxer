// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {
	isFluxerVoiceRoom,
	silenceFluxerVoiceOutbound,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {type Room, RoomEvent, TrackEvent} from 'livekit-client';

const logger = new Logger('VoiceOutboundSilence');

interface SilenceableTrack {
	readonly kind: string;
	readonly mediaStreamTrack: MediaStreamTrack;
	readonly sender?: RTCRtpSender;
	on(event: TrackEvent.Unmuted, listener: () => void): unknown;
	off(event: TrackEvent.Unmuted, listener: () => void): unknown;
}

interface SilenceablePublication {
	readonly track?: SilenceableTrack;
}

interface SilenceableParticipant {
	readonly trackPublications: ReadonlyMap<string, SilenceablePublication>;
}

export interface SilenceableRoom {
	readonly localParticipant: SilenceableParticipant;
	readonly remoteParticipants: ReadonlyMap<string, SilenceableParticipant>;
	on(event: RoomEvent.LocalTrackPublished, listener: (publication: SilenceablePublication) => void): unknown;
	on(event: RoomEvent.TrackSubscribed, listener: (track: SilenceableTrack) => void): unknown;
	off(event: RoomEvent.LocalTrackPublished, listener: (publication: SilenceablePublication) => void): unknown;
	off(event: RoomEvent.TrackSubscribed, listener: (track: SilenceableTrack) => void): unknown;
}

function pauseSender(sender: RTCRtpSender, attempt = 0): void {
	const parameters = sender.getParameters();
	if (parameters.encodings.every((encoding) => encoding.active === false)) return;
	for (const encoding of parameters.encodings) encoding.active = false;
	sender.setParameters(parameters).catch((error: unknown) => {
		if (attempt > 0) {
			logger.warn('Could not pause an outgoing sender while silencing', {kind: sender.track?.kind, error});
			return;
		}
		logger.debug('Pausing an outgoing sender was rejected, retrying with fresh parameters', {error});
		pauseSender(sender, attempt + 1);
	});
}

const RELEASED: () => void = () => {};

export function silenceLiveKitRoomOutbound(room: SilenceableRoom): () => void {
	const unmuteListeners = new Map<SilenceableTrack, () => void>();
	const silenceTrack = (track: SilenceableTrack): void => {
		if (unmuteListeners.has(track)) return;
		const keepDisabled = () => {
			track.mediaStreamTrack.enabled = false;
		};
		unmuteListeners.set(track, keepDisabled);
		track.on(TrackEvent.Unmuted, keepDisabled);
		keepDisabled();
		if (track.sender !== undefined) pauseSender(track.sender);
	};
	const onLocalTrackPublished = (publication: SilenceablePublication) => {
		if (publication.track !== undefined) silenceTrack(publication.track);
	};
	const onTrackSubscribed = (track: SilenceableTrack) => {
		if (track.kind === 'audio') silenceTrack(track);
	};
	for (const publication of room.localParticipant.trackPublications.values()) onLocalTrackPublished(publication);
	for (const participant of room.remoteParticipants.values()) {
		for (const publication of participant.trackPublications.values()) {
			if (publication.track !== undefined) onTrackSubscribed(publication.track);
		}
	}
	room.on(RoomEvent.LocalTrackPublished, onLocalTrackPublished);
	room.on(RoomEvent.TrackSubscribed, onTrackSubscribed);
	return () => {
		room.off(RoomEvent.LocalTrackPublished, onLocalTrackPublished);
		room.off(RoomEvent.TrackSubscribed, onTrackSubscribed);
		for (const [track, listener] of unmuteListeners) track.off(TrackEvent.Unmuted, listener);
		unmuteListeners.clear();
	};
}

export function silenceRoomOutbound(room: Room): () => void {
	if (!isFluxerVoiceRoom(room)) return silenceLiveKitRoomOutbound(room);
	silenceFluxerVoiceOutbound(room);
	return RELEASED;
}

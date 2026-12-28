// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {
	type LocalTrack,
	type LocalTrackPublication,
	type Room,
	RoomEvent,
	type Track,
	TrackEvent,
	type TrackSender,
} from '@app/features/voice/call/CallModel';
import {
	isFluxerVoiceRoom,
	silenceFluxerVoiceOutbound,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';

const logger = new Logger('VoiceOutboundSilence');

function pauseSender(sender: TrackSender, attempt = 0): void {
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

function silenceLiveKitRoomOutbound(room: Room): () => void {
	const unmuteListeners = new Map<Track, () => void>();
	const silenceTrack = (track: Track): void => {
		if (unmuteListeners.has(track)) return;
		const keepDisabled = () => {
			track.mediaStreamTrack.enabled = false;
		};
		unmuteListeners.set(track, keepDisabled);
		track.on(TrackEvent.Unmuted, keepDisabled);
		keepDisabled();
		const sender = track.isLocal ? (track as LocalTrack).sender : undefined;
		if (sender !== undefined) pauseSender(sender);
	};
	const onLocalTrackPublished = (publication: LocalTrackPublication) => {
		if (publication.track !== undefined) silenceTrack(publication.track);
	};
	const onTrackSubscribed = (track: Track) => {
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

// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type Participant,
	type Room,
	RoomEvent,
	type RoomEventCallbacks,
	type Track,
	type TrackPublication,
} from '@app/features/voice/call/CallModel';
import {createContext, useCallback, useContext, useEffect, useMemo, useState} from 'react';

export interface TrackReference {
	participant: Participant;
	publication: TrackPublication;
	source: Track.Source;
}

export interface TrackReferencePlaceholder {
	participant: Participant;
	publication?: never;
	source: Track.Source;
}

export type TrackReferenceOrPlaceholder = TrackReference | TrackReferencePlaceholder;

export function isTrackReference(trackReference: unknown): trackReference is TrackReference {
	if (typeof trackReference !== 'object' || trackReference === null) return false;
	return (
		Object.hasOwn(trackReference, 'participant') &&
		Object.hasOwn(trackReference, 'source') &&
		Object.hasOwn(trackReference, 'publication') &&
		(trackReference as TrackReferenceOrPlaceholder).publication !== undefined
	);
}

export const RoomContext = createContext<Room | undefined>(undefined);
export const ParticipantContext = createContext<Participant | undefined>(undefined);
export const TrackRefContext = createContext<TrackReferenceOrPlaceholder | undefined>(undefined);

export interface TrackSourceWithOptions {
	source: Track.Source;
	withPlaceholder: boolean;
}

export interface UseTracksOptions {
	updateOnlyOn?: Array<RoomEvent>;
	onlySubscribed?: boolean;
	room?: Room;
}

const TRACK_REFERENCE_EVENTS: ReadonlyArray<RoomEvent> = [
	RoomEvent.ParticipantConnected,
	RoomEvent.ParticipantDisconnected,
	RoomEvent.ConnectionStateChanged,
	RoomEvent.LocalTrackPublished,
	RoomEvent.LocalTrackUnpublished,
	RoomEvent.TrackPublished,
	RoomEvent.TrackUnpublished,
	RoomEvent.TrackSubscriptionStatusChanged,
];

const ALL_PARTICIPANT_ROOM_EVENTS: ReadonlyArray<RoomEvent> = [
	RoomEvent.ConnectionStateChanged,
	RoomEvent.RoomMetadataChanged,
	RoomEvent.ActiveSpeakersChanged,
	RoomEvent.ConnectionQualityChanged,
	RoomEvent.ParticipantConnected,
	RoomEvent.ParticipantDisconnected,
	RoomEvent.ParticipantPermissionsChanged,
	RoomEvent.ParticipantMetadataChanged,
	RoomEvent.ParticipantNameChanged,
	RoomEvent.ParticipantAttributesChanged,
	RoomEvent.TrackMuted,
	RoomEvent.TrackUnmuted,
	RoomEvent.TrackPublished,
	RoomEvent.TrackUnpublished,
	RoomEvent.TrackStreamStateChanged,
	RoomEvent.TrackSubscriptionFailed,
	RoomEvent.TrackSubscriptionPermissionChanged,
	RoomEvent.TrackSubscriptionStatusChanged,
	RoomEvent.LocalTrackPublished,
	RoomEvent.LocalTrackUnpublished,
];

interface TrackReferenceSnapshot {
	readonly trackReferences: Array<TrackReference>;
	readonly participants: Array<Participant>;
}

const EMPTY_SNAPSHOT: TrackReferenceSnapshot = Object.freeze({trackReferences: [], participants: []});

function trackReferenceSnapshot(
	room: Room,
	sources: ReadonlyArray<Track.Source>,
	onlySubscribed: boolean,
): TrackReferenceSnapshot {
	const participants: Array<Participant> = [room.localParticipant, ...room.remoteParticipants.values()];
	const trackReferences: Array<TrackReference> = [];
	for (const participant of participants) {
		for (const source of sources) {
			for (const publication of participant.trackPublications.values()) {
				if (publication.source === source && (!onlySubscribed || publication.track)) {
					trackReferences.push({participant, publication, source: publication.source});
				}
			}
		}
	}
	return {trackReferences, participants};
}

export function useTracks(
	sources: ReadonlyArray<TrackSourceWithOptions>,
	options: UseTracksOptions = {},
): Array<TrackReferenceOrPlaceholder> {
	const contextRoom = useContext(RoomContext);
	const room = options.room ?? contextRoom;
	if (room === undefined) {
		throw new Error('useTracks needs a call room in context or in its options');
	}
	const onlySubscribed = options.onlySubscribed ?? true;
	const sourcesKey = JSON.stringify(sources.map(({source}) => source));
	const updateOnlyOnKey = JSON.stringify(options.updateOnlyOn ?? null);
	const [snapshot, setSnapshot] = useState<TrackReferenceSnapshot>(EMPTY_SNAPSHOT);

	useEffect(() => {
		const plainSources = JSON.parse(sourcesKey) as Array<Track.Source>;
		const updateOnlyOn = JSON.parse(updateOnlyOnKey) as Array<RoomEvent> | null;
		const events = [...new Set([...TRACK_REFERENCE_EVENTS, ...(updateOnlyOn ?? ALL_PARTICIPANT_ROOM_EVENTS)])];
		const update = (): void => setSnapshot(trackReferenceSnapshot(room, plainSources, onlySubscribed));
		update();
		for (const event of events) room.on(event as keyof RoomEventCallbacks, update);
		return () => {
			for (const event of events) room.off(event as keyof RoomEventCallbacks, update);
		};
	}, [room, onlySubscribed, updateOnlyOnKey, sourcesKey]);

	return useMemo(() => {
		const placeholderSources = sources.filter((source) => source.withPlaceholder).map(({source}) => source);
		const references: Array<TrackReferenceOrPlaceholder> = [...snapshot.trackReferences];
		for (const participant of snapshot.participants) {
			const subscribedSources = new Set(
				participant
					.getTrackPublications()
					.map((publication) => publication.track?.source)
					.filter((source): source is Track.Source => source !== undefined),
			);
			for (const source of placeholderSources) {
				if (subscribedSources.has(source)) continue;
				const published = snapshot.trackReferences.some(
					(reference) =>
						reference.participant.identity === participant.identity && reference.publication.source === source,
				);
				if (!published) references.push({participant, source});
			}
		}
		return references;
	}, [snapshot, sources]);
}

export function useAudioPlayback(room: Room): {canPlayAudio: boolean; startAudio: () => Promise<void>} {
	const [canPlayAudio, setCanPlayAudio] = useState(room.canPlaybackAudio);
	useEffect(() => {
		const update = (): void => setCanPlayAudio(room.canPlaybackAudio);
		update();
		room.on(RoomEvent.AudioPlaybackStatusChanged, update);
		return () => {
			room.off(RoomEvent.AudioPlaybackStatusChanged, update);
		};
	}, [room]);
	const startAudio = useCallback(() => room.startAudio(), [room]);
	return {canPlayAudio, startAudio};
}

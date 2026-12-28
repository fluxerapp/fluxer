// SPDX-License-Identifier: AGPL-3.0-or-later

import type {TrackReferenceOrPlaceholder} from '@app/features/voice/call/CallHooks';
import {
	type Participant,
	type Room,
	RoomEvent,
	type Track,
	type TrackPublication,
} from '@app/features/voice/call/CallModel';
import {useMaybeVoiceRoom} from '@app/features/voice/components/VoiceRoomContext';
import {VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import {useSyncExternalStore} from 'react';

interface VoiceCallTrackSourceOption {
	readonly source: Track.Source;
	readonly withPlaceholder: boolean;
}

export interface VoiceCallTrackRefs {
	readonly tracks: ReadonlyArray<TrackReferenceOrPlaceholder>;
	readonly participants: ReadonlyArray<Participant>;
}

const NO_VOICE_CALL_TRACK_REFS: VoiceCallTrackRefs = Object.freeze({
	tracks: Object.freeze([]),
	participants: Object.freeze([]),
});

const VOICE_CALL_TRACK_SOURCES: ReadonlyArray<VoiceCallTrackSourceOption> = [
	{source: VoiceTrackSource.Camera as Track.Source, withPlaceholder: true},
	{source: VoiceTrackSource.ScreenShare as Track.Source, withPlaceholder: false},
];

const VOICE_CALL_TRACK_REF_EVENTS: ReadonlyArray<RoomEvent> = [
	RoomEvent.ParticipantConnected,
	RoomEvent.ParticipantDisconnected,
	RoomEvent.ConnectionStateChanged,
	RoomEvent.LocalTrackPublished,
	RoomEvent.LocalTrackUnpublished,
	RoomEvent.TrackPublished,
	RoomEvent.TrackUnpublished,
	RoomEvent.TrackSubscriptionStatusChanged,
	RoomEvent.TrackMuted,
	RoomEvent.TrackUnmuted,
	RoomEvent.TrackSubscribed,
	RoomEvent.TrackUnsubscribed,
];

type DesiredTrackPublication = TrackPublication & {readonly isDesired?: boolean};

interface TrackRefSlot {
	readonly participant: Participant;
	readonly publication: TrackPublication | null;
	readonly source: Track.Source;
	readonly track: Track | undefined;
	readonly isMuted: boolean;
	readonly isSubscribed: boolean;
	readonly isDesired: boolean | undefined;
	readonly ref: TrackReferenceOrPlaceholder;
}

function slotMatches(
	slot: TrackRefSlot,
	participant: Participant,
	publication: DesiredTrackPublication | null,
	source: Track.Source,
): boolean {
	if (slot.participant !== participant || slot.publication !== publication || slot.source !== source) return false;
	if (publication === null) return true;
	return (
		slot.track === publication.track &&
		slot.isMuted === publication.isMuted &&
		slot.isSubscribed === publication.isSubscribed &&
		slot.isDesired === publication.isDesired
	);
}

function createSlot(
	participant: Participant,
	publication: DesiredTrackPublication | null,
	source: Track.Source,
): TrackRefSlot {
	return {
		participant,
		publication,
		source,
		track: publication?.track,
		isMuted: publication?.isMuted ?? false,
		isSubscribed: publication?.isSubscribed ?? false,
		isDesired: publication?.isDesired,
		ref: publication === null ? {participant, source} : {participant, publication, source: publication.source},
	};
}

function sameItems<T>(left: ReadonlyArray<T>, right: ReadonlyArray<T>): boolean {
	return left.length === right.length && left.every((item, index) => item === right[index]);
}

function publishedSources(participant: Participant): Set<Track.Source> {
	const sources = new Set<Track.Source>();
	for (const publication of participant.getTrackPublications()) {
		sources.add(publication.track?.source ?? publication.source);
	}
	return sources;
}

export class VoiceCallTrackRefsCache {
	private room: Room | null = null;
	private slots = new Map<string, TrackRefSlot>();
	private snapshot: VoiceCallTrackRefs = NO_VOICE_CALL_TRACK_REFS;

	constructor(private readonly sources: ReadonlyArray<VoiceCallTrackSourceOption>) {}

	read(room: Room): VoiceCallTrackRefs {
		if (room !== this.room) {
			this.room = room;
			this.slots = new Map();
			this.snapshot = NO_VOICE_CALL_TRACK_REFS;
		}
		const participants: Array<Participant> = [room.localParticipant, ...room.remoteParticipants.values()];
		const nextSlots = new Map<string, TrackRefSlot>();
		const tracks: Array<TrackReferenceOrPlaceholder> = [];
		const take = (
			key: string,
			participant: Participant,
			publication: TrackPublication | null,
			source: Track.Source,
		) => {
			const previous = this.slots.get(key);
			const slot =
				previous !== undefined && slotMatches(previous, participant, publication, source)
					? previous
					: createSlot(participant, publication, source);
			nextSlots.set(key, slot);
			tracks.push(slot.ref);
		};
		for (const participant of participants) {
			for (const {source} of this.sources) {
				for (const publication of participant.trackPublications.values()) {
					if (publication.source !== source) continue;
					take(`${participant.identity}\u0000${publication.trackSid}`, participant, publication, source);
				}
			}
		}
		for (const participant of participants) {
			const published = publishedSources(participant);
			for (const {source, withPlaceholder} of this.sources) {
				if (!withPlaceholder || published.has(source)) continue;
				take(`${participant.identity}\u0000placeholder\u0000${source}`, participant, null, source);
			}
		}
		this.slots = nextSlots;
		if (sameItems(tracks, this.snapshot.tracks) && sameItems(participants, this.snapshot.participants)) {
			return this.snapshot;
		}
		this.snapshot = {tracks, participants};
		return this.snapshot;
	}
}

class VoiceCallRoomTrackRefsSource {
	private readonly cache = new VoiceCallTrackRefsCache(VOICE_CALL_TRACK_SOURCES);
	private readonly listeners = new Set<() => void>();
	private snapshot: VoiceCallTrackRefs;
	private flushQueued = false;

	constructor(private readonly room: Room) {
		this.snapshot = this.cache.read(room);
	}

	readonly subscribe = (listener: () => void): (() => void) => {
		if (this.listeners.size === 0) {
			this.snapshot = this.cache.read(this.room);
			for (const event of VOICE_CALL_TRACK_REF_EVENTS) this.room.on(event, this.queueFlush);
		}
		this.listeners.add(listener);
		return () => {
			this.listeners.delete(listener);
			if (this.listeners.size > 0) return;
			for (const event of VOICE_CALL_TRACK_REF_EVENTS) this.room.off(event, this.queueFlush);
		};
	};

	readonly getSnapshot = (): VoiceCallTrackRefs => {
		if (this.listeners.size === 0) this.snapshot = this.cache.read(this.room);
		return this.snapshot;
	};

	private readonly queueFlush = (): void => {
		if (this.flushQueued) return;
		this.flushQueued = true;
		queueMicrotask(this.flush);
	};

	private readonly flush = (): void => {
		this.flushQueued = false;
		if (this.listeners.size === 0) return;
		const next = this.cache.read(this.room);
		if (next === this.snapshot) return;
		this.snapshot = next;
		for (const listener of [...this.listeners]) listener();
	};
}

const voiceCallRoomTrackRefsSources = new WeakMap<Room, VoiceCallRoomTrackRefsSource>();

function voiceCallRoomTrackRefsSource(room: Room): VoiceCallRoomTrackRefsSource {
	let source = voiceCallRoomTrackRefsSources.get(room);
	if (source === undefined) {
		source = new VoiceCallRoomTrackRefsSource(room);
		voiceCallRoomTrackRefsSources.set(room, source);
	}
	return source;
}

const subscribeNoVoiceCallTrackRefs = (): (() => void) => () => {};
const readNoVoiceCallTrackRefs = (): VoiceCallTrackRefs => NO_VOICE_CALL_TRACK_REFS;

export function useVoiceCallRoomTrackRefs(enabled: boolean): VoiceCallTrackRefs {
	const contextRoom = useMaybeVoiceRoom();
	const source = enabled && contextRoom !== undefined ? voiceCallRoomTrackRefsSource(contextRoom) : null;
	const subscribe = source?.subscribe ?? subscribeNoVoiceCallTrackRefs;
	const getSnapshot = source?.getSnapshot ?? readNoVoiceCallTrackRefs;
	return useSyncExternalStore(subscribe, getSnapshot, getSnapshot);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceGridEntry} from '@app/features/voice/components/VoiceParticipantConsolidation';
import {
	isVoiceIdentityLocallyMuted,
	resolveVoiceSpeakerRanking,
} from '@app/features/voice/components/VoiceParticipantDisplayState';
import type {LivekitParticipantSnapshot} from '@app/features/voice/engine/VoiceParticipantStateMachine';
import {asVoiceTrackSource, VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import type {GalleryTile} from '@fluxer/voice_client/policy';

interface VoiceGalleryEntryIdentity {
	readonly identity: string;
	readonly camera: boolean;
}

function voiceGalleryEntryIdentity(entry: VoiceGridEntry): VoiceGalleryEntryIdentity | null {
	if (entry.kind !== 'track') return null;
	return {
		identity: entry.trackRef.participant.identity,
		camera: asVoiceTrackSource(entry.trackRef.source) === VoiceTrackSource.Camera,
	};
}

export function voiceGalleryTiles(
	entries: ReadonlyArray<VoiceGridEntry>,
	participants: Readonly<Record<string, LivekitParticipantSnapshot>>,
	localMutes: Readonly<Record<string, boolean>>,
): Array<GalleryTile> {
	return entries.map((entry) => {
		if (entry.kind !== 'track') {
			return {key: entry.key, anchored: false, speaking: false, lastSpokeAtMs: null};
		}
		const identity = entry.trackRef.participant.identity;
		const screenShare = asVoiceTrackSource(entry.trackRef.source) === VoiceTrackSource.ScreenShare;
		if (screenShare) return {key: entry.key, anchored: true, speaking: false, lastSpokeAtMs: null};
		const ranking = resolveVoiceSpeakerRanking(
			participants[identity],
			isVoiceIdentityLocallyMuted(localMutes, identity),
		);
		return {key: entry.key, anchored: false, speaking: ranking.speaking, lastSpokeAtMs: ranking.lastSpokeAt};
	});
}

export function voiceGalleryOnScreenVideo(entries: ReadonlyArray<VoiceGridEntry>): Set<string> {
	const identities = new Set<string>();
	for (const entry of entries) {
		const owner = voiceGalleryEntryIdentity(entry);
		if (owner?.camera) identities.add(owner.identity);
	}
	return identities;
}

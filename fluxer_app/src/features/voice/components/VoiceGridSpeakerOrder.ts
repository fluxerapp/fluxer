// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	isVoiceIdentityLocallyMuted,
	resolveVoiceSpeakerRanking,
	type VoiceSpeakerRankingSnapshot,
} from '@app/features/voice/components/VoiceParticipantDisplayState';
import {asVoiceTrackSource, VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';

const VOICE_GRID_SPEAKER_PRIORITY_HOLD_MS = 4500;

interface VoiceGridSpeakerActivity {
	lastActivityAt: number;
	promotedOrder: number;
}

interface VoiceGridSpeakerLedger {
	readonly activities: Map<string, VoiceGridSpeakerActivity>;
	nextOrder: number;
}

interface VoiceGridSpeakerTrack {
	readonly participant: {readonly identity: string};
	readonly source: unknown;
}

interface VoiceGridSpeakerSnapshot extends VoiceSpeakerRankingSnapshot {
	isScreenShareEnabled?: boolean;
}

interface VoiceGridSpeakerOrderInput<T extends VoiceGridSpeakerTrack> {
	nowMs: number;
	participantSnapshots: Readonly<Record<string, VoiceGridSpeakerSnapshot | undefined>>;
	connectionVoiceStates: Readonly<Record<string, {readonly self_stream?: boolean} | undefined>>;
	localMutes: Readonly<Record<string, boolean>>;
	compareTracks: (left: T, right: T) => number;
}

export function createVoiceGridSpeakerLedger(): VoiceGridSpeakerLedger {
	return {activities: new Map(), nextOrder: 0};
}

export function resetVoiceGridSpeakerLedger(ledger: VoiceGridSpeakerLedger): void {
	ledger.activities.clear();
	ledger.nextOrder = 0;
}

function trackActivityKey(trackRef: VoiceGridSpeakerTrack): string {
	return `${trackRef.participant.identity}:${String(trackRef.source)}`;
}

export function orderVoiceGridTracksBySpeaker<T extends VoiceGridSpeakerTrack>(
	ledger: VoiceGridSpeakerLedger,
	trackRefs: ReadonlyArray<T>,
	{nowMs, participantSnapshots, connectionVoiceStates, localMutes, compareTracks}: VoiceGridSpeakerOrderInput<T>,
): Array<T> {
	const {activities} = ledger;
	const activeKeys = new Set<string>();
	const priorityByKey = new Map<string, {priority: number; promotedOrder: number}>();
	for (const trackRef of trackRefs) {
		const key = trackActivityKey(trackRef);
		const identity = trackRef.participant.identity;
		const participantSnapshot = participantSnapshots[identity];
		const {connectionId} = parseVoiceParticipantIdentity(identity);
		const voiceState = connectionId ? connectionVoiceStates[connectionId] : undefined;
		const isStreaming =
			asVoiceTrackSource(trackRef.source) === VoiceTrackSource.ScreenShare ||
			participantSnapshot?.isScreenShareEnabled === true ||
			voiceState?.self_stream === true;
		const locallyMuted = isVoiceIdentityLocallyMuted(localMutes, identity);
		const ranking = resolveVoiceSpeakerRanking(participantSnapshot, locallyMuted);
		const observedActivityAt = Math.max(ranking.speaking ? nowMs : 0, ranking.lastSpokeAt ?? 0);
		let activity = activities.get(key);
		if (observedActivityAt > 0) {
			if (!activity) {
				activity = {lastActivityAt: observedActivityAt, promotedOrder: ledger.nextOrder};
				ledger.nextOrder += 1;
				activities.set(key, activity);
			} else {
				activity.lastActivityAt = Math.max(activity.lastActivityAt, observedActivityAt);
			}
		}
		if (activity && nowMs - activity.lastActivityAt > VOICE_GRID_SPEAKER_PRIORITY_HOLD_MS) {
			activities.delete(key);
			activity = undefined;
		}
		let priority = 0;
		if (isStreaming) {
			priority = 3;
		} else if (ranking.speaking) {
			priority = 2;
		} else if (activity && !locallyMuted) {
			priority = 1;
		}
		activeKeys.add(key);
		priorityByKey.set(key, {
			priority,
			promotedOrder: priority > 0 && activity ? activity.promotedOrder : Number.MAX_SAFE_INTEGER,
		});
	}
	for (const key of activities.keys()) {
		if (!activeKeys.has(key)) activities.delete(key);
	}
	if (activities.size === 0) ledger.nextOrder = 0;
	return [...trackRefs].sort((left, right) => {
		const leftActivity = priorityByKey.get(trackActivityKey(left));
		const rightActivity = priorityByKey.get(trackActivityKey(right));
		const byPriority = (rightActivity?.priority ?? 0) - (leftActivity?.priority ?? 0);
		if (byPriority !== 0) return byPriority;
		if ((leftActivity?.priority ?? 0) > 0 || (rightActivity?.priority ?? 0) > 0) {
			const byPromotedOrder =
				(leftActivity?.promotedOrder ?? Number.MAX_SAFE_INTEGER) -
				(rightActivity?.promotedOrder ?? Number.MAX_SAFE_INTEGER);
			if (byPromotedOrder !== 0) return byPromotedOrder;
		}
		return compareTracks(left, right);
	});
}

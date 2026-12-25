// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	VoiceGridEntry,
	VoiceGridStageEntry,
	VoiceGridTrackEntry,
} from '@app/features/voice/components/VoiceParticipantConsolidation';
import {SELF_VOICE_MEMBER_KEY} from '@app/features/voice/engine/PendingSelfVoiceState';
import {type VoiceStageEntry, voiceStageKeyForConnection} from '@app/features/voice/engine/VoiceStageModel';
import {VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import type {VoiceStageMode} from '@app/features/voice/presentation/VoiceStagePhase';
import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';

export interface VoiceStageGridEntriesInput {
	readonly mode: VoiceStageMode;
	readonly stageEntries: ReadonlyArray<VoiceStageEntry>;
	readonly trackEntries: ReadonlyArray<VoiceGridTrackEntry>;
	readonly hiddenStageKeys: ReadonlySet<string>;
	readonly currentUserId: string | null;
	readonly localConnectionId: string | null;
	readonly showNonVideoParticipants: boolean;
	readonly speakerOrder: boolean;
}

export function voiceStageKeyForTrackIdentity(
	identity: string,
	currentUserId: string | null,
	localConnectionId: string | null,
): string {
	const {userId, connectionId} = parseVoiceParticipantIdentity(identity);
	if (userId !== '' && userId === currentUserId && localConnectionId !== null && connectionId === localConnectionId) {
		return SELF_VOICE_MEMBER_KEY;
	}
	return voiceStageKeyForConnection(userId, connectionId || null);
}

function isScreenShareEntry(entry: VoiceGridTrackEntry): boolean {
	return entry.trackRef.source === VoiceTrackSource.ScreenShare;
}

function shownWithoutTrack(entry: VoiceStageEntry, showNonVideoParticipants: boolean): boolean {
	return entry.awaiting || showNonVideoParticipants || entry.voiceState?.self_video === true;
}

function stageCell(entry: VoiceStageEntry, reserved: boolean): VoiceGridStageEntry {
	return {kind: 'stage', key: entry.key, stage: entry, reserved, userId: entry.userId};
}

export function buildVoiceStageGridEntries(input: VoiceStageGridEntriesInput): Array<VoiceGridEntry> {
	if (input.mode !== 'live') {
		return input.stageEntries
			.filter((entry) => !input.hiddenStageKeys.has(entry.key))
			.filter((entry) => shownWithoutTrack(entry, input.showNonVideoParticipants))
			.map((entry) => stageCell(entry, entry.isSelf));
	}
	const screenShares: Array<VoiceGridEntry> = [];
	const cameraByKey = new Map<string, {entry: VoiceGridTrackEntry; order: number}>();
	input.trackEntries.forEach((entry, order) => {
		if (isScreenShareEntry(entry)) {
			screenShares.push(entry);
			return;
		}
		const key = voiceStageKeyForTrackIdentity(
			entry.trackRef.participant.identity,
			input.currentUserId,
			input.localConnectionId,
		);
		if (!cameraByKey.has(key)) cameraByKey.set(key, {entry: {...entry, key}, order});
	});
	const people: Array<{cell: VoiceGridEntry; order: number}> = [];
	const placed = new Set<string>();
	for (const stageEntry of input.stageEntries) {
		if (input.hiddenStageKeys.has(stageEntry.key)) continue;
		placed.add(stageEntry.key);
		const camera = cameraByKey.get(stageEntry.key);
		if (camera !== undefined && stageEntry.leftAt === null) {
			people.push({cell: camera.entry, order: camera.order});
			continue;
		}
		if (!shownWithoutTrack(stageEntry, input.showNonVideoParticipants) && stageEntry.leftAt === null) continue;
		people.push({cell: stageCell(stageEntry, false), order: Number.MAX_SAFE_INTEGER});
	}
	for (const [key, camera] of cameraByKey) {
		if (placed.has(key)) continue;
		people.push({cell: camera.entry, order: camera.order});
	}
	if (input.speakerOrder) {
		const indexed = people.map((person, index) => ({...person, index}));
		indexed.sort((left, right) => left.order - right.order || left.index - right.index);
		return [...screenShares, ...indexed.map((person) => person.cell)];
	}
	return [...screenShares, ...people.map((person) => person.cell)];
}

export function hiddenVoiceStageKeysFromConsolidation(
	allCameraIdentities: ReadonlyArray<string>,
	shownEntries: ReadonlyArray<VoiceGridTrackEntry>,
	currentUserId: string | null,
	localConnectionId: string | null,
): Set<string> {
	const shown = new Set<string>();
	for (const entry of shownEntries) {
		shown.add(voiceStageKeyForTrackIdentity(entry.trackRef.participant.identity, currentUserId, localConnectionId));
	}
	const hidden = new Set<string>();
	for (const identity of allCameraIdentities) {
		const key = voiceStageKeyForTrackIdentity(identity, currentUserId, localConnectionId);
		if (!shown.has(key)) hidden.add(key);
	}
	return hidden;
}

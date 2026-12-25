// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import Users from '@app/features/user/state/Users';
import {
	createVoiceParticipantSortSnapshot,
	sortVoiceParticipantItemsWithSnapshot,
} from '@app/features/voice/components/VoiceParticipantSortUtils';
import {selectCallAwaitingUserIds} from '@app/features/voice/engine/CallStageRecipients';
import {selectChannelVoiceMembers} from '@app/features/voice/engine/ChannelVoiceMembers';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import type {VoiceStage, VoiceStageSource} from '@app/features/voice/engine/VoiceStageModel';
import {collectVoiceStageSources} from '@app/features/voice/engine/VoiceStageModel';
import {VoiceStageRegistry, type VoiceStageStoreHost} from '@app/features/voice/engine/VoiceStageStore';
import {FADE_MS} from '@app/features/voice/presentation/VoicePresentationTimings';
import {selectVoiceStagePhase, type VoiceStagePhase} from '@app/features/voice/presentation/VoiceStagePhase';
import {useSyncExternalStore} from 'react';

function readParticipantIdentities(guildId: string | null, channelId: string): Array<string> {
	VoiceRuntime.getMobxSnapshot();
	if (VoiceRuntime.channelId !== channelId || (VoiceRuntime.guildId ?? null) !== guildId) return [];
	const identities = Object.keys(VoiceRuntime.participants);
	const room = VoiceRuntime.room;
	if (room !== null) identities.push(...room.remoteParticipants.keys());
	return identities;
}

export function readVoiceStageSources(guildId: string | null, channelId: string): Array<VoiceStageSource> {
	return collectVoiceStageSources({
		members: selectChannelVoiceMembers(channelId, guildId),
		participantIdentities: readParticipantIdentities(guildId, channelId),
		awaitingUserIds: guildId === null ? selectCallAwaitingUserIds(channelId) : [],
		currentUserId: Users.currentUserId,
		localConnectionId: VoiceRuntime.connectionId,
	});
}

export function selectVoiceStagePhaseFor(guildId: string | null, channelId: string): VoiceStagePhase {
	return selectVoiceStagePhase(VoiceRuntime.presentation, guildId, channelId);
}

export const browserVoiceStageStoreHost: VoiceStageStoreHost = {
	readSources: readVoiceStageSources,
	isFrozen: (guildId, channelId) => selectVoiceStagePhaseFor(guildId, channelId).mode === 'frozen',
	sortOthers: (others, guildId, channelId) =>
		sortVoiceParticipantItemsWithSnapshot(others, {
			snapshot: createVoiceParticipantSortSnapshot(),
			getParticipantKey: (source) => source.key,
			getUserId: (source) => source.userId,
			guildId,
			channelId,
			getTieBreaker: (source) => source.key,
		}),
	observe: (read, onChange) => safeReaction(read, onChange),
	now: () => performance.now(),
	fadeMs: () => (Accessibility.useReducedMotion ? 0 : FADE_MS),
	requestFrame: (callback) => window.requestAnimationFrame(callback),
	cancelFrame: (handle) => window.cancelAnimationFrame(handle as number),
	setTimeout: (callback, delayMs) => window.setTimeout(callback, delayMs),
	clearTimeout: (handle) => window.clearTimeout(handle as number),
};

const registry = new VoiceStageRegistry(browserVoiceStageStoreHost);

export function useVoiceStage(guildId: string | null, channelId: string): VoiceStage {
	const store = registry.get(guildId, channelId);
	return useSyncExternalStore(store.subscribe, store.getSnapshot, store.getSnapshot);
}

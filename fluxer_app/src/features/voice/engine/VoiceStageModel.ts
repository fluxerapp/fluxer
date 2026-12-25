// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import {SELF_VOICE_MEMBER_KEY} from '@app/features/voice/engine/PendingSelfVoiceState';
import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';

export interface VoiceStageSource {
	readonly key: string;
	readonly userId: string;
	readonly connectionId: string | null;
	readonly isSelf: boolean;
	readonly voiceState: VoiceState | null;
	readonly awaiting: boolean;
}

export interface VoiceStageEntry extends VoiceStageSource {
	readonly leftAt: number | null;
}

export interface VoiceStage {
	readonly guildId: string | null;
	readonly channelId: string;
	readonly entries: ReadonlyArray<VoiceStageEntry>;
}

export interface VoiceStageMemberSource {
	readonly key: string;
	readonly userId: string;
	readonly connectionId: string | null;
	readonly isSelf: boolean;
	readonly voiceState: VoiceState;
}

export interface VoiceStageSourceInput {
	readonly members: ReadonlyArray<VoiceStageMemberSource>;
	readonly participantIdentities: ReadonlyArray<string>;
	readonly awaitingUserIds: ReadonlyArray<string>;
	readonly currentUserId: string | null;
	readonly localConnectionId: string | null;
}

export function voiceStageKeyForConnection(userId: string, connectionId: string | null): string {
	return connectionId ? connectionId : `${userId}:-`;
}

export function voiceStageKeyForIdentity(
	identity: string,
	currentUserId: string | null,
	localConnectionId: string | null,
): VoiceStageSource | null {
	const {userId, connectionId} = parseVoiceParticipantIdentity(identity);
	if (!userId) return null;
	const isOwnUser = userId === currentUserId;
	if (isOwnUser && localConnectionId === null) return null;
	const isSelf = isOwnUser && connectionId === localConnectionId;
	return {
		key: isSelf ? SELF_VOICE_MEMBER_KEY : voiceStageKeyForConnection(userId, connectionId || null),
		userId,
		connectionId: connectionId || null,
		isSelf,
		voiceState: null,
		awaiting: false,
	};
}

export function collectVoiceStageSources(input: VoiceStageSourceInput): Array<VoiceStageSource> {
	const sources: Array<VoiceStageSource> = [];
	const seen = new Set<string>();
	for (const member of input.members) {
		if (seen.has(member.key)) continue;
		seen.add(member.key);
		sources.push({
			key: member.key,
			userId: member.userId,
			connectionId: member.connectionId,
			isSelf: member.isSelf,
			voiceState: member.voiceState,
			awaiting: false,
		});
	}
	for (const identity of input.participantIdentities) {
		const source = voiceStageKeyForIdentity(identity, input.currentUserId, input.localConnectionId);
		if (source === null || seen.has(source.key)) continue;
		seen.add(source.key);
		sources.push(source);
	}
	const presentUsers = new Set(sources.map((source) => source.userId));
	for (const userId of input.awaitingUserIds) {
		if (userId === input.currentUserId || presentUsers.has(userId)) continue;
		presentUsers.add(userId);
		const key = voiceStageKeyForConnection(userId, null);
		if (seen.has(key)) continue;
		seen.add(key);
		sources.push({key, userId, connectionId: null, isSelf: false, voiceState: null, awaiting: true});
	}
	return sources;
}

export function orderInitialVoiceStageSources(
	sources: ReadonlyArray<VoiceStageSource>,
	sortOthers: (others: ReadonlyArray<VoiceStageSource>) => Array<VoiceStageSource>,
): Array<VoiceStageSource> {
	const others = sources.filter((source) => !source.isSelf);
	const self = sources.filter((source) => source.isSelf);
	return [...sortOthers(others), ...self];
}

function isSameSource(entry: VoiceStageEntry, source: VoiceStageSource): boolean {
	return (
		entry.leftAt === null &&
		entry.userId === source.userId &&
		entry.connectionId === source.connectionId &&
		entry.isSelf === source.isSelf &&
		entry.awaiting === source.awaiting &&
		entry.voiceState === source.voiceState
	);
}

function present(source: VoiceStageSource): VoiceStageEntry {
	return {
		key: source.key,
		userId: source.userId,
		connectionId: source.connectionId,
		isSelf: source.isSelf,
		voiceState: source.voiceState,
		awaiting: source.awaiting,
		leftAt: null,
	};
}

export function buildInitialVoiceStageEntries(sources: ReadonlyArray<VoiceStageSource>): Array<VoiceStageEntry> {
	return sources.map(present);
}

export function reconcileVoiceStageEntries(
	previous: ReadonlyArray<VoiceStageEntry>,
	sources: ReadonlyArray<VoiceStageSource>,
	now: number,
): ReadonlyArray<VoiceStageEntry> {
	const byKey = new Map<string, VoiceStageSource>();
	for (const source of sources) byKey.set(source.key, source);
	const previousKeys = new Set(previous.map((entry) => entry.key));
	const arrivals = new Map<string, VoiceStageSource>();
	for (const source of sources) {
		if (!previousKeys.has(source.key) && !source.awaiting && !arrivals.has(source.userId)) {
			arrivals.set(source.userId, source);
		}
	}
	let changed = false;
	const known = new Set<string>();
	const next: Array<VoiceStageEntry> = [];
	for (const entry of previous) {
		known.add(entry.key);
		const arrival =
			entry.awaiting && entry.leftAt === null && !byKey.has(entry.key) ? arrivals.get(entry.userId) : undefined;
		if (arrival !== undefined) {
			arrivals.delete(entry.userId);
			known.add(arrival.key);
			next.push(present(arrival));
			changed = true;
			continue;
		}
		const source = byKey.get(entry.key);
		if (source !== undefined) {
			if (isSameSource(entry, source)) {
				next.push(entry);
			} else {
				next.push(present(source));
				changed = true;
			}
			continue;
		}
		if (entry.leftAt !== null) {
			next.push(entry);
			continue;
		}
		next.push({...entry, leftAt: now});
		changed = true;
	}
	for (const source of sources) {
		if (known.has(source.key)) continue;
		next.push(present(source));
		changed = true;
	}
	return changed ? next : previous;
}

export function pruneVoiceStageEntries(
	entries: ReadonlyArray<VoiceStageEntry>,
	now: number,
	fadeMs: number,
): ReadonlyArray<VoiceStageEntry> {
	if (!entries.some((entry) => entry.leftAt !== null && entry.leftAt + fadeMs <= now)) return entries;
	return entries.filter((entry) => entry.leftAt === null || entry.leftAt + fadeMs > now);
}

export function nextVoiceStagePruneAt(entries: ReadonlyArray<VoiceStageEntry>, fadeMs: number): number | null {
	let next: number | null = null;
	for (const entry of entries) {
		if (entry.leftAt === null) continue;
		const at = entry.leftAt + fadeMs;
		if (next === null || at < next) next = at;
	}
	return next;
}

export function presentVoiceStageEntries(entries: ReadonlyArray<VoiceStageEntry>): Array<VoiceStageEntry> {
	return entries.filter((entry) => entry.leftAt === null);
}

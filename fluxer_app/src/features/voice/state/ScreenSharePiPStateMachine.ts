// SPDX-License-Identifier: AGPL-3.0-or-later

import type {PiPContent} from '@app/features/ui/state/PiP';
import {
	isVoiceIdentityLocallyMuted,
	resolveVoiceSpeakerRanking,
	type VoiceSpeakerRankingSnapshot,
} from '@app/features/voice/components/VoiceParticipantDisplayState';
import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {assign, initialTransition, type SnapshotFrom, setup, transition} from 'xstate';

type VoicePiPTargetSource = 'camera' | 'screen_share';

export type VoicePiPTargetOrigin =
	| 'livekit'
	| 'local-self-state'
	| 'participant-snapshot'
	| 'watched-stream'
	| 'pinned-camera'
	| 'speaker-camera'
	| 'first-camera';

export interface VoicePiPTarget {
	participantIdentity: string;
	userId: string;
	connectionId: string;
	source: VoicePiPTargetSource;
	origin: VoicePiPTargetOrigin;
}

export interface ScreenSharePiPConditions {
	connectedChannelId: string | null;
	connectedGuildId: string | null;
	target: VoicePiPTarget | null;
	selectedChannelId: string | null;
	isMobile: boolean;
	disabledBySetting: boolean;
	disabledBySession: boolean;
	poppedOut: boolean;
}

type ScreenSharePiPClosedReason =
	| 'not-connected-to-voice'
	| 'no-pip-target'
	| 'mobile-layout'
	| 'disabled-by-setting'
	| 'disabled-for-session'
	| 'selected-channel-is-connected-channel'
	| 'popped-out';

export type ScreenSharePiPCommand = {type: 'open'; content: PiPContent} | {type: 'close'};

export type ScreenSharePiPMode =
	| {kind: 'closed'; reason: ScreenSharePiPClosedReason}
	| {kind: 'open'; content: PiPContent};

interface ScreenSharePiPContext {
	mode: ScreenSharePiPMode;
	commands: Array<ScreenSharePiPCommand>;
}

export type ScreenSharePiPEvent = {type: 'conditions.changed'; conditions: ScreenSharePiPConditions};

const INITIAL_MODE: ScreenSharePiPMode = {kind: 'closed', reason: 'not-connected-to-voice'};

export interface VoicePiPCameraCandidate {
	participantIdentity: string;
	userId: string;
	connectionId: string;
	isSpeaking: boolean;
	lastSpokeAt: number | null;
}

interface VoicePiPCameraSnapshot extends VoiceSpeakerRankingSnapshot {
	identity: string;
	isLocal: boolean;
	isCameraEnabled: boolean;
}

interface CollectVoicePiPCameraCandidatesInput {
	channelId: string;
	localConnectionId: string | null;
	participants: Readonly<Record<string, VoicePiPCameraSnapshot | undefined>>;
	connectionVoiceStates: Readonly<Record<string, {readonly channel_id: string | null} | undefined>>;
	localMutes: Readonly<Record<string, boolean>>;
}

export function collectVoicePiPCameraCandidates({
	channelId,
	localConnectionId,
	participants,
	connectionVoiceStates,
	localMutes,
}: CollectVoicePiPCameraCandidatesInput): Array<VoicePiPCameraCandidate> {
	const candidates: Array<VoicePiPCameraCandidate> = [];
	for (const participantIdentity in participants) {
		const snapshot = participants[participantIdentity];
		if (!snapshot?.isCameraEnabled || snapshot.isLocal) continue;
		const parsed = parseVoiceParticipantIdentity(snapshot.identity);
		if (!parsed.userId || !parsed.connectionId) continue;
		if (parsed.connectionId === localConnectionId) continue;
		const voiceState = connectionVoiceStates[parsed.connectionId];
		if (voiceState && voiceState.channel_id !== channelId) continue;
		const ranking = resolveVoiceSpeakerRanking(snapshot, isVoiceIdentityLocallyMuted(localMutes, snapshot.identity));
		candidates.push({
			participantIdentity: snapshot.identity,
			userId: parsed.userId,
			connectionId: parsed.connectionId,
			isSpeaking: ranking.speaking,
			lastSpokeAt: ranking.lastSpokeAt,
		});
	}
	return candidates;
}

function toCameraTarget(candidate: VoicePiPCameraCandidate, origin: VoicePiPTargetOrigin): VoicePiPTarget {
	return {
		participantIdentity: candidate.participantIdentity,
		userId: candidate.userId,
		connectionId: candidate.connectionId,
		source: 'camera',
		origin,
	};
}

function isMoreActiveSpeaker(candidate: VoicePiPCameraCandidate, current: VoicePiPCameraCandidate): boolean {
	if (candidate.isSpeaking !== current.isSpeaking) return candidate.isSpeaking;
	return (candidate.lastSpokeAt ?? 0) > (current.lastSpokeAt ?? 0);
}

export function pickVoicePiPCameraTarget(
	candidates: ReadonlyArray<VoicePiPCameraCandidate>,
	pinnedParticipantIdentity: string | null,
): VoicePiPTarget | null {
	const first = candidates[0];
	if (!first) return null;
	const pinned = candidates.find((candidate) => candidate.participantIdentity === pinnedParticipantIdentity);
	if (pinned) return toCameraTarget(pinned, 'pinned-camera');
	let speaker: VoicePiPCameraCandidate | null = null;
	for (const candidate of candidates) {
		if (!candidate.isSpeaking && candidate.lastSpokeAt == null) continue;
		if (!speaker || isMoreActiveSpeaker(candidate, speaker)) speaker = candidate;
	}
	if (speaker) return toCameraTarget(speaker, 'speaker-camera');
	return toCameraTarget(first, 'first-camera');
}

function buildPiPContent(channelId: string, guildId: string | null, target: VoicePiPTarget): PiPContent {
	return {
		type: target.source === 'screen_share' ? 'stream' : 'camera',
		participantIdentity: target.participantIdentity,
		channelId,
		guildId,
		connectionId: target.connectionId,
		userId: target.userId,
	};
}

function closed(reason: ScreenSharePiPClosedReason): ScreenSharePiPMode {
	return {kind: 'closed', reason};
}

function computeScreenSharePiPMode(conditions: ScreenSharePiPConditions): ScreenSharePiPMode {
	const {connectedChannelId, target} = conditions;
	if (!connectedChannelId) return closed('not-connected-to-voice');
	if (!target) return closed('no-pip-target');
	if (conditions.isMobile) return closed('mobile-layout');
	if (conditions.disabledBySetting) return closed('disabled-by-setting');
	if (conditions.disabledBySession) return closed('disabled-for-session');
	if (conditions.selectedChannelId === connectedChannelId) return closed('selected-channel-is-connected-channel');
	if (conditions.poppedOut) return closed('popped-out');
	return {kind: 'open', content: buildPiPContent(connectedChannelId, conditions.connectedGuildId, target)};
}

function isSamePiPContent(a: PiPContent, b: PiPContent): boolean {
	return (
		a.type === b.type &&
		a.participantIdentity === b.participantIdentity &&
		a.channelId === b.channelId &&
		a.guildId === b.guildId &&
		a.connectionId === b.connectionId &&
		a.userId === b.userId
	);
}

function diffModes(previous: ScreenSharePiPMode, next: ScreenSharePiPMode): Array<ScreenSharePiPCommand> {
	if (previous.kind === 'closed' && next.kind === 'closed') return [];
	if (previous.kind === 'closed' && next.kind === 'open') return [{type: 'open', content: next.content}];
	if (previous.kind === 'open' && next.kind === 'closed') return [{type: 'close'}];
	if (previous.kind === 'open' && next.kind === 'open') {
		if (isSamePiPContent(previous.content, next.content)) return [];
		return [{type: 'open', content: next.content}];
	}
	return [];
}

const screenSharePiPStateMachine = setup({
	types: {} as {
		context: ScreenSharePiPContext;
		events: ScreenSharePiPEvent;
	},
	actions: {
		applyConditions: assign(({context, event}) => {
			if (event.type !== 'conditions.changed') return {};
			const nextMode = computeScreenSharePiPMode(event.conditions);
			return {
				mode: nextMode,
				commands: diffModes(context.mode, nextMode),
			};
		}),
	},
	guards: {
		nextIsOpen: ({context}) => context.mode.kind === 'open',
	},
}).createMachine({
	id: 'screenSharePiP',
	context: {mode: INITIAL_MODE, commands: []},
	initial: 'routing',
	states: {
		routing: {
			always: [{guard: 'nextIsOpen', target: 'open'}, {target: 'closed'}],
		},
		closed: {
			on: {'conditions.changed': {target: 'routing', actions: 'applyConditions'}},
		},
		open: {
			on: {'conditions.changed': {target: 'routing', actions: 'applyConditions'}},
		},
	},
});

export type ScreenSharePiPSnapshot = SnapshotFrom<typeof screenSharePiPStateMachine>;

export function createScreenSharePiPSnapshot(): ScreenSharePiPSnapshot {
	return initialTransition(screenSharePiPStateMachine, undefined)[0];
}

export function transitionScreenSharePiPSnapshot(
	snapshot: ScreenSharePiPSnapshot,
	event: ScreenSharePiPEvent,
): ScreenSharePiPSnapshot {
	return transition(screenSharePiPStateMachine, snapshot, event)[0] as ScreenSharePiPSnapshot;
}

export function selectScreenSharePiPCommands(snapshot: ScreenSharePiPSnapshot): Array<ScreenSharePiPCommand> {
	return snapshot.context.commands;
}

export function selectScreenSharePiPMode(snapshot: ScreenSharePiPSnapshot): ScreenSharePiPMode {
	return snapshot.context.mode;
}

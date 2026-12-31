// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelE2EEStatus} from '@app/features/voice/state/ChannelE2EEStatus';
import {
	type FluxerVoicePrivacySnapshot,
	type FluxerVoicePrivacyStream,
	FluxerVoicePrivacyStreamState,
} from '@fluxer/voice_client/room';

export const VOICE_CALL_CODE_GROUPS = 6;
export const VOICE_PEER_CODE_GROUPS = 9;
const VOICE_CODE_GROUP = /^\d{5}$/;
const VOICE_CODE_PENDING_GROUP = '•••••';

export interface VoiceCodeCells {
	readonly groups: ReadonlyArray<string>;
	readonly pending: boolean;
}

export function voiceCodeCells(code: string | null, groupCount: number): VoiceCodeCells {
	if (code === null) {
		return {groups: Array.from({length: groupCount}, () => VOICE_CODE_PENDING_GROUP), pending: true};
	}
	const groups = code.split(' ');
	if (groups.length !== groupCount || !groups.every((group) => VOICE_CODE_GROUP.test(group))) {
		throw new Error(`Voice code must be ${groupCount} groups of 5 digits`);
	}
	return {groups, pending: false};
}

export function voiceCodeAccessibleLabel(groups: ReadonlyArray<string>): string {
	return groups.join(', ');
}

export const VoicePrivacyCallState = Object.freeze({
	KEYED: 'keyed',
	ALONE: 'alone',
	PENDING: 'pending',
	UNAVAILABLE: 'unavailable',
} as const);

export type VoicePrivacyCallState = (typeof VoicePrivacyCallState)[keyof typeof VoicePrivacyCallState];

export function voicePrivacyCallState(
	snapshot: Pick<FluxerVoicePrivacySnapshot, 'keyed' | 'alone'> | null,
	channelStatus: ChannelE2EEStatus,
): VoicePrivacyCallState {
	if (channelStatus === 'broken') {
		return VoicePrivacyCallState.UNAVAILABLE;
	}
	if (snapshot?.alone === true) {
		return VoicePrivacyCallState.ALONE;
	}
	return snapshot?.keyed === true ? VoicePrivacyCallState.KEYED : VoicePrivacyCallState.PENDING;
}

export const VoicePrivacyStreamCellKind = Object.freeze({
	CODE: 'code',
	SECURING: 'securing',
	NOT_WATCHING: 'notWatching',
	NO_VIEWERS: 'noViewers',
} as const);

export type VoicePrivacyStreamCell =
	| {readonly kind: typeof VoicePrivacyStreamCellKind.CODE; readonly code: string}
	| {readonly kind: Exclude<VoicePrivacyStreamCellKind, typeof VoicePrivacyStreamCellKind.CODE>};

type VoicePrivacyStreamCellKind = (typeof VoicePrivacyStreamCellKind)[keyof typeof VoicePrivacyStreamCellKind];

export function voicePrivacyStreamCell(
	rowState: FluxerVoicePrivacyStreamState,
	own: boolean,
	privacyCode: string | null,
): VoicePrivacyStreamCell {
	if (rowState === FluxerVoicePrivacyStreamState.NOT_WATCHING) {
		return {kind: own ? VoicePrivacyStreamCellKind.NO_VIEWERS : VoicePrivacyStreamCellKind.NOT_WATCHING};
	}
	if (rowState === FluxerVoicePrivacyStreamState.KEYED && privacyCode !== null) {
		return {kind: VoicePrivacyStreamCellKind.CODE, code: privacyCode};
	}
	return {kind: VoicePrivacyStreamCellKind.SECURING};
}

export function voicePrivacyShowsPreviewLine(
	streams: ReadonlyArray<Pick<FluxerVoicePrivacyStream, 'own'>>,
	ownPreviewsDisabled: boolean,
): boolean {
	return streams.some((stream) => !stream.own || !ownPreviewsDisabled);
}

export type VoiceVerificationNote = 'settingUp' | 'rotation' | 'failed' | 'thisCallOnly';

export interface VoiceVerificationModalState {
	readonly note: VoiceVerificationNote;
	readonly verified: boolean;
	readonly canMarkVerified: boolean;
}

interface VoiceVerificationModalInput {
	readonly code: string | null;
	readonly verified: boolean;
	readonly failed: boolean;
	readonly thisCallOnly: boolean;
}

export function voiceVerificationModalState({
	code,
	verified,
	failed,
	thisCallOnly,
}: VoiceVerificationModalInput): VoiceVerificationModalState {
	if (code === null) {
		return {note: 'settingUp', verified, canMarkVerified: false};
	}
	if (verified) {
		return {note: thisCallOnly ? 'thisCallOnly' : 'rotation', verified, canMarkVerified: false};
	}
	return {note: failed ? 'failed' : 'rotation', verified, canMarkVerified: true};
}

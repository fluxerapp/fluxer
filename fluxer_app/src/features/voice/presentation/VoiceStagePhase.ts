// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoicePresentation} from '@app/features/voice/presentation/VoicePresentation';

export type VoiceStageMode = 'lobby' | 'joining' | 'live' | 'frozen';
export type VoiceStageStatus = 'none' | 'connecting' | 'reconnecting' | 'failed';

export interface VoiceStagePhase {
	readonly mode: VoiceStageMode;
	readonly status: VoiceStageStatus;
	readonly isCallTarget: boolean;
	readonly revealed: boolean;
	readonly busy: boolean;
}

export const LOBBY_VOICE_STAGE_PHASE: VoiceStagePhase = Object.freeze({
	mode: 'lobby',
	status: 'none',
	isCallTarget: false,
	revealed: false,
	busy: false,
});

export function selectVoiceStagePhase(
	presentation: VoicePresentation,
	guildId: string | null,
	channelId: string,
): VoiceStagePhase {
	const target = presentation.target;
	if (target === null || target.channelId !== channelId || (target.guildId ?? null) !== guildId) {
		return LOBBY_VOICE_STAGE_PHASE;
	}
	const failed = presentation.phase === 'failed';
	const revealed = presentation.revealed;
	let mode: VoiceStageMode;
	if (failed) mode = revealed ? 'frozen' : 'lobby';
	else mode = revealed ? 'live' : 'joining';
	let status: VoiceStageStatus = 'none';
	if (failed) status = 'failed';
	else if (presentation.showReconnecting) status = 'reconnecting';
	else if (presentation.showConnecting) status = 'connecting';
	return {
		mode,
		status,
		isCallTarget: mode !== 'lobby',
		revealed: mode === 'live',
		busy: status === 'connecting' || status === 'reconnecting',
	};
}

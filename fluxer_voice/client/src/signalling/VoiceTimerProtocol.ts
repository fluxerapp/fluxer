// SPDX-License-Identifier: AGPL-3.0-or-later

export const VoiceTimerCommandKind = Object.freeze({
	ARM: 'arm',
	DISARM: 'disarm',
} as const);

export type VoiceTimerCommand =
	| {
			readonly kind: typeof VoiceTimerCommandKind.ARM;
			readonly id: number;
			readonly delayMs: number;
			readonly repeat: boolean;
	  }
	| {readonly kind: typeof VoiceTimerCommandKind.DISARM; readonly id: number};

export interface VoiceTimerTick {
	readonly id: number;
}

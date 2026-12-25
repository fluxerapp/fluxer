// SPDX-License-Identifier: AGPL-3.0-or-later

export type VoiceMuteWriter =
	| 'user'
	| 'keybind'
	| 'failure_latch'
	| 'gateway_echo'
	| 'stage_promote'
	| 'join_seed'
	| 'defaults'
	| 'reset';

export interface VoiceMuteTraceEntry {
	readonly atMs: number;
	readonly writer: VoiceMuteWriter;
	readonly event: string;
	readonly selfMute: boolean;
	readonly selfDeaf: boolean;
}

export const VOICE_MUTE_TRACE_LIMIT = 32;

export class VoiceMuteTrace {
	private entries: Array<VoiceMuteTraceEntry> = [];
	private readonly now: () => number;

	constructor(now: () => number = Date.now) {
		this.now = now;
	}

	record(writer: VoiceMuteWriter, event: string, state: {selfMute: boolean; selfDeaf: boolean}): void {
		this.entries.push({atMs: this.now(), writer, event, selfMute: state.selfMute, selfDeaf: state.selfDeaf});
		if (this.entries.length > VOICE_MUTE_TRACE_LIMIT) this.entries.shift();
	}

	snapshot(): ReadonlyArray<VoiceMuteTraceEntry> {
		return [...this.entries];
	}
}

export const voiceMuteTrace = new VoiceMuteTrace();

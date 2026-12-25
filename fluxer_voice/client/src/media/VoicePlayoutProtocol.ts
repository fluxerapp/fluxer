// SPDX-License-Identifier: AGPL-3.0-or-later

export const VOICE_PLAYOUT_STREAMS_MAX = 64;

export const VoicePlayoutMessageKind = Object.freeze({
	ADD: 'add',
	ATTACH_DELIVERY: 'attachDelivery',
	CLOCK: 'clock',
	CUT: 'cut',
	DETACH_DELIVERY: 'detachDelivery',
	EDGES: 'edges',
	FRAMES: 'frames',
	GAIN: 'gain',
	MINIMUM_DELAY: 'minimumDelay',
	MODULE: 'module',
	REFERENCE: 'reference',
	REFERENCE_FRAME: 'referenceFrame',
	REFERENCE_RECYCLE: 'referenceRecycle',
	REMOVE: 'remove',
	STATS: 'stats',
	STATS_REQUEST: 'statsRequest',
} as const);

export type VoicePlayoutMessageKind = (typeof VoicePlayoutMessageKind)[keyof typeof VoicePlayoutMessageKind];

export interface VoicePlayoutSpeakingEdge {
	readonly stream: number;
	readonly speaking: boolean;
}

export interface VoicePlayoutClock {
	now(): number;
	readonly timeOrigin: number;
}

export const performanceClock: VoicePlayoutClock = {
	now: () => performance.now(),
	get timeOrigin() {
		return performance.timeOrigin;
	},
};

export function readSpeakingEdges(message: unknown): ReadonlyArray<VoicePlayoutSpeakingEdge> {
	if (message == null || typeof message !== 'object') {
		return [];
	}
	const data = message as {readonly type?: unknown; readonly edges?: unknown};
	if (data.type !== VoicePlayoutMessageKind.EDGES || !(data.edges instanceof Uint32Array)) {
		return [];
	}
	const edges: Array<VoicePlayoutSpeakingEdge> = [];
	for (let index = 0; index + 1 < data.edges.length; index += 2) {
		edges.push({stream: data.edges[index] ?? 0, speaking: data.edges[index + 1] === 1});
	}
	return edges;
}

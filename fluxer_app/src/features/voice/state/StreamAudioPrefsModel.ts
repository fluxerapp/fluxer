// SPDX-License-Identifier: AGPL-3.0-or-later

export interface StreamAudioPref {
	readonly volume: number;
	readonly muted: boolean;
}

export const DEFAULT_STREAM_AUDIO_PREF: StreamAudioPref = Object.freeze({volume: 100, muted: false});

export function resolveStreamAudioPref(
	byStream: Readonly<Record<string, StreamAudioPref>>,
	byUser: Readonly<Record<string, StreamAudioPref>>,
	streamKey: string | null,
	userId: string | null,
): StreamAudioPref {
	const stream = streamKey ? byStream[streamKey] : undefined;
	if (stream) return stream;
	const user = userId ? byUser[userId] : undefined;
	return user ?? DEFAULT_STREAM_AUDIO_PREF;
}

export function streamAudioPrefWithVolume(current: StreamAudioPref, volume: number): StreamAudioPref {
	return {volume, muted: current.muted && volume === 0};
}

export function streamAudioPrefWithMute(current: StreamAudioPref, muted: boolean): StreamAudioPref {
	return {volume: current.volume, muted};
}

export function sameStreamAudioPref(left: StreamAudioPref | undefined, right: StreamAudioPref): boolean {
	return left !== undefined && left.volume === right.volume && left.muted === right.muted;
}

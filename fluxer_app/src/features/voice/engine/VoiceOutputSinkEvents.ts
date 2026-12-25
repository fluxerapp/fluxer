// SPDX-License-Identifier: AGPL-3.0-or-later

export interface VoiceOutputSinkListener {
	readonly rejected: (deviceId: string) => void;
	readonly applied: (deviceId: string) => void;
}

const sinkListeners = new Set<VoiceOutputSinkListener>();

export function watchVoiceOutputSink(listener: VoiceOutputSinkListener): () => void {
	sinkListeners.add(listener);
	return () => sinkListeners.delete(listener);
}

export function reportVoiceOutputSink(deviceId: string, rejected: boolean): void {
	for (const listener of sinkListeners) {
		if (rejected) listener.rejected(deviceId);
		else listener.applied(deviceId);
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

export type MicrophoneAcquireSource = 'voice' | 'voiceMessage' | 'nativeCapture';

export interface MicrophoneAcquireFailure {
	readonly source: MicrophoneAcquireSource;
	readonly name: string;
	readonly atMs: number;
}

let lastFailure: MicrophoneAcquireFailure | null = null;

function errorName(error: unknown): string {
	if (typeof error === 'string') return error;
	if (error instanceof Error || (typeof DOMException !== 'undefined' && error instanceof DOMException)) {
		return error.name;
	}
	return typeof error;
}

export function recordMicrophoneAcquireFailure(source: MicrophoneAcquireSource, error: unknown): void {
	lastFailure = {source, name: errorName(error), atMs: Date.now()};
}

export function lastMicrophoneAcquireFailure(): MicrophoneAcquireFailure | null {
	return lastFailure;
}

// SPDX-License-Identifier: AGPL-3.0-or-later

const POLL_INTERVAL_MS = 15_000;

let active = false;
let enabledNow = false;
const listeners = new Set<() => void>();

export function fluxerVoiceActive(): boolean {
	return active;
}

export function fluxerVoiceEnabledNow(): boolean {
	return enabledNow;
}

export function noteFluxerVoiceEnabled(enabled: boolean): void {
	enabledNow = enabled;
	if (!enabled || active) return;
	active = true;
	for (const listener of [...listeners]) listener();
}

export function onFluxerVoiceActive(listener: () => void): () => void {
	if (active) {
		listener();
		return () => {};
	}
	listeners.add(listener);
	return () => listeners.delete(listener);
}

export function watchFluxerVoiceActivation(
	readEnabled: () => Promise<boolean>,
	onError: (error: unknown) => void,
): () => void {
	const poll = () => {
		readEnabled().then(noteFluxerVoiceEnabled, onError);
	};
	let timer: NodeJS.Timeout | null = setInterval(poll, POLL_INTERVAL_MS);
	timer.unref();
	poll();
	return () => {
		if (timer !== null) clearInterval(timer);
		timer = null;
	};
}

export function shutdownFluxerVoiceActivation(): void {
	active = false;
	enabledNow = false;
	listeners.clear();
}

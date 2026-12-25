// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceMediaGraphSnapshot} from '@app/features/voice/engine/VoiceMediaGraph';

interface VoiceCallPowerHost {
	acquireCallPriority?(): void;
	releaseCallPriority?(): void;
	acquireViewerDisplayAwake?(): void;
	releaseViewerDisplayAwake?(): void;
}

interface ScreenWakeLockSentinelLike {
	release(): Promise<void>;
	addEventListener(type: 'release', listener: () => void): void;
}

export interface ScreenWakeLockLike {
	request(type: 'screen'): Promise<ScreenWakeLockSentinelLike>;
}

interface VoiceViewerWakeLockPorts {
	host: () => VoiceCallPowerHost | null;
	wakeLock: () => ScreenWakeLockLike | null;
	onError?: (error: unknown) => void;
}

function isWatchingCallVideo(snapshot: VoiceMediaGraphSnapshot): boolean {
	if (snapshot.watchIntent.viewerStreamKeys.length > 0) return true;
	for (const entry of snapshot.subscriptionsByKey.values()) {
		if (entry.source === 'camera' && entry.enabled && entry.isIntersecting && entry.publicationAvailable) return true;
	}
	return false;
}

export function viewerWantsDisplayAwake(
	inCall: boolean,
	snapshot: VoiceMediaGraphSnapshot,
	visibilityState: DocumentVisibilityState,
): boolean {
	return inCall && visibilityState === 'visible' && isWatchingCallVideo(snapshot);
}

export class VoiceCallPriorityHold {
	private readonly host: () => VoiceCallPowerHost | null;
	private held = false;

	constructor(host: () => VoiceCallPowerHost | null) {
		this.host = host;
	}

	set(active: boolean): void {
		if (active === this.held) return;
		const host = this.host();
		if (active) {
			if (!host?.acquireCallPriority) return;
			host.acquireCallPriority();
			this.held = true;
			return;
		}
		this.held = false;
		host?.releaseCallPriority?.();
	}
}

export class VoiceViewerWakeLock {
	private wanted = false;
	private desktopHeld = false;
	private sentinel: ScreenWakeLockSentinelLike | null = null;
	private requesting = false;
	private readonly ports: VoiceViewerWakeLockPorts;

	constructor(ports: VoiceViewerWakeLockPorts) {
		this.ports = ports;
	}

	get held(): boolean {
		return this.desktopHeld || this.sentinel !== null;
	}

	update(wanted: boolean): void {
		if (wanted === this.wanted) {
			if (wanted && !this.held && !this.requesting) this.acquire();
			return;
		}
		this.wanted = wanted;
		if (wanted) {
			this.acquire();
		} else {
			this.release();
		}
	}

	dispose(): void {
		this.update(false);
	}

	private acquire(): void {
		const host = this.ports.host();
		if (host) {
			if (!host.acquireViewerDisplayAwake || this.desktopHeld) return;
			host.acquireViewerDisplayAwake();
			this.desktopHeld = true;
			return;
		}
		const wakeLock = this.ports.wakeLock();
		if (!wakeLock) return;
		this.requesting = true;
		let request: Promise<ScreenWakeLockSentinelLike>;
		try {
			request = wakeLock.request('screen');
		} catch (error) {
			this.requesting = false;
			this.ports.onError?.(error);
			return;
		}
		request.then(
			(sentinel) => {
				this.requesting = false;
				if (!this.wanted || this.sentinel !== null) {
					this.releaseSentinel(sentinel);
					return;
				}
				this.sentinel = sentinel;
				sentinel.addEventListener('release', () => {
					if (this.sentinel === sentinel) this.sentinel = null;
				});
			},
			(error: unknown) => {
				this.requesting = false;
				this.ports.onError?.(error);
			},
		);
	}

	private release(): void {
		if (this.desktopHeld) {
			this.desktopHeld = false;
			this.ports.host()?.releaseViewerDisplayAwake?.();
		}
		const sentinel = this.sentinel;
		this.sentinel = null;
		if (sentinel) this.releaseSentinel(sentinel);
	}

	private releaseSentinel(sentinel: ScreenWakeLockSentinelLike): void {
		sentinel.release().catch((error: unknown) => this.ports.onError?.(error));
	}
}

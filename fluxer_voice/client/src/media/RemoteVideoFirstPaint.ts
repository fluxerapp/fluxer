// SPDX-License-Identifier: AGPL-3.0-or-later

export interface RemoteVideoFirstPaint {
	readonly painted: boolean;
	subscribe(listener: () => void): () => void;
}

export interface RemoteVideoFirstPaintSource {
	markPainted(): void;
	release(): void;
}

class RemoteVideoFirstPaintState implements RemoteVideoFirstPaint, RemoteVideoFirstPaintSource {
	private readonly listeners = new Set<() => void>();
	private paintedValue = false;

	get painted(): boolean {
		return this.paintedValue;
	}

	subscribe(listener: () => void): () => void {
		this.listeners.add(listener);
		return () => {
			this.listeners.delete(listener);
		};
	}

	markPainted(): void {
		if (this.paintedValue) {
			return;
		}
		this.paintedValue = true;
		for (const listener of Array.from(this.listeners)) {
			listener();
		}
	}

	release(): void {
		this.listeners.clear();
	}
}

const firstPaints = new WeakMap<MediaStreamTrack, RemoteVideoFirstPaintState>();

export function registerRemoteVideoFirstPaint(track: MediaStreamTrack): RemoteVideoFirstPaintSource {
	if (firstPaints.has(track)) {
		throw new Error('Remote video track already has a first paint source');
	}
	const state = new RemoteVideoFirstPaintState();
	firstPaints.set(track, state);
	return state;
}

export function remoteVideoFirstPaint(track: MediaStreamTrack): RemoteVideoFirstPaint | null {
	return firstPaints.get(track) ?? null;
}

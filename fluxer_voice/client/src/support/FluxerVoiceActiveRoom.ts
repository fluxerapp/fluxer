// SPDX-License-Identifier: AGPL-3.0-or-later

export interface FluxerVoiceActiveRoomSource<R> {
	readonly room: R | null;
	readonly connected: boolean;
	readonly connecting: boolean;
	subscribe(listener: () => void): () => void;
	isLiveConnectionAttempt(attemptId: number): boolean;
}

export function whenRoomActive<R>(
	source: FluxerVoiceActiveRoomSource<R>,
	room: R,
	attemptId: number,
): Promise<boolean> {
	return new Promise((resolve) => {
		const settled = (): boolean => {
			if (source.room === room) {
				resolve(true);
				return true;
			}
			if (
				!source.isLiveConnectionAttempt(attemptId) ||
				source.room !== null ||
				(!source.connected && !source.connecting)
			) {
				resolve(false);
				return true;
			}
			return false;
		};
		if (settled()) return;
		const stop = source.subscribe(() => {
			if (settled()) stop();
		});
	});
}

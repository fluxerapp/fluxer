// SPDX-License-Identifier: AGPL-3.0-or-later

const VOICE_CONNECTION_LOCK_PREFIX = 'fluxer.voice.connection:';

export function voiceConnectionLockName(connectionId: string): string {
	return `${VOICE_CONNECTION_LOCK_PREFIX}${connectionId}`;
}

function lockManager(): LockManager | null {
	if (typeof navigator === 'undefined') return null;
	return navigator.locks ?? null;
}

export function holdVoiceConnectionLock(connectionId: string): () => void {
	const locks = lockManager();
	if (locks === null) return () => {};
	const abort = new AbortController();
	let release = () => {};
	const released = new Promise<void>((resolve) => {
		release = resolve;
	});
	locks.request(voiceConnectionLockName(connectionId), {signal: abort.signal}, () => released).catch(() => {});
	return () => {
		abort.abort();
		release();
	};
}

export async function isVoiceConnectionLockHeld(connectionId: string): Promise<boolean> {
	const locks = lockManager();
	if (locks === null) return true;
	const name = voiceConnectionLockName(connectionId);
	try {
		const {held = [], pending = []} = await locks.query();
		return held.some((lock) => lock.name === name) || pending.some((lock) => lock.name === name);
	} catch {
		return true;
	}
}

export async function resolveOwnStaleConnectionId(connectionId: string | null | undefined): Promise<string | null> {
	if (connectionId == null) return null;
	return (await isVoiceConnectionLockHeld(connectionId)) ? null : connectionId;
}

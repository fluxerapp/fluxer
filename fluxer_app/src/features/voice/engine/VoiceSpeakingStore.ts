// SPDX-License-Identifier: AGPL-3.0-or-later

import {Store, type StoreListener, useStoreVersion} from '@app/features/voice/engine/Store';
import {useCallback, useSyncExternalStore} from 'react';

class VoiceSpeakingStore extends Store {
	private readonly identityVersions = new Map<string, number>();
	private readonly identityListeners = new Map<string, Set<StoreListener>>();
	private identitySequence = 0;

	publish(identities: ReadonlySet<string>): void {
		if (identities.size === 0) return;
		const notified: Array<StoreListener> = [];
		for (const identity of identities) {
			this.identitySequence += 1;
			this.identityVersions.set(identity, this.identitySequence);
			const listeners = this.identityListeners.get(identity);
			if (listeners !== undefined) notified.push(...listeners);
		}
		for (const listener of notified) listener();
		this.update(() => {});
	}

	retainIdentities(present: ReadonlySet<string>): void {
		const notified: Array<StoreListener> = [];
		for (const identity of [...this.identityVersions.keys()]) {
			if (present.has(identity)) continue;
			this.identityVersions.delete(identity);
			const listeners = this.identityListeners.get(identity);
			if (listeners !== undefined) notified.push(...listeners);
		}
		for (const listener of notified) listener();
	}

	subscribeIdentity(identity: string, listener: StoreListener): () => void {
		let listeners = this.identityListeners.get(identity);
		if (listeners === undefined) {
			listeners = new Set();
			this.identityListeners.set(identity, listeners);
		}
		listeners.add(listener);
		return () => {
			const current = this.identityListeners.get(identity);
			if (current === undefined) return;
			current.delete(listener);
			if (current.size === 0) this.identityListeners.delete(identity);
		};
	}

	getIdentityVersion(identity: string): number {
		return this.identityVersions.get(identity) ?? 0;
	}
}

const instance = new VoiceSpeakingStore();

export function useVoiceSpeakingVersion(enabled = true): number {
	return useStoreVersion(instance, enabled);
}

export function useVoiceParticipantSpeakingVersion(identity: string | null): number {
	const subscribe = useCallback(
		(listener: StoreListener) => (identity === null ? () => {} : instance.subscribeIdentity(identity, listener)),
		[identity],
	);
	const getSnapshot = useCallback(() => (identity === null ? 0 : instance.getIdentityVersion(identity)), [identity]);
	return useSyncExternalStore(subscribe, getSnapshot, getSnapshot);
}

export default instance;

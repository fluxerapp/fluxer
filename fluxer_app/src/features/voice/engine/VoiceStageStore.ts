// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	buildInitialVoiceStageEntries,
	nextVoiceStagePruneAt,
	orderInitialVoiceStageSources,
	pruneVoiceStageEntries,
	reconcileVoiceStageEntries,
	type VoiceStage,
	type VoiceStageSource,
} from '@app/features/voice/engine/VoiceStageModel';

export interface VoiceStageStoreHost {
	readSources(guildId: string | null, channelId: string): Array<VoiceStageSource>;
	isFrozen(guildId: string | null, channelId: string): boolean;
	sortOthers(
		others: ReadonlyArray<VoiceStageSource>,
		guildId: string | null,
		channelId: string,
	): Array<VoiceStageSource>;
	observe(read: () => unknown, onChange: () => void): () => void;
	now(): number;
	fadeMs(): number;
	requestFrame(callback: () => void): unknown;
	cancelFrame(handle: unknown): void;
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
}

export class VoiceStageStore {
	private stage: VoiceStage | null = null;
	private readonly listeners = new Set<() => void>();
	private stopObserving: (() => void) | null = null;
	private frame: unknown = null;
	private pruneTimer: unknown = null;

	constructor(
		private readonly host: VoiceStageStoreHost,
		readonly guildId: string | null,
		readonly channelId: string,
		private readonly onActive: (store: VoiceStageStore) => void,
		private readonly onIdle: (store: VoiceStageStore) => void,
	) {}

	getSnapshot = (): VoiceStage => {
		if (this.stage === null) {
			const sources = this.host.readSources(this.guildId, this.channelId);
			const ordered = orderInitialVoiceStageSources(sources, (others) =>
				this.host.sortOthers(others, this.guildId, this.channelId),
			);
			this.stage = {
				guildId: this.guildId,
				channelId: this.channelId,
				entries: buildInitialVoiceStageEntries(ordered),
			};
		}
		return this.stage;
	};

	subscribe = (listener: () => void): (() => void) => {
		this.listeners.add(listener);
		if (this.listeners.size === 1) {
			this.onActive(this);
			this.start();
		}
		return () => {
			this.listeners.delete(listener);
			if (this.listeners.size === 0) this.stop();
		};
	};

	get observed(): boolean {
		return this.listeners.size > 0;
	}

	private start(): void {
		this.getSnapshot();
		this.stopObserving = this.host.observe(
			() => [this.host.readSources(this.guildId, this.channelId), this.host.isFrozen(this.guildId, this.channelId)],
			() => this.scheduleApply(),
		);
		this.apply();
	}

	private stop(): void {
		this.stopObserving?.();
		this.stopObserving = null;
		if (this.frame !== null) this.host.cancelFrame(this.frame);
		this.frame = null;
		this.clearPruneTimer();
		this.onIdle(this);
	}

	private scheduleApply(): void {
		if (this.frame !== null || !this.observed) return;
		this.frame = this.host.requestFrame(() => {
			this.frame = null;
			this.apply();
		});
	}

	private apply(): void {
		if (!this.observed) return;
		const current = this.getSnapshot();
		if (this.host.isFrozen(this.guildId, this.channelId)) return;
		const now = this.host.now();
		const fadeMs = this.host.fadeMs();
		const reconciled = reconcileVoiceStageEntries(
			current.entries,
			this.host.readSources(this.guildId, this.channelId),
			now,
		);
		const entries = pruneVoiceStageEntries(reconciled, now, fadeMs);
		this.schedulePrune(entries, fadeMs, now);
		if (entries === current.entries) return;
		this.stage = {guildId: this.guildId, channelId: this.channelId, entries};
		for (const listener of [...this.listeners]) listener();
	}

	private schedulePrune(entries: VoiceStage['entries'], fadeMs: number, now: number): void {
		this.clearPruneTimer();
		const at = nextVoiceStagePruneAt(entries, fadeMs);
		if (at === null) return;
		this.pruneTimer = this.host.setTimeout(
			() => {
				this.pruneTimer = null;
				this.apply();
			},
			Math.max(0, at - now),
		);
	}

	private clearPruneTimer(): void {
		if (this.pruneTimer === null) return;
		this.host.clearTimeout(this.pruneTimer);
		this.pruneTimer = null;
	}
}

export class VoiceStageRegistry {
	private readonly stores = new Map<string, VoiceStageStore>();

	constructor(private readonly host: VoiceStageStoreHost) {}

	get(guildId: string | null, channelId: string): VoiceStageStore {
		const key = voiceStageRegistryKey(guildId, channelId);
		let store = this.stores.get(key);
		if (store === undefined) {
			store = new VoiceStageStore(
				this.host,
				guildId,
				channelId,
				(active) => this.adopt(key, active),
				(idle) => this.releaseWhenUnobserved(key, idle),
			);
			this.stores.set(key, store);
			this.releaseWhenUnobserved(key, store);
		}
		return store;
	}

	private adopt(key: string, store: VoiceStageStore): void {
		const current = this.stores.get(key);
		if (current === undefined || (current !== store && !current.observed)) this.stores.set(key, store);
	}

	private releaseWhenUnobserved(key: string, store: VoiceStageStore): void {
		this.host.setTimeout(() => {
			if (!store.observed && this.stores.get(key) === store) this.stores.delete(key);
		}, 0);
	}
}

function voiceStageRegistryKey(guildId: string | null, channelId: string): string {
	return `${guildId ?? ''}:${channelId}`;
}

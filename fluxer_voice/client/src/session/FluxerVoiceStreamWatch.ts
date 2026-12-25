// SPDX-License-Identifier: AGPL-3.0-or-later

import {FluxerVoicePrivacyStreamState} from '../e2ee/FluxerVoicePrivacy';
import type {ParticipantKey} from '../protocol/MediaEngineTypes';

export interface FluxerVoiceStreamViewerState {
	readonly connection_id: string;
	readonly viewer_stream_keys?: ReadonlyArray<string> | null;
}

export function fluxerVoiceStreamHasViewers(
	voiceStates: Iterable<FluxerVoiceStreamViewerState>,
	streamKey: string,
	publisherConnectionId: string,
): boolean {
	for (const voiceState of voiceStates) {
		if (
			voiceState.connection_id !== publisherConnectionId &&
			voiceState.viewer_stream_keys?.includes(streamKey) === true
		) {
			return true;
		}
	}
	return false;
}

export function fluxerVoiceStreamRowState(
	state: FluxerVoicePrivacyStreamState,
	own: boolean,
	hasViewers: boolean,
): FluxerVoicePrivacyStreamState {
	if (!own) {
		return state;
	}
	if (!hasViewers) {
		return FluxerVoicePrivacyStreamState.NOT_WATCHING;
	}
	return state === FluxerVoicePrivacyStreamState.NOT_WATCHING ? FluxerVoicePrivacyStreamState.SECURING : state;
}

export const FluxerVoiceStreamWatchState = Object.freeze({
	IDLE: 'idle',
	SECURING: 'securing',
	KEYED: 'keyed',
} as const);

export type FluxerVoiceStreamWatchState =
	(typeof FluxerVoiceStreamWatchState)[keyof typeof FluxerVoiceStreamWatchState];

export const FluxerVoiceStreamWatchEndReason = Object.freeze({
	SECURE_FAILED: 'secure_failed',
	STREAM_ENDED: 'stream_ended',
} as const);

export type FluxerVoiceStreamWatchEndReason =
	(typeof FluxerVoiceStreamWatchEndReason)[keyof typeof FluxerVoiceStreamWatchEndReason];

export interface FluxerVoiceStreamConnection {
	readonly endpoint: string;
	readonly token: string;
	readonly daveGroupId: string;
	readonly grantReceivedAt: number | null;
}

export interface FluxerVoiceStreamTarget {
	readonly streamKey: string;
	readonly watchKey: string | null;
	readonly owner: ParticipantKey;
	readonly own: boolean;
	readonly connection: FluxerVoiceStreamConnection | null;
}

export interface FluxerVoiceStreamWatchOptions {
	readonly readViewerStreamKeys: () => ReadonlyArray<string>;
	readonly writeViewerStreamKeys: (keys: ReadonlyArray<string>) => void;
	readonly endWatch: (watchKey: string, reason: FluxerVoiceStreamWatchEndReason) => void;
	readonly targets: () => ReadonlyArray<FluxerVoiceStreamTarget>;
	readonly subscribeTargets: (listener: () => void) => () => void;
	readonly pingStream: (streamKey: string) => void;
}

export class FluxerVoiceStreamWatch {
	private readonly listeners = new Set<() => void>();
	private readonly links = new Map<string, FluxerVoiceStreamWatchState>();

	constructor(private readonly options: FluxerVoiceStreamWatchOptions) {}

	get keys(): ReadonlyArray<string> {
		return this.options.readViewerStreamKeys();
	}

	setWatchedStreamKeys(keys: ReadonlyArray<string>): void {
		this.options.writeViewerStreamKeys([...keys]);
		this.notify();
	}

	current(): ReadonlyArray<FluxerVoiceStreamTarget> {
		const watched = this.watchedKeys();
		return this.options.targets().filter((target) => this.linked(target, watched));
	}

	listed(): ReadonlyArray<FluxerVoiceStreamTarget> {
		const watched = this.watchedKeys();
		return this.options
			.targets()
			.map((target) => (this.linked(target, watched) ? target : {...target, connection: null}));
	}

	subscribe(listener: () => void): () => void {
		this.listeners.add(listener);
		const unsubscribeTargets = this.options.subscribeTargets(listener);
		return () => {
			this.listeners.delete(listener);
			unsubscribeTargets();
		};
	}

	linkState(streamKey: string, state: FluxerVoiceStreamWatchState): void {
		if (state === FluxerVoiceStreamWatchState.IDLE) {
			if (!this.links.delete(streamKey)) {
				return;
			}
		} else if (this.links.get(streamKey) === state) {
			return;
		} else {
			this.links.set(streamKey, state);
		}
		this.notify();
	}

	watchEnded(streamKey: string, reason: FluxerVoiceStreamWatchEndReason): void {
		const target = this.options.targets().find((candidate) => candidate.streamKey === streamKey);
		if (target?.watchKey != null && !target.own && this.keys.includes(target.watchKey)) {
			this.options.endWatch(target.watchKey, reason);
		}
	}

	relocate(streamKey: string): void {
		this.options.pingStream(streamKey);
	}

	streamWatchState(watchKey: string): FluxerVoiceStreamWatchState {
		if (!this.keys.includes(watchKey)) {
			return FluxerVoiceStreamWatchState.IDLE;
		}
		const target = this.options.targets().find((candidate) => candidate.watchKey === watchKey);
		if (target == null) {
			return FluxerVoiceStreamWatchState.IDLE;
		}
		return this.links.get(target.streamKey) ?? FluxerVoiceStreamWatchState.SECURING;
	}

	private watchedKeys(): ReadonlySet<string> {
		return new Set(this.keys);
	}

	private linked(target: FluxerVoiceStreamTarget, watched: ReadonlySet<string>): boolean {
		return target.own || (target.watchKey != null && watched.has(target.watchKey));
	}

	private notify(): void {
		for (const listener of this.listeners) {
			listener();
		}
	}
}

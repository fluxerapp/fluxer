// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ClientCoreAssets} from './core/ClientCoreBinding';
import {
	type MediaPumpChannel,
	type MediaPumpChannelMessage,
	MediaPumpCommandKind,
	MediaPumpEventKind,
	postPumpCommand,
} from './MediaPumpProtocol';

export const MediaWorkerPrewarmState = Object.freeze({
	EMPTY: 'empty',
	LOADING: 'loading',
	READY: 'ready',
} as const);

export type MediaWorkerPrewarmState = (typeof MediaWorkerPrewarmState)[keyof typeof MediaWorkerPrewarmState];

interface Spare {
	readonly channel: MediaPumpChannel;
	readonly assets: ClientCoreAssets;
	deepFilter: boolean;
	readonly onMessage: (event: MediaPumpChannelMessage) => void;
	readonly onError: () => void;
	ready: boolean;
}

function sameAssets(left: ClientCoreAssets, right: ClientCoreAssets): boolean {
	return (
		left.libfluxvoiceUrl === right.libfluxvoiceUrl &&
		left.libdaveUrl === right.libdaveUrl &&
		left.deepFilterModelUrl === right.deepFilterModelUrl
	);
}

function requestDeepFilter(channel: MediaPumpChannel, assets: ClientCoreAssets): void {
	postPumpCommand(channel, {kind: MediaPumpCommandKind.PREWARM, assets, deepFilter: true});
}

export class MediaWorkerPrewarm {
	private spare: Spare | null = null;

	constructor(private readonly createChannel: () => MediaPumpChannel) {}

	get state(): MediaWorkerPrewarmState {
		const spare = this.spare;
		if (spare == null) {
			return MediaWorkerPrewarmState.EMPTY;
		}
		return spare.ready ? MediaWorkerPrewarmState.READY : MediaWorkerPrewarmState.LOADING;
	}

	prewarm(assets: ClientCoreAssets, deepFilter: boolean): void {
		const current = this.spare;
		if (current != null && sameAssets(current.assets, assets)) {
			if (deepFilter && !current.deepFilter) {
				current.deepFilter = true;
				requestDeepFilter(current.channel, assets);
			}
			return;
		}
		this.cancel();
		const channel = this.createChannel();
		const spare: Spare = {
			channel,
			assets,
			deepFilter,
			ready: false,
			onMessage: (event) => {
				if (event.data.kind !== MediaPumpEventKind.PREWARMED || this.spare !== spare) {
					return;
				}
				if (event.data.ok) {
					spare.ready = true;
					return;
				}
				this.cancel();
			},
			onError: () => {
				if (this.spare === spare) {
					this.cancel();
				}
			},
		};
		channel.addEventListener('message', spare.onMessage);
		channel.addEventListener('error', spare.onError);
		this.spare = spare;
		try {
			postPumpCommand(channel, {kind: MediaPumpCommandKind.PREWARM, assets, deepFilter});
		} catch {
			this.cancel();
		}
	}

	take(assets: ClientCoreAssets, deepFilter: boolean): MediaPumpChannel | null {
		const spare = this.detach();
		if (spare == null) {
			return null;
		}
		if (!sameAssets(spare.assets, assets)) {
			spare.channel.terminate();
			return null;
		}
		if (deepFilter && !spare.deepFilter) {
			requestDeepFilter(spare.channel, assets);
		}
		return spare.channel;
	}

	takeOrCreate(assets: ClientCoreAssets, deepFilter: boolean): MediaPumpChannel {
		const spare = this.take(assets, deepFilter);
		if (spare != null) {
			return spare;
		}
		const channel = this.createChannel();
		if (deepFilter) {
			requestDeepFilter(channel, assets);
		}
		return channel;
	}

	cancel(): void {
		this.detach()?.channel.terminate();
	}

	private detach(): Spare | null {
		const spare = this.spare;
		this.spare = null;
		if (spare != null) {
			spare.channel.removeEventListener('message', spare.onMessage);
			spare.channel.removeEventListener('error', spare.onError);
		}
		return spare;
	}
}

export function createMediaWorker(): MediaPumpChannel {
	return new Worker(new URL(/* webpackChunkName: "fluxer-voice-media.worker" */ './worker.ts', import.meta.url), {
		type: 'module',
	});
}

export const mediaWorkerPrewarm = new MediaWorkerPrewarm(createMediaWorker);

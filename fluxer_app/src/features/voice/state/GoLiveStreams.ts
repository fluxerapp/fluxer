// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {Store, useStoreVersion} from '@app/features/voice/engine/Store';
import {type GoLiveStreamKeyParts, parseGoLiveStreamKey} from '@app/features/voice/state/GoLiveStreamKeys';

export interface StreamPayload {
	stream_key: string;
	rtc_server_id?: string;
	rtc_channel_id?: string;
	region: string;
	viewer_ids: ReadonlyArray<string>;
	paused: boolean;
}

export interface StreamServerUpdatePayload {
	token: string;
	stream_key: string;
	guild_id?: string | null;
	endpoint: string | null;
}

export type StreamDeleteReason =
	| 'user_requested'
	| 'stream_ended'
	| 'stream_full'
	| 'unauthorized'
	| 'safety_guild_rate_limited'
	| 'parse_failed'
	| 'invalid_channel';

export interface StreamDeletePayload {
	stream_key: string;
	reason: StreamDeleteReason;
	unavailable?: boolean;
}

export interface GoLiveStream extends GoLiveStreamKeyParts {
	streamKey: string;
	rtcServerId: string | null;
	rtcChannelId: string | null;
	region: string;
	viewerIds: ReadonlyArray<string>;
	paused: boolean;
	server: {token: string; endpoint: string | null; receivedAt: number} | null;
}

export interface GoLiveEnded {
	streamKey: string;
	reason: StreamDeleteReason;
	unavailable: boolean;
}

class GoLiveStreams extends Store {
	private streams = new Map<string, GoLiveStream>();
	private ended: GoLiveEnded | null = null;

	get(streamKey: string): GoLiveStream | null {
		return this.streams.get(streamKey) ?? null;
	}

	all(): ReadonlyArray<GoLiveStream> {
		return [...this.streams.values()];
	}

	lastEnded(): GoLiveEnded | null {
		return this.ended;
	}

	handleCreate(payload: StreamPayload): void {
		const parts = parseGoLiveStreamKey(payload.stream_key);
		if (parts === null) return;
		this.update(() => {
			const previous = this.streams.get(payload.stream_key);
			this.streams.set(payload.stream_key, {
				...parts,
				streamKey: payload.stream_key,
				rtcServerId: payload.rtc_server_id ?? previous?.rtcServerId ?? null,
				rtcChannelId: payload.rtc_channel_id ?? previous?.rtcChannelId ?? null,
				region: payload.region,
				viewerIds: [...payload.viewer_ids],
				paused: payload.paused,
				server: previous?.server ?? null,
			});
		});
	}

	handleUpdate(payload: StreamPayload): void {
		const previous = this.streams.get(payload.stream_key);
		if (previous === undefined) return;
		this.update(() => {
			this.streams.set(payload.stream_key, {
				...previous,
				region: payload.region,
				viewerIds: [...payload.viewer_ids],
				paused: payload.paused,
			});
		});
	}

	handleServerUpdate(payload: StreamServerUpdatePayload): void {
		const previous = this.streams.get(payload.stream_key);
		if (previous === undefined) return;
		this.update(() => {
			this.streams.set(payload.stream_key, {
				...previous,
				server: {
					token: payload.token,
					endpoint: payload.endpoint,
					receivedAt: previous.server?.token === payload.token ? previous.server.receivedAt : Date.now(),
				},
			});
		});
	}

	handleDelete(payload: StreamDeletePayload): void {
		this.update(() => {
			this.streams.delete(payload.stream_key);
			this.ended = {
				streamKey: payload.stream_key,
				reason: payload.reason,
				unavailable: payload.unavailable === true,
			};
		});
	}

	reset(): void {
		this.update(() => {
			this.streams.clear();
			this.ended = null;
		});
	}
}

const goLiveStreams = new GoLiveStreams();

ResettableStates.register(goLiveStreams, () => goLiveStreams.reset());

export function useGoLiveStreamsVersion(): number {
	return useStoreVersion(goLiveStreams);
}

export default goLiveStreams;

// SPDX-License-Identifier: AGPL-3.0-or-later

import {FLUXER_VOICE_REJOIN_WINDOW_MS} from './FluxerVoiceRejoin';

export const FLUXER_VOICE_WATCH_HOLD_MS = FLUXER_VOICE_REJOIN_WINDOW_MS;

export interface FluxerVoiceStreamOwner {
	readonly guildId: string | null;
	readonly channelId: string;
	readonly userId: string;
	readonly connectionId: string;
	readonly pinned: boolean;
}

export interface FluxerVoiceChannelStream {
	readonly userId: string;
	readonly connectionId: string;
	readonly streaming: boolean;
}

export interface FluxerVoiceResumedWatch {
	readonly userId: string;
	readonly connectionId: string;
	readonly pinned: boolean;
}

interface HeldWatch {
	readonly until: number;
	readonly pinned: boolean;
	readonly lost: ReadonlySet<string>;
}

function ownerKey(guildId: string | null, channelId: string, userId: string): string {
	return `${guildId ?? ''}:${channelId}:${userId}`;
}

export class FluxerVoiceWatchHold {
	private readonly held = new Map<string, HeldWatch>();

	get empty(): boolean {
		return this.held.size === 0;
	}

	holdForNextConnection(owner: FluxerVoiceStreamOwner, nowMs: number): void {
		this.hold(owner, nowMs, [owner.connectionId]);
	}

	keep(owner: FluxerVoiceStreamOwner, nowMs: number): void {
		this.hold(owner, nowMs, []);
	}

	private hold(owner: FluxerVoiceStreamOwner, nowMs: number, lost: ReadonlyArray<string>): void {
		const key = ownerKey(owner.guildId, owner.channelId, owner.userId);
		const previous = this.held.get(key);
		this.held.set(key, {
			until: nowMs + FLUXER_VOICE_WATCH_HOLD_MS,
			pinned: owner.pinned || previous?.pinned === true,
			lost: new Set([...(previous?.lost ?? []), ...lost]),
		});
	}

	resume(
		guildId: string | null,
		channelId: string,
		streams: ReadonlyArray<FluxerVoiceChannelStream>,
		nowMs: number,
	): Array<FluxerVoiceResumedWatch> {
		for (const [key, held] of this.held) {
			if (held.until <= nowMs) this.held.delete(key);
		}
		const resumed: Array<FluxerVoiceResumedWatch> = [];
		for (const stream of streams) {
			if (!stream.streaming) continue;
			const key = ownerKey(guildId, channelId, stream.userId);
			const held = this.held.get(key);
			if (held === undefined || held.lost.has(stream.connectionId)) continue;
			this.held.delete(key);
			resumed.push({userId: stream.userId, connectionId: stream.connectionId, pinned: held.pinned});
		}
		return resumed;
	}

	owners(guildId: string | null, channelId: string, nowMs: number): Array<string> {
		const prefix = ownerKey(guildId, channelId, '');
		const owners: Array<string> = [];
		for (const [key, held] of this.held) {
			if (held.until > nowMs && key.startsWith(prefix)) owners.push(key.slice(prefix.length));
		}
		return owners;
	}

	clear(): void {
		this.held.clear();
	}
}

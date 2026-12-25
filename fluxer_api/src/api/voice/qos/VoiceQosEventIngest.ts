// SPDX-License-Identifier: AGPL-3.0-or-later

import {isDMRoom, parseRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import type {VoiceQosControlClient, VoiceQosNodeRef} from '@app/api/voice/qos/VoiceQosControlClient';
import {countVoiceQosEventsIngested} from '@app/api/voice/qos/VoiceQosMetrics';
import type {VoiceQosStreamGuard} from '@app/api/voice/qos/VoiceQosStreamGuard';
import type {VoiceQosNodeEvent, VoiceQosStoredEvent} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const CURSOR_PREFIX = 'voice:fv:qos:events_cursor';
const CURSOR_TTL_SECONDS = 30 * 24 * 60 * 60;
const PAGES_PER_PULL_MAX = 20;

export interface VoiceQosEventSink {
	store(events: ReadonlyArray<VoiceQosStoredEvent>): Promise<void>;
}

function voiceQosEventsCursorKey(serverId: string): string {
	return `${CURSOR_PREFIX}:${serverId}`;
}

function parseCursor(raw: string | null): number {
	if (raw === null) return 0;
	const seq = Number(raw);
	return Number.isSafeInteger(seq) && seq >= 0 ? seq : 0;
}

function scopeOf(room: string): string | null {
	const context = parseRoomName(room);
	if (context === null) return null;
	return (isDMRoom(context) ? context.channelId : context.guildId).toString();
}

function toStoredVoiceQosEvent(serverId: string, event: VoiceQosNodeEvent): VoiceQosStoredEvent | null {
	const scopeId = scopeOf(event.room);
	return scopeId === null ? null : {...event, server_id: serverId, scope_id: scopeId};
}

export class VoiceQosEventIngest {
	constructor(
		private readonly kvClient: IKVProvider,
		private readonly control: Pick<VoiceQosControlClient, 'events'>,
		private readonly sink: VoiceQosEventSink,
		private readonly streams: Pick<VoiceQosStreamGuard, 'afterEvents'>,
	) {}

	async pull(node: VoiceQosNodeRef, lastSeq: number, restarted = false): Promise<number> {
		const key = voiceQosEventsCursorKey(node.serverId);
		let cursor = parseCursor(await this.kvClient.get(key));
		if (restarted || lastSeq < cursor) {
			cursor = 0;
			await this.kvClient.setex(key, CURSOR_TTL_SECONDS, '0');
		}
		let stored = 0;
		for (let page = 0; page < PAGES_PER_PULL_MAX && cursor < lastSeq; page += 1) {
			const result = await this.control.events(node, cursor);
			if (result.status === 'error') break;
			const {events, next_seq: nextSeq, truncated} = result.value;
			if (truncated) {
				Logger.warn(
					{serverId: node.serverId, since: cursor, oldest: result.value.oldest_seq},
					'fluxer_voice qos events were evicted before the pull',
				);
			}
			const fresh = events.filter((event) => event.seq > cursor);
			const rows = fresh
				.map((event) => toStoredVoiceQosEvent(node.serverId, event))
				.filter((row): row is VoiceQosStoredEvent => row !== null);
			if (rows.length > 0) await this.sink.store(rows);
			await this.streams.afterEvents(node, fresh);
			stored += rows.length;
			if (nextSeq <= cursor) break;
			cursor = nextSeq;
			await this.kvClient.setex(key, CURSOR_TTL_SECONDS, String(cursor));
		}
		countVoiceQosEventsIngested(stored);
		return stored;
	}
}

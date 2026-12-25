// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import type {ClearVoiceStreamsParams} from '@app/api/infrastructure/GatewayService';
import {isDMRoom, parseRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import type {
	VoiceQosApplyItem,
	VoiceQosControlClient,
	VoiceQosNodeRef,
	VoiceQosSessionRow,
} from '@app/api/voice/qos/VoiceQosControlClient';
import {countVoiceQosStreamClear} from '@app/api/voice/qos/VoiceQosMetrics';
import {VOICE_QOS_DENY_BITS, type VoiceQosVideoSource} from '@fluxer/constants/src/VoiceQosConstants';
import type {VoiceQosNodeEvent} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';

const VIDEO_DENY_MASK = VOICE_QOS_DENY_BITS.screen | VOICE_QOS_DENY_BITS.camera;
const CLEAR_CONCURRENCY = 8;

export interface VoiceQosStreamGateway {
	clearVoiceStreams(params: ClearVoiceStreamsParams): Promise<{success: boolean; cleared: number}>;
}

interface Target {
	room: string;
	userId: string;
	revoked: Set<VoiceQosVideoSource>;
}

function targetId(room: string, userId: string): string {
	return `${room}\u0000${userId}`;
}

function isVideoSource(source: string): source is VoiceQosVideoSource {
	return source === 'screen' || source === 'camera';
}

function publishing(row: VoiceQosSessionRow, source: VoiceQosVideoSource): boolean {
	return row.sources.some((entry) => entry.source === source && entry.level !== 'revoke');
}

function voiceQosStreamsToClear(
	row: VoiceQosSessionRow,
	revoked: ReadonlySet<VoiceQosVideoSource>,
): {stream: boolean; video: boolean} {
	const ended = (source: VoiceQosVideoSource) =>
		(row.deny & VOICE_QOS_DENY_BITS[source]) !== 0 || (revoked.has(source) && !publishing(row, source));
	return {stream: ended('screen'), video: ended('camera')};
}

function voiceQosDeniesVideo(item: VoiceQosApplyItem): boolean {
	return (item.qos.x & VIDEO_DENY_MASK) !== 0;
}

export class VoiceQosStreamGuard {
	constructor(
		private readonly control: Pick<VoiceQosControlClient, 'sessions'>,
		private readonly gateway: VoiceQosStreamGateway,
	) {}

	async afterApply(node: VoiceQosNodeRef, items: ReadonlyArray<VoiceQosApplyItem>): Promise<void> {
		const targets = new Map<string, Target>();
		for (const item of items) {
			if (!voiceQosDeniesVideo(item)) continue;
			targets.set(targetId(item.room, item.user_id), {room: item.room, userId: item.user_id, revoked: new Set()});
		}
		await this.enforce(node, [...targets.values()]);
	}

	async afterEvents(node: VoiceQosNodeRef, events: ReadonlyArray<VoiceQosNodeEvent>): Promise<void> {
		const targets = new Map<string, Target>();
		for (const event of events) {
			if (event.kind !== 'ladder' || event.to !== 'revoke' || !event.applied || !isVideoSource(event.source)) continue;
			const id = targetId(event.room, event.user_id);
			const target = targets.get(id) ?? {room: event.room, userId: event.user_id, revoked: new Set()};
			target.revoked.add(event.source);
			targets.set(id, target);
		}
		await this.enforce(node, [...targets.values()]);
	}

	private async enforce(node: VoiceQosNodeRef, targets: ReadonlyArray<Target>): Promise<void> {
		await mapWithConcurrency(targets, CLEAR_CONCURRENCY, async (target) => {
			try {
				await this.enforceOne(node, target);
			} catch (error) {
				countVoiceQosStreamClear('failed');
				Logger.warn({error, room: target.room, userId: target.userId}, 'fluxer_voice qos stream clear failed');
			}
		});
	}

	private async enforceOne(node: VoiceQosNodeRef, target: Target): Promise<void> {
		const context = parseRoomName(target.room);
		if (context === null || !/^[0-9]{1,20}$/.test(target.userId)) return;
		const page = await this.control.sessions(node, {room: target.room, user_id: target.userId, include_dm: true});
		if (page.status === 'error') {
			countVoiceQosStreamClear('failed');
			return;
		}
		for (const row of page.value.sessions) {
			if (row.room !== target.room || row.user_id !== target.userId) continue;
			const {stream, video} = voiceQosStreamsToClear(row, target.revoked);
			if (!stream && !video) continue;
			const result = await this.gateway.clearVoiceStreams({
				...(!isDMRoom(context) && {guildId: context.guildId}),
				channelId: context.channelId,
				userId: createUserID(BigInt(target.userId)),
				connectionId: row.connection_id,
				stream,
				video,
			});
			countVoiceQosStreamClear(result.cleared > 0 ? 'cleared' : 'unchanged');
		}
	}
}

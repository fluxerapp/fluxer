// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ILiveKitService} from '@app/api/infrastructure/ILiveKitService';
import {voiceParticipantIdentity} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import {getCachedStageChannelsConfig} from '@app/api/stage/StageChannelsGate';
import type {StageRoomAssigner} from '@app/api/stage/StageRoomAssigner';
import {voiceParticipantsDisconnectedTotal} from '@app/api/voice/VoiceParticipantMetrics';

const MAX_BATCH = 1000;

export interface StageWebhookParticipant {
	guildId: GuildID;
	channelId: ChannelID;
	userId: UserID;
	connectionId: string;
	room: string;
	regionId: string | null;
	serverId: string | null;
	tokenNonce?: string;
}

function chunks<T>(items: ReadonlyArray<T>): Array<ReadonlyArray<T>> {
	const out: Array<ReadonlyArray<T>> = [];
	for (let start = 0; start < items.length; start += MAX_BATCH) out.push(items.slice(start, start + MAX_BATCH));
	return out;
}

interface GuildQueue {
	joins: Map<string, StageWebhookParticipant>;
	leaves: Map<string, StageWebhookParticipant>;
	timer: NodeJS.Timeout | null;
	flushing: Promise<void> | null;
}

export class StageWebhookBatcher {
	private readonly queues = new Map<GuildID, GuildQueue>();

	constructor(
		private readonly gatewayService: IGatewayService,
		private readonly liveKitService: ILiveKitService,
		private readonly assigner: () => StageRoomAssigner | null,
	) {}

	enqueueJoin(participant: StageWebhookParticipant): void {
		const queue = this.queueFor(participant.guildId);
		const identity = voiceParticipantIdentity(participant.userId, participant.connectionId);
		queue.leaves.delete(identity);
		queue.joins.set(identity, participant);
		this.schedule(participant.guildId, queue);
	}

	enqueueLeave(participant: StageWebhookParticipant): void {
		const queue = this.queueFor(participant.guildId);
		const identity = voiceParticipantIdentity(participant.userId, participant.connectionId);
		const pendingJoin = queue.joins.get(identity);
		if (pendingJoin && pendingJoin.room === participant.room) {
			queue.joins.delete(identity);
		}
		queue.leaves.set(identity, participant);
		this.schedule(participant.guildId, queue);
	}

	releaseRoom(channelId: ChannelID, connectionId: string): void {
		const assigner = this.assigner();
		if (!assigner) return;
		assigner.release(channelId, [connectionId]).catch((error) => {
			Logger.warn({error, channelId: channelId.toString(), connectionId}, 'Failed to free a stage room place');
		});
	}

	async flushAll(): Promise<void> {
		await Promise.all([...this.queues.keys()].map((guildId) => this.flush(guildId)));
	}

	private queueFor(guildId: GuildID): GuildQueue {
		let queue = this.queues.get(guildId);
		if (!queue) {
			queue = {joins: new Map(), leaves: new Map(), timer: null, flushing: null};
			this.queues.set(guildId, queue);
		}
		return queue;
	}

	private schedule(guildId: GuildID, queue: GuildQueue): void {
		if (queue.joins.size + queue.leaves.size >= MAX_BATCH) {
			void this.flush(guildId);
			return;
		}
		if (queue.timer) return;
		queue.timer = setTimeout(() => {
			queue.timer = null;
			void this.flush(guildId);
		}, getCachedStageChannelsConfig().confirm_flush_ms);
		queue.timer.unref?.();
	}

	private async flush(guildId: GuildID): Promise<void> {
		const queue = this.queues.get(guildId);
		if (!queue) return;
		if (queue.flushing) {
			await queue.flushing;
			if (queue.joins.size + queue.leaves.size > 0) this.schedule(guildId, queue);
			return;
		}
		if (queue.timer) {
			clearTimeout(queue.timer);
			queue.timer = null;
		}
		const joins = [...queue.joins.values()];
		const leaves = [...queue.leaves.values()];
		queue.joins.clear();
		queue.leaves.clear();
		if (joins.length === 0 && leaves.length === 0) {
			this.queues.delete(guildId);
			return;
		}
		queue.flushing = this.send(guildId, joins, leaves).finally(() => {
			queue.flushing = null;
			if (queue.joins.size + queue.leaves.size === 0 && !queue.timer) this.queues.delete(guildId);
		});
		await queue.flushing;
	}

	private async send(
		guildId: GuildID,
		joins: Array<StageWebhookParticipant>,
		leaves: Array<StageWebhookParticipant>,
	): Promise<void> {
		for (const confirms of chunks(joins)) {
			try {
				const unknown = new Set(await this.gatewayService.voiceConfirmJoins({guildId, confirms}));
				const ghosts = confirms.filter((join) => unknown.has(voiceParticipantIdentity(join.userId, join.connectionId)));
				await this.removeGhosts(ghosts);
			} catch (error) {
				Logger.warn(
					{error, guildId: guildId.toString(), count: confirms.length},
					'Stage listener join confirms failed, leaving them for the sweep',
				);
			}
		}
		for (const part of chunks(leaves)) {
			try {
				await this.gatewayService.voiceLeftBatch({guildId, leaves: part});
			} catch (error) {
				Logger.warn({error, guildId: guildId.toString(), count: part.length}, 'Stage listener leaves failed');
			}
			await this.releaseRooms(part);
		}
	}

	private async removeGhosts(ghosts: ReadonlyArray<StageWebhookParticipant>): Promise<void> {
		if (ghosts.length === 0) return;
		voiceParticipantsDisconnectedTotal.inc('reason="stage_unknown"', ghosts.length);
		await Promise.allSettled(
			ghosts.map(async (ghost) => {
				const servers =
					ghost.regionId && ghost.serverId
						? [{regionId: ghost.regionId, serverId: ghost.serverId}]
						: this.liveKitService.listServers();
				for (const server of servers) {
					await this.liveKitService.removeParticipant({
						...server,
						roomName: ghost.room,
						identity: voiceParticipantIdentity(ghost.userId, ghost.connectionId),
					});
				}
			}),
		);
		await this.releaseRooms(ghosts);
	}

	private async releaseRooms(participants: ReadonlyArray<StageWebhookParticipant>): Promise<void> {
		const assigner = this.assigner();
		if (!assigner) return;
		const byChannel = new Map<ChannelID, Array<string>>();
		for (const participant of participants) {
			const list = byChannel.get(participant.channelId) ?? [];
			list.push(participant.connectionId);
			byChannel.set(participant.channelId, list);
		}
		await Promise.allSettled(
			[...byChannel.entries()].map(([channelId, connectionIds]) => assigner.release(channelId, connectionIds)),
		);
	}
}

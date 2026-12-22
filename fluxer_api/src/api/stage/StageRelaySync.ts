// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import {createUserID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import type {StageRelayClient} from '@app/api/stage/StageRelayClient';
import {stageRelaySyncFailuresTotal, stageRelaySyncSeconds} from '@app/api/stage/StageRelayMetrics';
import type {StageRoomAssigner} from '@app/api/stage/StageRoomAssigner';

const STAGE_RELAY_SYNC_DELAY_MS = 250;

interface StageRelaySyncParams {
	guildId: GuildID;
	channelId: ChannelID;
	gatewayService: Pick<IGatewayService, 'getVoiceStatesForChannel'>;
	assigner: StageRoomAssigner | null;
	relayClient: StageRelayClient;
}

interface StageRelaySyncOutcome {
	sent: boolean;
	shards: number;
	listeners: number;
	maxShardListeners: number;
	speakers: number;
	mirrors: number;
}

const scheduled = new Map<string, NodeJS.Timeout>();
const running = new Map<string, Promise<unknown>>();

export function scheduleStageRelaySync(params: StageRelaySyncParams): void {
	const {guildId, channelId, assigner, relayClient} = params;
	if (!assigner || !relayClient.isConfigured()) return;
	const key = `${guildId}:${channelId}`;
	if (scheduled.has(key)) return;
	const timer = setTimeout(() => {
		scheduled.delete(key);
		void runStageRelaySync(params);
	}, STAGE_RELAY_SYNC_DELAY_MS);
	timer.unref?.();
	scheduled.set(key, timer);
}

export async function runStageRelaySync(params: StageRelaySyncParams): Promise<StageRelaySyncOutcome | null> {
	const key = `${params.guildId}:${params.channelId}`;
	const previous = running.get(key);
	const next = (previous ?? Promise.resolve()).catch(() => undefined).then(() => syncStageRelay(params));
	running.set(key, next);
	try {
		return await next;
	} finally {
		if (running.get(key) === next) running.delete(key);
	}
}

async function syncStageRelay(params: StageRelaySyncParams): Promise<StageRelaySyncOutcome | null> {
	const {guildId, channelId, gatewayService, assigner, relayClient} = params;
	if (!assigner || !relayClient.isConfigured()) return null;
	const started = performance.now();
	try {
		if (!(await assigner.hasShards(channelId))) {
			await relayClient.release(guildId, channelId);
			return null;
		}
		const version = await relayClient.nextVersion(channelId);
		const rooms = await assigner.listRooms(channelId);
		const shards = rooms.filter((room) => room.shard > 0);
		if (shards.length === 0) {
			await relayClient.release(guildId, channelId);
			return null;
		}
		const {voiceStates} = await gatewayService.getVoiceStatesForChannel({guildId, channelId, speakersOnly: true});
		const speakerIds = [
			...new Set(voiceStates.filter((state) => state.stageRole !== 'audience').map((state) => state.userId)),
		].map((id) => createUserID(BigInt(id)));
		const state = await assigner.relayState(guildId, channelId, rooms, speakerIds);
		if (!state) {
			stageRelaySyncFailuresTotal.inc();
			return null;
		}
		const sent = await relayClient.push({guildId, channelId, version, state});
		if (!sent) {
			stageRelaySyncFailuresTotal.inc();
			Logger.warn({guildId: guildId.toString(), channelId: channelId.toString()}, 'No stage relay took the stage');
		}
		stageRelaySyncSeconds.observe((performance.now() - started) / 1000);
		return {
			sent,
			shards: shards.length,
			listeners: shards.reduce((sum, room) => sum + room.count, 0),
			maxShardListeners: Math.max(0, ...shards.map((room) => room.count)),
			speakers: state.speakers.length,
			mirrors: state.speakers.reduce((sum, speaker) => sum + speaker.rooms.length, 0),
		};
	} catch (error) {
		stageRelaySyncFailuresTotal.inc();
		Logger.warn({error, guildId: guildId.toString(), channelId: channelId.toString()}, 'Stage relay sync failed');
		return null;
	}
}

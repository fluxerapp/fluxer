// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {isDMRoom, parseRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {voiceOpsLegacyReplacesTotal} from '@app/api/voice/ops/VoiceOpsMetrics';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const REPLACE_PREFIX = 'voice:ops:replace';
const REPLACE_FAILED_PREFIX = 'voice:ops:replace_failed';
const VOICE_OPS_REPLACE_FEATURE = 'replace_server';
const VOICE_OPS_REPLACE_TTL_SECONDS = 120;
const VOICE_OPS_REPLACE_FAILED_TTL_SECONDS = 600;
const VOICE_OPS_REPLACE_FEATURES_TTL_MS = 60_000;

export function voiceOpsReplaceKey(connectionId: string): string {
	return `${REPLACE_PREFIX}:${connectionId}`;
}

function voiceOpsReplaceFailedKey(connectionId: string): string {
	return `${REPLACE_FAILED_PREFIX}:${connectionId}`;
}

export interface VoiceOpsReplaceRecord {
	room: string;
	move_id: string;
	epoch: number;
	from: string;
	server_id: string;
	region_id: string;
	granted: boolean;
}

export interface VoiceOpsReplaceRequest {
	room: string;
	userId: string;
	conn: string;
	moveId: string;
	epoch: number;
	from: string;
	target: {serverId: string; regionId: string};
}

export type VoiceOpsReplaceOutcome = 'accepted' | 'refused' | 'unsupported';

export interface VoiceOpsReplaceResult {
	connectionId: string;
	moveId: string | null;
	epoch: number;
	outcome: 'replaced' | 'replace_failed';
	serverId: string | null;
}

export type VoiceOpsReplaceGateway = Pick<IGatewayService, 'replaceVoiceServer' | 'voiceGatewayFeatures'>;

export function parseVoiceOpsReplaceRecord(raw: string | null): VoiceOpsReplaceRecord | null {
	const record = raw === null ? null : parseJsonRecord(raw);
	if (record === null) return null;
	const {room, move_id, epoch, from, server_id, region_id, granted} = record;
	if (
		typeof room !== 'string' ||
		typeof move_id !== 'string' ||
		typeof epoch !== 'number' ||
		typeof from !== 'string' ||
		typeof server_id !== 'string' ||
		typeof region_id !== 'string'
	) {
		return null;
	}
	return {room, move_id, epoch, from, server_id, region_id, granted: granted === true};
}

export class VoiceOpsLegacyReplace {
	private features: {ready: boolean; checkedAt: number} | null = null;

	constructor(
		private readonly kvClient: Pick<IKVProvider, 'get' | 'setex' | 'del' | 'releaseLock'>,
		private readonly gateway: () => VoiceOpsReplaceGateway | null,
		private readonly now: () => number,
	) {}

	async capable(): Promise<boolean> {
		const cached = this.features;
		if (cached !== null && this.now() - cached.checkedAt < VOICE_OPS_REPLACE_FEATURES_TTL_MS) return cached.ready;
		const gateway = this.gateway();
		let ready = false;
		if (gateway !== null) {
			try {
				ready = (await gateway.voiceGatewayFeatures()).includes(VOICE_OPS_REPLACE_FEATURE);
			} catch (error) {
				Logger.debug({error}, 'Gateway voice features unavailable, legacy moves use the rejoin path');
			}
		}
		this.features = {ready, checkedAt: this.now()};
		return ready;
	}

	async replace(request: VoiceOpsReplaceRequest): Promise<VoiceOpsReplaceOutcome> {
		const gateway = this.gateway();
		const context = parseRoomName(request.room);
		if (gateway === null || context === null) return this.count('unsupported');
		const record: VoiceOpsReplaceRecord = {
			room: request.room,
			move_id: request.moveId,
			epoch: request.epoch,
			from: request.from,
			server_id: request.target.serverId,
			region_id: request.target.regionId,
			granted: false,
		};
		const key = voiceOpsReplaceKey(request.conn);
		await this.kvClient.del(voiceOpsReplaceFailedKey(request.conn));
		await this.kvClient.setex(key, VOICE_OPS_REPLACE_TTL_SECONDS, JSON.stringify(record));
		try {
			const reply = await gateway.replaceVoiceServer({
				...(isDMRoom(context) ? {} : {guildId: context.guildId}),
				channelId: context.channelId,
				userId: createUserID(BigInt(request.userId)),
				connectionId: request.conn,
				moveId: request.moveId,
				replaceEpoch: request.epoch,
			});
			if (reply.accepted) return this.count('accepted');
			Logger.debug({conn: request.conn, reason: reply.reason}, 'Gateway refused a legacy voice server replace');
			await this.kvClient.del(key);
			return this.count('refused');
		} catch (error) {
			Logger.warn({error, conn: request.conn}, 'Gateway voice server replace failed, using the rejoin path');
			this.features = {ready: false, checkedAt: this.now()};
			await this.kvClient.del(key);
			return this.count('unsupported');
		}
	}

	async target(connectionId: string, room: string): Promise<{serverId: string; regionId: string} | null> {
		const record = parseVoiceOpsReplaceRecord(await this.kvClient.get(voiceOpsReplaceKey(connectionId)));
		return record === null || record.room !== room ? null : {serverId: record.server_id, regionId: record.region_id};
	}

	async failed(connectionId: string, moveId: string): Promise<boolean> {
		return (await this.kvClient.get(voiceOpsReplaceFailedKey(connectionId))) === moveId;
	}

	async forget(connectionId: string, room: string, moveId: string): Promise<void> {
		const key = voiceOpsReplaceKey(connectionId);
		const raw = await this.kvClient.get(key);
		const record = parseVoiceOpsReplaceRecord(raw);
		if (raw === null || record === null || record.room !== room || record.move_id !== moveId) return;
		await this.kvClient.releaseLock(key, raw);
	}

	async result(result: VoiceOpsReplaceResult): Promise<void> {
		voiceOpsLegacyReplacesTotal.inc(`outcome="${result.outcome}"`);
		const key = voiceOpsReplaceKey(result.connectionId);
		const record = parseVoiceOpsReplaceRecord(await this.kvClient.get(key));
		if (record === null || record.epoch !== result.epoch || record.move_id !== (result.moveId ?? record.move_id))
			return;
		if (result.outcome === 'replace_failed') {
			await this.kvClient.del(key);
			await this.kvClient.setex(
				voiceOpsReplaceFailedKey(result.connectionId),
				VOICE_OPS_REPLACE_FAILED_TTL_SECONDS,
				record.move_id,
			);
			return;
		}
		await this.kvClient.setex(key, VOICE_OPS_REPLACE_TTL_SECONDS, JSON.stringify({...record, granted: true}));
	}

	private count(outcome: VoiceOpsReplaceOutcome): VoiceOpsReplaceOutcome {
		voiceOpsLegacyReplacesTotal.inc(`outcome="${outcome}"`);
		return outcome;
	}
}

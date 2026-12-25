// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceOpsConnGrants} from '@app/api/voice/ops/VoiceOpsConnGrants';
import {parseVoiceOpsReplaceRecord, voiceOpsReplaceKey} from '@app/api/voice/ops/VoiceOpsLegacyReplace';
import {voiceOpsEventsGatedTotal, voiceOpsTopologyRepairsTotal} from '@app/api/voice/ops/VoiceOpsMetrics';
import {
	isVoiceRoomSpanned,
	isVoiceRoomTopologyMember,
	type StoredVoiceRoomTopology,
	type VoiceRoomMoveLock,
	type VoiceRoomTopologyStore,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const OWNER_EPOCH_PREFIX = 'voice:fv:conn_owner_epoch';
const OWNER_EPOCH_TTL_SECONDS = 24 * 60 * 60;
const RAISE_OWNER_EPOCH_ATTEMPTS = 5;

function voiceOpsOwnerEpochKey(connectionId: string): string {
	return `${OWNER_EPOCH_PREFIX}:${connectionId}`;
}

interface OwnerEpochRecord {
	epoch: number;
	tokenNonce: string | undefined;
}

function parseOwnerEpoch(raw: string | null): OwnerEpochRecord | null {
	if (raw === null) return null;
	const split = raw.indexOf(':');
	const epoch = Number(split === -1 ? raw : raw.slice(0, split));
	if (!Number.isSafeInteger(epoch)) return null;
	return {epoch, tokenNonce: split === -1 || split === raw.length - 1 ? undefined : raw.slice(split + 1)};
}

function formatOwnerEpoch(epoch: number, tokenNonce: string | undefined): string {
	return tokenNonce === undefined ? String(epoch) : `${epoch}:${tokenNonce}`;
}

export interface VoiceOpsGatedEvent {
	event: 'participant_joined' | 'participant_left' | 'room_finished';
	room: string;
	connectionId: string | null;
	topologyEpoch: number | undefined;
	ownerEpoch: number | undefined;
	tokenNonce?: string | undefined;
}

export type VoiceOpsEventVerdict =
	| {kind: 'legacy'}
	| {kind: 'accept'}
	| {kind: 'ignore'; reason: 'not_member' | 'stale_topology' | 'stale_owner' | 'not_single_home' | 'replaced'};

export class VoiceOpsEventGate {
	constructor(
		private readonly topology: Pick<VoiceRoomTopologyStore, 'read' | 'remove' | 'affinityServer'>,
		private readonly locks: Pick<VoiceRoomMoveLock, 'holder'>,
		private readonly kvClient: Pick<IKVProvider, 'get' | 'setnx' | 'compareAndSwap'>,
		private readonly grants: Pick<VoiceOpsConnGrants, 'noteOwner' | 'read'>,
		private readonly endEmptySpan: (room: string, stored: StoredVoiceRoomTopology) => Promise<boolean> = async () =>
			false,
	) {}

	async judge(event: VoiceOpsGatedEvent, serverId: string): Promise<VoiceOpsEventVerdict> {
		if (await this.replacedAway(event, serverId)) {
			voiceOpsEventsGatedTotal.inc('reason="replaced"');
			return {kind: 'ignore', reason: 'replaced'};
		}
		const read = await this.topology.read(event.room);
		const stored = read !== null && (await this.outlived(event.room, read, serverId)) ? null : read;
		if (stored === null) {
			if (event.event !== 'room_finished' && event.connectionId !== null && event.ownerEpoch !== undefined) {
				const owner = await this.ownerVerdict(event, event.connectionId, event.ownerEpoch, serverId);
				if (owner.kind === 'ignore') return owner;
			}
			return {kind: 'legacy'};
		}
		const verdict = await this.judgeTopology(event, serverId, stored);
		if (verdict.kind === 'ignore') voiceOpsEventsGatedTotal.inc(`reason="${verdict.reason}"`);
		return verdict;
	}

	private async replacedAway(event: VoiceOpsGatedEvent, serverId: string): Promise<boolean> {
		if (event.event !== 'participant_left' || event.connectionId === null) return false;
		const record = parseVoiceOpsReplaceRecord(await this.kvClient.get(voiceOpsReplaceKey(event.connectionId)));
		return (
			record?.granted === true &&
			record.room === event.room &&
			record.from === serverId &&
			record.server_id !== serverId
		);
	}

	private async outlived(room: string, stored: StoredVoiceRoomTopology, serverId: string): Promise<boolean> {
		const {record} = stored;
		if (isVoiceRoomSpanned(record) || record.home === serverId) return false;
		if ((await this.locks.holder(room)) !== null) return false;
		if ((await this.topology.affinityServer(room)) !== serverId) return false;
		await this.topology.remove(room, stored);
		voiceOpsTopologyRepairsTotal.inc('outcome="outlived"');
		return true;
	}

	private async judgeTopology(
		event: VoiceOpsGatedEvent,
		serverId: string,
		stored: StoredVoiceRoomTopology,
	): Promise<VoiceOpsEventVerdict> {
		const {record} = stored;
		if (event.event === 'room_finished') {
			if (record.home !== serverId) return {kind: 'ignore', reason: 'not_single_home'};
			if (isVoiceRoomSpanned(record)) {
				return (await this.endEmptySpan(event.room, stored))
					? {kind: 'accept'}
					: {kind: 'ignore', reason: 'not_single_home'};
			}
			if (event.topologyEpoch !== undefined && event.topologyEpoch < record.topology_epoch) {
				return {kind: 'ignore', reason: 'stale_topology'};
			}
			await this.topology.remove(event.room, stored);
			return {kind: 'accept'};
		}
		if (!isVoiceRoomTopologyMember(record, serverId)) return {kind: 'ignore', reason: 'not_member'};
		if (event.connectionId === null) return {kind: 'accept'};
		if (event.ownerEpoch === undefined) {
			if (event.event === 'participant_joined') await this.grants.noteOwner(event.connectionId, serverId);
			return {kind: 'accept'};
		}
		return this.ownerVerdict(event, event.connectionId, event.ownerEpoch, serverId);
	}

	private async ownerVerdict(
		event: VoiceOpsGatedEvent,
		connectionId: string,
		ownerEpoch: number,
		serverId: string,
	): Promise<VoiceOpsEventVerdict> {
		const key = voiceOpsOwnerEpochKey(connectionId);
		const tokenNonce = event.tokenNonce;
		for (let attempt = 0; attempt < RAISE_OWNER_EPOCH_ATTEMPTS; attempt += 1) {
			const raw = await this.kvClient.get(key);
			const current = parseOwnerEpoch(raw);
			const behind = current !== null && ownerEpoch < current.epoch;
			const known = current?.tokenNonce;
			if (known !== undefined && tokenNonce !== undefined && tokenNonce !== known) {
				if (event.event === 'participant_left') {
					if (!behind) break;
				} else if (await this.opensLineage(event, connectionId)) {
					if (await this.writeOwnerEpoch(key, raw, formatOwnerEpoch(ownerEpoch, tokenNonce))) break;
					continue;
				}
				voiceOpsEventsGatedTotal.inc('reason="stale_owner"');
				return {kind: 'ignore', reason: 'stale_owner'};
			}
			if (behind && !(await this.opensLineage(event, connectionId))) {
				voiceOpsEventsGatedTotal.inc('reason="stale_owner"');
				return {kind: 'ignore', reason: 'stale_owner'};
			}
			if (current !== null && current.epoch === ownerEpoch && (tokenNonce === undefined || tokenNonce === known)) break;
			if (await this.writeOwnerEpoch(key, raw, formatOwnerEpoch(ownerEpoch, tokenNonce ?? known))) break;
		}
		if (event.event === 'participant_joined') await this.grants.noteOwner(connectionId, serverId);
		return {kind: 'accept'};
	}

	private async writeOwnerEpoch(key: string, raw: string | null, next: string): Promise<boolean> {
		return raw === null
			? this.kvClient.setnx(key, next, OWNER_EPOCH_TTL_SECONDS)
			: this.kvClient.compareAndSwap(key, raw, next, OWNER_EPOCH_TTL_SECONDS);
	}

	private async opensLineage(event: VoiceOpsGatedEvent, connectionId: string): Promise<boolean> {
		if (event.event !== 'participant_joined' || event.tokenNonce === undefined) return false;
		return (await this.grants.read(connectionId))?.tokenNonce === event.tokenNonce;
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceOpsTokenMinter} from '@app/api/voice/ops/VoiceOpsConnGrants';
import type {VoiceOpsDirectory} from '@app/api/voice/ops/VoiceOpsDirectory';
import type {VoiceOpsMoveReason, VoiceOpsNodeClient, VoiceOpsStandbyItem} from '@app/api/voice/ops/VoiceOpsNodeClient';
import {isVoiceRoomSpanned, type VoiceRoomTopologyStore} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {MigOwnerEntry} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';

export const VOICE_OPS_STANDBY_TICK_MS = 2_000;
const VOICE_OPS_STANDBY_REMINT_MS = 8 * 60 * 1_000;
const VOICE_OPS_STANDBY_RETRY_MAX_MS = 32_000;
const VOICE_OPS_STANDBY_BATCH_MAX = 64;
const VOICE_OPS_STANDBY_REASON: VoiceOpsMoveReason = 'balance';

export interface VoiceOpsStandbysDeps {
	topology: Pick<VoiceRoomTopologyStore, 'spannedRooms' | 'read'>;
	nodes: Pick<VoiceOpsNodeClient, 'status' | 'standby'>;
	directory: Pick<VoiceOpsDirectory, 'info'>;
	tokens: Pick<VoiceOpsTokenMinter, 'mint'>;
	newMoveId: () => string;
	now: () => number;
}

interface Granted {
	home: string;
	owner: string;
	ownerEpoch: number;
	at: number;
	outcome: 'held' | 'legacy' | 'refused';
	refusals: number;
}

function standing(held: Granted, now: number): boolean {
	if (held.outcome === 'legacy') return true;
	if (held.outcome === 'held') return now - held.at < VOICE_OPS_STANDBY_REMINT_MS;
	const wait = Math.min(VOICE_OPS_STANDBY_TICK_MS * 2 ** (held.refusals - 1), VOICE_OPS_STANDBY_RETRY_MAX_MS);
	return now - held.at < wait;
}

export class VoiceOpsStandbys {
	private readonly granted = new Map<string, Map<string, Granted>>();

	constructor(private readonly deps: VoiceOpsStandbysDeps) {}

	async tick(signal?: AbortSignal): Promise<number> {
		const rooms = new Set(await this.deps.topology.spannedRooms());
		for (const room of this.granted.keys()) {
			if (!rooms.has(room)) this.granted.delete(room);
		}
		let sent = 0;
		for (const room of rooms) {
			if (signal?.aborted) break;
			sent += await this.room(room);
		}
		return sent;
	}

	private async room(room: string): Promise<number> {
		const stored = await this.deps.topology.read(room);
		if (stored === null || !isVoiceRoomSpanned(stored.record)) {
			this.granted.delete(room);
			return 0;
		}
		const record = stored.record;
		const home = this.deps.directory.info(record.home);
		if (home === null) return 0;
		const status = await this.deps.nodes.status({regionId: record.home_region, serverId: record.home}, {room});
		if (status.status !== 'ok' || status.value.room?.role !== 'home') return 0;
		const satellites = new Map(record.satellites.map((satellite) => [satellite.server_id, satellite.region_id]));
		const previous = this.granted.get(room) ?? new Map<string, Granted>();
		const next = new Map<string, Granted>();
		const due = new Map<string, Array<MigOwnerEntry>>();
		const now = this.deps.now();
		for (const entry of status.value.room.owners) {
			if (!satellites.has(entry.owner)) continue;
			const held = previous.get(entry.conn);
			const current =
				held !== undefined &&
				held.home === home.serverId &&
				held.owner === entry.owner &&
				held.ownerEpoch === entry.owner_epoch &&
				standing(held, now);
			if (current) {
				next.set(entry.conn, held);
				continue;
			}
			due.set(entry.owner, [...(due.get(entry.owner) ?? []), entry]);
		}
		let sent = 0;
		for (const [owner, entries] of due) {
			for (let start = 0; start < entries.length; start += VOICE_OPS_STANDBY_BATCH_MAX) {
				const items: Array<VoiceOpsStandbyItem> = [];
				for (const entry of entries.slice(start, start + VOICE_OPS_STANDBY_BATCH_MAX)) {
					const moveId = entry.move_id ?? this.deps.newMoveId();
					const minted = await this.deps.tokens.mint(
						entry.conn,
						{regionId: home.regionId, serverId: home.serverId},
						{kind: 'rescue', moveId, ownerEpoch: entry.owner_epoch},
					);
					if (minted === null) continue;
					items.push({
						user_id: entry.user_id,
						conn: entry.conn,
						owner_epoch: entry.owner_epoch,
						move_id: moveId,
						standby: {
							node: {
								server_id: home.serverId,
								endpoint: home.endpoint,
								certificate_hashes: home.clientCertificateHashes,
								region_id: home.regionId,
							},
							token: minted.token,
						},
					});
				}
				if (items.length === 0) continue;
				sent += items.length;
				const result = await this.deps.nodes.standby(
					{regionId: satellites.get(owner)!, serverId: owner},
					{room, reason: VOICE_OPS_STANDBY_REASON, items},
				);
				if (result.status !== 'ok') continue;
				const epochs = new Map(items.map((item) => [item.conn, item.owner_epoch]));
				for (const row of result.value.results) {
					const ownerEpoch = epochs.get(row.conn);
					if (ownerEpoch === undefined) continue;
					const granted = {home: home.serverId, owner, ownerEpoch, at: now};
					if (row.outcome === 'held' || row.outcome === 'legacy') {
						next.set(row.conn, {...granted, outcome: row.outcome, refusals: 0});
						continue;
					}
					const before = previous.get(row.conn);
					const refusals =
						before?.outcome === 'refused' &&
						before.home === granted.home &&
						before.owner === owner &&
						before.ownerEpoch === ownerEpoch
							? before.refusals + 1
							: 1;
					next.set(row.conn, {...granted, outcome: 'refused', refusals});
				}
			}
		}
		this.granted.set(room, next);
		return sent;
	}
}

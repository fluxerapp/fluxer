// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceOpsNodeRefLike} from '@app/api/voice/ops/VoiceOpsHooks';
import type {VoiceOpsTopologyRepair} from '@app/api/voice/ops/VoiceOpsTopologyRepair';
import {
	type VoiceRoomTopology,
	VoiceRoomTopologyConflict,
	VoiceRoomTopologyOverBudget,
	type VoiceRoomTopologyStore,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';

export interface VoiceOpsSpillRequest {
	room: string;
	userId: string;
	home: VoiceOpsNodeRefLike;
	candidates: ReadonlyArray<VoiceOpsNodeRefLike>;
}

export interface VoiceOpsSpillSources {
	topology: Pick<VoiceRoomTopologyStore, 'read' | 'commit'>;
	restarts: Pick<VoiceOpsTopologyRepair, 'healRestarts'>;
	endpointOf: (serverId: string) => string;
	startSpan: (room: string, home: VoiceOpsNodeRefLike, satellite: VoiceOpsNodeRefLike) => Promise<boolean>;
	now: () => number;
}

export function voiceOpsLiveSpanSatellites(
	record: VoiceRoomTopology,
	nowMs: number,
): Array<{serverId: string; regionId: string}> {
	if (record.span_until === undefined || record.span_until <= nowMs) return [];
	return record.satellites
		.filter((satellite) => satellite.purpose === 'span')
		.map((satellite) => ({serverId: satellite.server_id, regionId: satellite.region_id}));
}

export async function voiceOpsSpill(
	sources: VoiceOpsSpillSources,
	request: VoiceOpsSpillRequest,
): Promise<VoiceOpsNodeRefLike | null> {
	const {room, userId, home, candidates} = request;
	if (candidates.length === 0) return null;
	const stored = await sources.topology.read(room);
	const lost = stored === null ? new Set<string>() : await sources.restarts.healRestarts(room, stored);
	if (stored !== null && (stored.record.home !== home.serverId || stored.record.job_id !== undefined)) return null;
	if (lost.has(home.serverId)) return null;
	const nowMs = sources.now();
	const live = (stored === null ? [] : voiceOpsLiveSpanSatellites(stored.record, nowMs)).filter(
		(satellite) => satellite.regionId === home.regionId && !lost.has(satellite.serverId),
	);
	const satellite = candidates.find((candidate) => live.some((entry) => entry.serverId === candidate.serverId));
	if (satellite === undefined || stored === null) {
		await sources.startSpan(room, home, candidates[0]!);
		return null;
	}
	const hintKey = `u:${userId}`;
	if (stored.record.owners_hint[hintKey] === satellite.serverId) return satellite;
	const next = {
		...stored.record,
		topology_epoch: stored.record.topology_epoch + 1,
		owners_hint: {...stored.record.owners_hint, [hintKey]: satellite.serverId},
	};
	try {
		await sources.topology.commit(room, stored, next, {
			regionId: home.regionId,
			serverId: home.serverId,
			endpoint: sources.endpointOf(home.serverId),
		});
	} catch (error) {
		if (error instanceof VoiceRoomTopologyConflict || error instanceof VoiceRoomTopologyOverBudget) return null;
		throw error;
	}
	return satellite;
}

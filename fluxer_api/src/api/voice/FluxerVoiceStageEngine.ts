// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID} from '@app/api/BrandedTypes';
import type {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import type {
	FluxerVoiceStageTree,
	VoiceStageListenerPlacement,
	VoiceStageListenerRequest,
} from '@app/api/voice/FluxerVoiceStageTree';
import type {FluxerVoiceStageTreeStore} from '@app/api/voice/FluxerVoiceStageTreeStore';
import type {VoiceOpsConnGrants, VoiceOpsGrantInputs, VoiceOpsStageQos} from '@app/api/voice/ops/VoiceOpsConnGrants';
import {type VoiceOpsNodeRefLike, voiceOpsRuntime} from '@app/api/voice/ops/VoiceOpsHooks';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {FluxerVoiceMediaTransport} from '@app/api/voice/VoiceServerEndpoints';
import type {StageParticipantRole} from '@fluxer/constants/src/StageConstants';

export type FluxerVoiceStageClose = 'closed' | 'kept' | 'none';

export interface FluxerVoiceStageEngine {
	placeListeners(
		room: string,
		requests: ReadonlyArray<VoiceStageListenerRequest>,
		audioBps: number,
	): Promise<Array<VoiceStageListenerPlacement>>;
	releasePlaces(room: string, places: ReadonlyMap<string, number>): Promise<void>;
	treeNodes(room: string): Promise<Array<VoiceOpsNodeRefLike>>;
	replaceDeadRoot(room: string): Promise<void>;
	close(room: string, since: number | null): Promise<FluxerVoiceStageClose>;
	mediaTransport(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): FluxerVoiceMediaTransport | null;
	noteRole(
		connectionId: string,
		channelId: ChannelID,
		role: StageParticipantRole,
		publish: FluxerVoiceStagePublish,
		qos?: VoiceOpsStageQos,
	): Promise<void>;
	noteOwner(connectionId: string, channelId: ChannelID, owner: VoiceOpsNodeRefLike): Promise<void>;
	connection(connectionId: string, channelId: ChannelID): Promise<FluxerVoiceStageConnection | null>;
}

type FluxerVoiceStagePublish = Pick<VoiceOpsGrantInputs['grants'], 'speak' | 'video' | 'stream'>;

interface FluxerVoiceStageConnection {
	role: StageParticipantRole;
	owner: VoiceOpsNodeRefLike | null;
}

export interface FluxerVoiceStageEngineDeps {
	tree: Pick<FluxerVoiceStageTree, 'placeListeners' | 'releasePlaces' | 'close' | 'replaceDeadRoot'>;
	store: Pick<FluxerVoiceStageTreeStore, 'read'>;
	nodeLoad: Pick<FluxerVoiceNodeLoad, 'mediaTransport'>;
	grants: Pick<VoiceOpsConnGrants, 'readStageGrant' | 'noteStageRole' | 'noteStageOwner'>;
}

export function createFluxerVoiceStageEngine(deps: FluxerVoiceStageEngineDeps): FluxerVoiceStageEngine {
	return {
		placeListeners: (room, requests, audioBps) => deps.tree.placeListeners(room, requests, audioBps),
		releasePlaces: (room, places) => deps.tree.releasePlaces(room, places),
		replaceDeadRoot: (room) => deps.tree.replaceDeadRoot(room),
		async treeNodes(room) {
			const stored = await deps.store.read(room);
			if (stored === null) return [];
			const {record} = stored;
			return Object.entries(record.nodes)
				.sort(([leftId, left], [rightId, right]) => left.depth - right.depth || leftId.localeCompare(rightId))
				.map(([serverId, node]) => ({serverId, regionId: node.region}));
		},
		async close(room, since) {
			const stored = await deps.store.read(room);
			if (stored === null) return 'none';
			if (since !== null && Object.values(stored.record.nodes).some((node) => node.pending_at >= since)) {
				return 'kept';
			}
			await deps.tree.close(room);
			return 'closed';
		},
		mediaTransport: (server) => deps.nodeLoad.mediaTransport(server),
		async noteRole(connectionId, channelId, role, publish, qos) {
			await deps.grants.noteStageRole(connectionId, channelId, role, publish, qos);
		},
		async noteOwner(connectionId, channelId, owner) {
			await deps.grants.noteStageOwner(connectionId, channelId, {regionId: owner.regionId, serverId: owner.serverId});
		},
		async connection(connectionId, channelId) {
			const grant = await deps.grants.readStageGrant(connectionId, channelId);
			if (grant?.stageRole === undefined) return null;
			return {role: grant.stageRole, owner: grant.server ?? null};
		},
	};
}

export const voiceOpsStageEngine: FluxerVoiceStageEngine = {
	async placeListeners(room, requests, audioBps) {
		const stage = voiceOpsRuntime()?.stage;
		if (stage === undefined || stage === null) {
			return requests.map((request) => ({key: request.key, status: 'engine_unavailable'}));
		}
		return stage.placeListeners(room, requests, audioBps);
	},
	async releasePlaces(room, places) {
		await voiceOpsRuntime()?.stage?.releasePlaces(room, places);
	},
	async treeNodes(room) {
		return (await voiceOpsRuntime()?.stage?.treeNodes(room)) ?? [];
	},
	async replaceDeadRoot(room) {
		await voiceOpsRuntime()?.stage?.replaceDeadRoot(room);
	},
	async close(room, since) {
		return (await voiceOpsRuntime()?.stage?.close(room, since)) ?? 'none';
	},
	mediaTransport(server) {
		return voiceOpsRuntime()?.stage?.mediaTransport(server) ?? null;
	},
	async noteRole(connectionId, channelId, role, publish, qos) {
		await voiceOpsRuntime()?.stage?.noteRole(connectionId, channelId, role, publish, qos);
	},
	async noteOwner(connectionId, channelId, owner) {
		await voiceOpsRuntime()?.stage?.noteOwner(connectionId, channelId, owner);
	},
	async connection(connectionId, channelId) {
		return (await voiceOpsRuntime()?.stage?.connection(connectionId, channelId)) ?? null;
	},
};

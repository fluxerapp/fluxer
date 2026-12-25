// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {getKVClient} from '@app/api/middleware/ServiceRegistry';
import {createOfflineVoiceOpsNodeStates} from '@app/api/voice/ops/VoiceOpsAdminBackend';
import {voiceOpsRuntime} from '@app/api/voice/ops/VoiceOpsHooks';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';

type VoiceOpsNodeRef = Pick<VoiceServerRecord, 'regionId' | 'serverId'>;

export function voiceOpsCordonsNodes(): boolean {
	return voiceOpsRuntime() !== null || Config.voice.enabled;
}

export async function setVoiceOpsNodeCordon(
	node: VoiceOpsNodeRef,
	cordoned: boolean,
	actor: string,
	reason: string | null,
): Promise<boolean> {
	const ops = voiceOpsRuntime();
	if (ops !== null) return ops.adminDraining(node, cordoned, actor, reason);
	if (!voiceOpsCordonsNodes()) return false;
	await createOfflineVoiceOpsNodeStates(getKVClient()).change(
		{regionId: node.regionId, serverId: node.serverId},
		{adminState: cordoned ? 'cordoned' : 'active', reason, by: actor},
	);
	return true;
}

export async function voiceOpsOperatorDrainingIds(nodes: ReadonlyArray<VoiceOpsNodeRef>): Promise<Set<string>> {
	const ops = voiceOpsRuntime();
	if (ops !== null) return new Set(nodes.filter((node) => ops.operatorDraining(node)).map((node) => node.serverId));
	if (nodes.length === 0 || !voiceOpsCordonsNodes()) return new Set();
	const states = createOfflineVoiceOpsNodeStates(getKVClient());
	await states.refresh(nodes.map((node) => ({regionId: node.regionId, serverId: node.serverId})));
	return new Set(
		nodes.filter((node) => states.cached(node.serverId).adminState !== 'active').map((node) => node.serverId),
	);
}

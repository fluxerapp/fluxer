// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceOpsConnGrants} from '@app/api/voice/ops/VoiceOpsConnGrants';
import type {VoiceOpsLegacyReplace} from '@app/api/voice/ops/VoiceOpsLegacyReplace';
import type {VoiceOpsTopologyRepair} from '@app/api/voice/ops/VoiceOpsTopologyRepair';
import {
	type VoiceRoomMoveLock,
	type VoiceRoomTopologyStore,
	voiceRoomOwnersHint,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';

export interface VoiceOpsOwnerSources {
	legacyReplace: Pick<VoiceOpsLegacyReplace, 'target'>;
	topology: Pick<VoiceRoomTopologyStore, 'read'>;
	restarts: Pick<VoiceOpsTopologyRepair, 'healRestarts'>;
	locks: Pick<VoiceRoomMoveLock, 'holder'>;
	grants: Pick<VoiceOpsConnGrants, 'cachedOwner'>;
	regionOf: (serverId: string) => {serverId: string; regionId: string} | null;
	now: () => number;
}

export async function voiceOpsOwnerFor(
	sources: VoiceOpsOwnerSources,
	room: string,
	userId: string,
	connectionId: string | null,
): Promise<{serverId: string; regionId: string} | null> {
	if (connectionId !== null) {
		const replacing = await sources.legacyReplace.target(connectionId, room);
		if (replacing !== null) return replacing;
	}
	const stored = await sources.topology.read(room);
	const hinted = stored === null ? null : voiceRoomOwnersHint(stored.record, userId, sources.now());
	if (stored !== null && hinted !== null && !(await sources.restarts.healRestarts(room, stored)).has(hinted)) {
		return sources.regionOf(hinted);
	}
	if (connectionId === null) return null;
	const fence = await sources.locks.holder(room);
	if (fence === null || fence.origin !== 'region_change') return null;
	const owner = await sources.grants.cachedOwner(connectionId);
	return owner === null ? null : sources.regionOf(owner);
}

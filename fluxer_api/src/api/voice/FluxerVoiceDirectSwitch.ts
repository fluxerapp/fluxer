// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import {Logger} from '@app/api/Logger';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {isDirectOn} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';

type ServerRef = Pick<VoiceServerRecord, 'regionId' | 'serverId'>;

const synced = new Map<string, string>();

function key(server: ServerRef): string {
	return `${server.regionId}/${server.serverId}`;
}

export function resyncDirectSwitch(): void {
	synced.clear();
}

export async function syncDirectSwitch(
	fluxerVoice: Pick<FluxerVoiceService, 'setDirectOnNodes'>,
	server: ServerRef,
	bootId: string | null,
): Promise<void> {
	if (bootId === null || synced.get(key(server)) === bootId) return;
	try {
		const enabled = isDirectOn(await getInstanceConfigRepository().getFluxerVoiceConfig());
		const reached = await fluxerVoice.setDirectOnNodes(
			[{regionId: server.regionId, serverId: server.serverId}],
			enabled,
		);
		if (reached === 1) synced.set(key(server), bootId);
	} catch (error) {
		Logger.debug({error, serverId: server.serverId}, 'Failed to sync the fluxer_voice direct switch');
	}
}

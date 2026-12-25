// SPDX-License-Identifier: AGPL-3.0-or-later

import {isVoiceBackend} from '@app/api/infrastructure/VoiceBackendRouter';
import {getKVClient, getLiveKitServiceInstance, getVoiceAvailabilityService} from '@app/api/middleware/ServiceRegistry';
import {singleton} from '@app/api/middleware/Singleton';
import {StageInstanceRepository} from '@app/api/stage/StageInstanceRepository';
import {StageRelayClient} from '@app/api/stage/StageRelayClient';
import {StageRoomAssigner} from '@app/api/stage/StageRoomAssigner';

export const getStageInstanceRepository = singleton(() => new StageInstanceRepository());
export const getStageRelayClient = singleton(
	() => new StageRelayClient(getKVClient()),
	(client) => client.stop(),
);

let cachedAssigner: StageRoomAssigner | null = null;

export function getStageRoomAssigner(): StageRoomAssigner | null {
	if (cachedAssigner) return cachedAssigner;
	const liveKitService = getLiveKitServiceInstance();
	const voiceAvailabilityService = getVoiceAvailabilityService();
	if (liveKitService === null || !isVoiceBackend(liveKitService) || voiceAvailabilityService === null) return null;
	cachedAssigner = new StageRoomAssigner(
		getKVClient(),
		liveKitService,
		voiceAvailabilityService,
		getStageRelayClient(),
	);
	return cachedAssigner;
}

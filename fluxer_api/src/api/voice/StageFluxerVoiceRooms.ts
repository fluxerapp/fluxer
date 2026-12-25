// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID} from '@app/api/BrandedTypes';
import type {IFluxerVoiceRoomStore} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import {voiceRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import type {StageFluxerVoiceRooms} from '@app/api/stage/StageService';
import type {FluxerVoiceStageEngine} from '@app/api/voice/FluxerVoiceStageEngine';
import {stageEnrolmentBasis} from '@app/api/voice/VoiceEngineDecision';

export interface StageFluxerVoiceRoomsDeps {
	stage: Pick<FluxerVoiceStageEngine, 'treeNodes' | 'close'>;
	affinity: Pick<IFluxerVoiceRoomStore, 'get'>;
	fluxerVoiceEnabled: () => Promise<boolean>;
	guildFeatures: (guildId: GuildID) => Promise<ReadonlySet<string> | undefined>;
	liveKitServers: () => boolean;
}

export function createStageFluxerVoiceRooms(deps: StageFluxerVoiceRoomsDeps): StageFluxerVoiceRooms {
	return {
		async runs(guildId, channelId) {
			if ((await deps.stage.treeNodes(voiceRoomName(guildId, channelId))).length > 0) return true;
			return (await deps.affinity.get(guildId, channelId)) !== null;
		},
		async enrolled(guildId) {
			if (!(await deps.fluxerVoiceEnabled())) return false;
			return stageEnrolmentBasis(await deps.guildFeatures(guildId), deps.liveKitServers()) !== null;
		},
		close: (guildId, channelId, since) => deps.stage.close(voiceRoomName(guildId, channelId), since),
	};
}

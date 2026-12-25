// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceStageGridCell} from '@app/features/voice/components/stage/VoiceStageGrid';
import {VoiceStageTile} from '@app/features/voice/components/stage/VoiceStageTile';
import type {VoiceGridStageEntry} from '@app/features/voice/components/VoiceParticipantConsolidation';

export function voiceStageGridCell(
	entry: VoiceGridStageEntry,
	guildId: string | null,
	channelId: string,
): VoiceStageGridCell {
	return {
		key: entry.key,
		leaving: entry.stage.leftAt !== null,
		reserved: entry.reserved,
		render: () => (
			<VoiceStageTile
				entry={entry.stage}
				guildId={guildId}
				channelId={channelId}
				data-flx="voice.stage.voice-stage-cells.voice-stage-tile"
			/>
		),
	};
}

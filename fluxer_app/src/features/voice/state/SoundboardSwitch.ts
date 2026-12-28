// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import ExperimentAssignments from '@app/features/experiment/state/ExperimentAssignments';
import Guilds from '@app/features/guild/state/Guilds';
import {isActiveRoomFluxerVoice} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {observable} from 'mobx';

const soundboardGuildIds = observable.set<string>();

export function isSoundboardEnabled(): boolean {
	return RuntimeConfig.getSnapshotOrNull()?.features.soundboard === true;
}

export function setSoundboardGuild(guildId: string, active: boolean): void {
	if (active) soundboardGuildIds.add(guildId);
	else soundboardGuildIds.delete(guildId);
}

export function clearSoundboardGuilds(): void {
	soundboardGuildIds.clear();
}

export function isSoundboardGuildActive(guildId: string | null | undefined): boolean {
	if (guildId == null || !isSoundboardEnabled()) return false;
	if (soundboardGuildIds.has(guildId)) return true;
	return Guilds.getGuild(guildId)?.features.has(GuildFeatures.FLUXER_VOICE) === true;
}

export function isSoundboardUserActive(): boolean {
	if (!isSoundboardEnabled()) return false;
	if (ExperimentAssignments.response.assignments.fluxer_voice?.soundboard === true) return true;
	return Guilds.getGuilds().some((guild) => !guild.visiting && isSoundboardGuildActive(guild.id));
}

export function isSoundboardCallActive(): boolean {
	return isSoundboardEnabled() && isActiveRoomFluxerVoice();
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {LimitResolver} from '@app/features/app/utils/LimitResolverAdapter';
import {isLimitToggleEnabled} from '@app/features/app/utils/LimitUtils';
import {getVoiceContextEntranceSoundScope} from '@app/features/notification/utils/EntranceSoundScopes';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import UserGuildSettings from '@app/features/user/state/UserGuildSettings';
import Users from '@app/features/user/state/Users';
import {sendCustomCallSound} from '@app/features/voice/commands/SoundboardCommands';
import {getVoiceConnectionContextFromMediaEngine} from '@app/features/voice/engine/VoiceMediaEngineBridge';
import voiceEngineV2AppVoiceStateAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppVoiceStateAdapter';
import EntranceSoundLibrary from '@app/features/voice/state/EntranceSoundLibrary';
import {isSoundboardCallActive, isSoundboardUserActive} from '@app/features/voice/state/SoundboardSwitch';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';

const logger = new Logger('VoiceEntranceSoundRequest');

function hasEntranceSoundsPerk(): boolean {
	return isLimitToggleEnabled(
		{feature_voice_entrance_sounds: LimitResolver.resolve({key: 'feature_voice_entrance_sounds', fallback: 0})},
		'feature_voice_entrance_sounds',
	);
}

export async function requestEntranceSoundPlay(): Promise<void> {
	const connection = getVoiceConnectionContextFromMediaEngine();
	const channelId = connection?.channelId ?? null;
	if (!channelId) return;
	if (!hasEntranceSoundsPerk()) return;
	if (!EntranceSoundLibrary.loaded) {
		await EntranceSoundLibrary.load().catch((error) => {
			logger.debug('Entrance sound library load rejected, continuing without sound', {error});
		});
	}
	const scope = getVoiceContextEntranceSoundScope(connection?.guildId ?? null);
	const resolved = EntranceSoundLibrary.resolveForScope(scope);
	if (!resolved) return;
	try {
		await http.post(Endpoints.VOICE_CHANNEL_ENTRANCE_SOUND(channelId), {body: {sound_id: resolved.sound.id}});
		logger.debug('Entrance sound play requested', {soundId: resolved.sound.id, scopeKind: resolved.scope.kind});
	} catch (error) {
		logger.warn('Failed to request entrance sound play', {error});
	}
}

export async function requestOwnEntranceSound(): Promise<void> {
	if (!isSoundboardCallActive() || !isSoundboardUserActive()) {
		await requestEntranceSoundPlay();
		return;
	}
	const connection = getVoiceConnectionContextFromMediaEngine();
	const channelId = connection?.channelId ?? null;
	const guildId = connection?.guildId ?? null;
	if (!channelId || !guildId || isStageChannelId(channelId)) return;
	if (!hasEntranceSoundsPerk()) return;
	if (UserGuildSettings.getJoinSound(guildId) === null && UserGuildSettings.getJoinSound(null) === null) return;
	const userId = Users.currentUserId;
	if (!userId) return;
	const ownOtherDeviceHere = Object.values(
		voiceEngineV2AppVoiceStateAdapter.getAllVoiceStatesInChannel(guildId, channelId),
	).some((state) => state.user_id === userId && state.connection_id !== connection?.connectionId);
	if (ownOtherDeviceHere) return;
	try {
		await sendCustomCallSound(channelId);
	} catch (error) {
		logger.warn('Failed to send the entrance sound', {error});
	}
}

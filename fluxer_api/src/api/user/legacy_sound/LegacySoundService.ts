// SPDX-License-Identifier: AGPL-3.0-or-later

import type {LegacySoundID, UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {IAssetDeletionQueue} from '@app/api/infrastructure/IAssetDeletionQueue';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import {Logger} from '@app/api/Logger';
import type {LegacySound} from '@app/api/models/LegacySound';
import {
	type LegacySoundRepository,
	legacySoundSourceKey,
	legacySoundStorageKey,
} from '@app/api/user/legacy_sound/LegacySoundRepository';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {dispatchUserGuildSettingsUpdate} from '@app/api/user/UserGuildSettingsThreadView';
import {UnknownGuildSoundboardSoundError} from '@fluxer/errors/src/domains/guild/UnknownGuildSoundboardSoundError';
import type {SoundboardSoundResponse} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';

function mapLegacySoundToResponse(sound: LegacySound): SoundboardSoundResponse {
	return {
		sound_id: sound.soundId.toString(),
		name: sound.name,
		volume: 1,
		emoji_id: null,
		emoji_name: null,
		available: true,
		user_id: sound.userId.toString(),
	};
}

export class LegacySoundService {
	constructor(
		private readonly repository: LegacySoundRepository,
		private readonly userRepository: UserRepository,
		private readonly storageService: IStorageService,
		private readonly assetDeletionQueue: IAssetDeletionQueue,
		private readonly gatewayService: IGatewayService,
	) {}

	async listSounds(userId: UserID): Promise<Array<SoundboardSoundResponse>> {
		const sounds = await this.repository.listSounds(userId);
		return sounds.map(mapLegacySoundToResponse);
	}

	async deleteSound(userId: UserID, soundId: LegacySoundID): Promise<void> {
		const sound = await this.repository.getSound(userId, soundId);
		if (!sound) throw new UnknownGuildSoundboardSoundError();
		await this.repository.deleteSound(userId, soundId);
		await this.clearJoinSoundRefs(userId, soundId);
		const remaining = await this.repository.listSounds(userId);
		const sourceKey = legacySoundSourceKey(sound);
		const keys = [legacySoundStorageKey(sound)];
		if (!remaining.some((other) => legacySoundSourceKey(other) === sourceKey)) keys.push(sourceKey);
		await Promise.all(keys.map((key) => this.deleteObject(key)));
		await this.assetDeletionQueue
			.queueCdnPurge(`${Config.endpoints.media}/${legacySoundStorageKey(sound)}`)
			.catch((error) => Logger.warn({error, soundId: soundId.toString()}, 'Failed to queue legacy sound CDN purge'));
	}

	private async clearJoinSoundRefs(userId: UserID, soundId: LegacySoundID): Promise<void> {
		const rows = await this.userRepository.findAllGuildSettings(userId);
		for (const settings of rows) {
			if (settings.joinSoundGuildId !== 0n || String(settings.joinSoundId) !== String(soundId)) continue;
			const updated = await this.userRepository.upsertGuildSettings({
				...settings.toRow(),
				join_sound_id: null,
				join_sound_guild_id: null,
			});
			await dispatchUserGuildSettingsUpdate(this.gatewayService, userId, updated);
		}
	}

	private async deleteObject(key: string): Promise<void> {
		await this.storageService.deleteObject(Config.s3.buckets.cdn, key).catch((error) => {
			Logger.error({error, key}, 'Failed to delete legacy sound object');
		});
	}
}

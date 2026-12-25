// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	createGuildID,
	createLegacySoundID,
	createSoundboardSoundID,
	type GuildID,
	type UserID,
} from '@app/api/BrandedTypes';
import {availableSoundboardSoundIds} from '@app/api/guild/GuildModel';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {resolveGuildSoundboardSlots} from '@app/api/guild/services/content/ExpressionHelpers';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {resolveLimitSafe} from '@app/api/limits/LimitConfigUtils';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import type {GuildSoundboardSound} from '@app/api/models/GuildSoundboardSound';
import type {LegacySound} from '@app/api/models/LegacySound';
import type {User} from '@app/api/models/User';
import type {LegacySoundRepository} from '@app/api/user/legacy_sound/LegacySoundRepository';
import {findDefaultSoundboardSound} from '@app/api/voice/soundboard/SoundboardDefaultSounds';
import type {SoundboardDefaultSound} from '@fluxer/constants/src/SoundboardDefaultSounds';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {UnknownGuildSoundboardSoundError} from '@fluxer/errors/src/domains/guild/UnknownGuildSoundboardSoundError';
import type {JoinSound} from '@fluxer/schema/src/domains/user/JoinSoundSchemas';

export type ResolvedSoundboardSound =
	| {kind: 'default'; sound: SoundboardDefaultSound}
	| {kind: 'guild'; sound: GuildSoundboardSound}
	| {kind: 'legacy'; sound: LegacySound};

type SoundboardPerk = 'feature_global_expressions' | 'feature_voice_entrance_sounds';

export class SoundboardSoundAccess {
	constructor(
		private readonly guildRepository: GuildRepository,
		private readonly legacySoundRepository: LegacySoundRepository,
		private readonly limitConfigService: LimitConfigService,
	) {}

	hasPerk(user: User | null, perk: SoundboardPerk): boolean {
		const context = createLimitMatchContext({user});
		return resolveLimitSafe(this.limitConfigService.getConfigSnapshot(), context, perk, 0) !== 0;
	}

	async resolvePlayable(soundId: bigint, sourceGuildId: bigint | null): Promise<ResolvedSoundboardSound | null> {
		const defaultSound = findDefaultSoundboardSound(soundId);
		if (defaultSound) return {kind: 'default', sound: defaultSound};
		return this.resolveGuildSound(soundId, sourceGuildId);
	}

	private async resolveGuildSound(
		soundId: bigint,
		sourceGuildId: bigint | null,
	): Promise<ResolvedSoundboardSound | null> {
		const id = createSoundboardSoundID(soundId);
		const sound =
			sourceGuildId === null
				? await this.guildRepository.getSoundboardSoundById(id)
				: await this.guildRepository.getSoundboardSound(createGuildID(sourceGuildId), id);
		if (!sound || !(await this.isAvailable(sound))) return null;
		return {kind: 'guild', sound};
	}

	async resolveJoinSound(userId: UserID, joinSound: JoinSound): Promise<ResolvedSoundboardSound | null> {
		const soundId = BigInt(joinSound.sound_id);
		const guildId = BigInt(joinSound.guild_id);
		if (guildId === 0n) {
			const defaultSound = findDefaultSoundboardSound(soundId);
			if (defaultSound) return {kind: 'default', sound: defaultSound};
			const legacy = await this.legacySoundRepository.getSound(userId, createLegacySoundID(soundId));
			return legacy ? {kind: 'legacy', sound: legacy} : null;
		}
		return this.resolveGuildSound(soundId, guildId);
	}

	async assertJoinSoundAllowed(params: {
		user: User | null;
		userId: UserID;
		scopeGuildId: GuildID | null;
		joinSound: JoinSound;
	}): Promise<void> {
		const {user, userId, scopeGuildId, joinSound} = params;
		if (!this.hasPerk(user, 'feature_voice_entrance_sounds')) throw new MissingPermissionsError();
		const resolved = await this.resolveJoinSound(userId, joinSound);
		if (!resolved) throw new UnknownGuildSoundboardSoundError();
		if (resolved.kind !== 'guild') return;
		await this.assertGuildSoundUsable({user, userId, sound: resolved.sound, targetGuildId: scopeGuildId});
	}

	async assertGuildSoundUsable(params: {
		user: User | null;
		userId: UserID;
		sound: GuildSoundboardSound;
		targetGuildId: GuildID | null;
	}): Promise<void> {
		const {user, userId, sound, targetGuildId} = params;
		if (targetGuildId === sound.guildId) return;
		if (!this.hasPerk(user, 'feature_global_expressions')) throw new MissingPermissionsError();
		if (!(await this.guildRepository.getMember(sound.guildId, userId))) throw new MissingPermissionsError();
	}

	private async isAvailable(sound: GuildSoundboardSound): Promise<boolean> {
		const guild = await this.guildRepository.findUnique(sound.guildId);
		if (!guild) return false;
		const sounds = await this.guildRepository.listSoundboardSounds(sound.guildId);
		const slots = resolveGuildSoundboardSlots(this.limitConfigService, guild.features);
		return availableSoundboardSoundIds(sounds, slots).has(sound.id);
	}
}

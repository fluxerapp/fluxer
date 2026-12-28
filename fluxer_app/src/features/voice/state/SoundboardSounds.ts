// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {ResettableStates} from '@app/features/app/state/ResettableStates';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {
	clearSoundboardGuilds,
	isSoundboardGuildActive,
	setSoundboardGuild,
} from '@app/features/voice/state/SoundboardSwitch';
import type {SoundboardSoundResponse} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';
import {makeAutoObservable, observable, runInAction} from 'mobx';

const logger = new Logger('SoundboardSounds');
const REQUEST_RETRY_MS = 10_000;

export const SOUNDBOARD_DEFAULT_GUILD_ID = '0';

export interface SoundboardSound {
	readonly soundId: string;
	readonly name: string;
	readonly volume: number;
	readonly emojiId: string | null;
	readonly emojiName: string | null;
	readonly guildId: string | null;
	readonly available: boolean;
	readonly userId: string | null;
}

export type SoundboardSoundWire = Pick<
	SoundboardSoundResponse,
	'sound_id' | 'name' | 'volume' | 'emoji_id' | 'emoji_name'
> &
	Partial<Pick<SoundboardSoundResponse, 'guild_id' | 'available' | 'user_id' | 'user'>>;

export function soundboardSoundFromWire(wire: SoundboardSoundWire, guildId: string | null = null): SoundboardSound {
	return {
		soundId: wire.sound_id,
		name: wire.name,
		volume: wire.volume,
		emojiId: wire.emoji_id ?? null,
		emojiName: wire.emoji_name ?? null,
		guildId: wire.guild_id ?? guildId,
		available: wire.available ?? true,
		userId: wire.user_id ?? wire.user?.id ?? null,
	};
}

export function soundboardSoundGuildKey(sound: SoundboardSound): string {
	return sound.guildId ?? SOUNDBOARD_DEFAULT_GUILD_ID;
}

class SoundboardSounds {
	private readonly guildSounds = observable.map<string, ReadonlyArray<SoundboardSound>>(undefined, {deep: false});
	private readonly requestedAt = new Map<string, number>();
	defaultSounds: ReadonlyArray<SoundboardSound> = [];
	defaultsLoaded = false;
	legacySounds: ReadonlyArray<SoundboardSound> = [];
	legacyLoaded = false;
	private defaultsPromise: Promise<void> | null = null;
	private legacyPromise: Promise<void> | null = null;

	constructor() {
		makeAutoObservable<this, 'requestedAt' | 'defaultsPromise' | 'legacyPromise'>(
			this,
			{requestedAt: false, defaultsPromise: false, legacyPromise: false},
			{autoBind: true},
		);
	}

	getGuildSounds(guildId: string): ReadonlyArray<SoundboardSound> {
		return this.guildSounds.get(guildId) ?? [];
	}

	handleGuildCreate(
		guildId: string,
		sounds: ReadonlyArray<SoundboardSoundWire> | undefined,
		active: boolean | undefined,
	): void {
		setSoundboardGuild(guildId, active === true);
		if (active === true) {
			this.replaceGuildSounds(guildId, sounds ?? []);
			return;
		}
		this.guildSounds.delete(guildId);
		this.requestedAt.delete(guildId);
	}

	handleGuildUpdate(guildId: string, active: boolean): void {
		setSoundboardGuild(guildId, active);
		if (active) return;
		this.guildSounds.delete(guildId);
		this.requestedAt.delete(guildId);
	}

	handleGuildDelete(guildId: string): void {
		setSoundboardGuild(guildId, false);
		this.guildSounds.delete(guildId);
		this.requestedAt.delete(guildId);
	}

	handleSoundsUpdate(guildId: string, sounds: ReadonlyArray<SoundboardSoundWire>): void {
		setSoundboardGuild(guildId, true);
		this.handleSoundUpsert(guildId, sounds);
	}

	handleSoundboardSounds(guildId: string, sounds: ReadonlyArray<SoundboardSoundWire>): void {
		this.replaceGuildSounds(guildId, sounds);
	}

	handleSoundUpsert(guildId: string, sounds: ReadonlyArray<SoundboardSoundWire>): void {
		const loaded = this.guildSounds.get(guildId);
		if (!loaded) return;
		const current = [...loaded];
		for (const wire of sounds) {
			const sound = soundboardSoundFromWire(wire, guildId);
			const index = current.findIndex((existing) => existing.soundId === sound.soundId);
			if (index === -1) current.push(sound);
			else current[index] = sound;
		}
		this.guildSounds.set(guildId, current);
	}

	handleSoundDelete(guildId: string, soundId: string): void {
		const current = this.guildSounds.get(guildId);
		if (!current) return;
		this.guildSounds.set(
			guildId,
			current.filter((sound) => sound.soundId !== soundId),
		);
	}

	requestGuildSounds(guildIds: ReadonlyArray<string>): void {
		const now = Date.now();
		const wanted = guildIds.filter((guildId) => {
			if (!isSoundboardGuildActive(guildId) || this.guildSounds.has(guildId)) return false;
			const askedAt = this.requestedAt.get(guildId);
			return askedAt === undefined || now - askedAt >= REQUEST_RETRY_MS;
		});
		if (wanted.length === 0) return;
		const socket = GatewaySessions.foregroundConnection.socket;
		if (!socket?.requestSoundboardSounds(wanted)) return;
		for (const guildId of wanted) this.requestedAt.set(guildId, now);
	}

	loadDefaultSounds(): Promise<void> {
		if (this.defaultsLoaded) return Promise.resolve();
		this.defaultsPromise ??= http
			.get<ReadonlyArray<SoundboardSoundWire>>(Endpoints.SOUNDBOARD_DEFAULT_SOUNDS)
			.then((response) => {
				runInAction(() => {
					this.defaultSounds = response.body.map((wire) => soundboardSoundFromWire(wire));
					this.defaultsLoaded = true;
				});
			})
			.catch((error: unknown) => {
				logger.warn('Failed to load the default soundboard sounds', {error});
			})
			.finally(() => {
				this.defaultsPromise = null;
			});
		return this.defaultsPromise;
	}

	loadLegacySounds(): Promise<void> {
		this.legacyPromise ??= http
			.get<ReadonlyArray<SoundboardSoundWire>>(Endpoints.USER_LEGACY_SOUNDS)
			.then((response) => {
				runInAction(() => {
					this.legacySounds = response.body.map((wire) => soundboardSoundFromWire(wire));
					this.legacyLoaded = true;
				});
			})
			.catch((error: unknown) => {
				logger.warn('Failed to load the earlier entrance sounds', {error});
			})
			.finally(() => {
				this.legacyPromise = null;
			});
		return this.legacyPromise;
	}

	async deleteLegacySound(soundId: string): Promise<void> {
		await http.delete(Endpoints.USER_LEGACY_SOUND(soundId));
		runInAction(() => {
			this.legacySounds = this.legacySounds.filter((sound) => sound.soundId !== soundId);
		});
	}

	reset(): void {
		clearSoundboardGuilds();
		this.guildSounds.clear();
		this.requestedAt.clear();
		this.defaultSounds = [];
		this.defaultsLoaded = false;
		this.legacySounds = [];
		this.legacyLoaded = false;
	}

	private replaceGuildSounds(guildId: string, sounds: ReadonlyArray<SoundboardSoundWire>): void {
		this.requestedAt.delete(guildId);
		this.guildSounds.set(
			guildId,
			sounds.map((wire) => soundboardSoundFromWire(wire, guildId)),
		);
	}
}

const soundboardSounds = new SoundboardSounds();
ResettableStates.register(soundboardSounds, soundboardSounds.reset);
export default soundboardSounds;

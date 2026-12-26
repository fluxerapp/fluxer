// SPDX-License-Identifier: AGPL-3.0-or-later

import {BUILT_IN_MODS} from '@app/features/mods/builtin/BuiltInMods';
import * as ModDb from '@app/features/mods/ModDb';
import {readModPackage, trackFromFile} from '@app/features/mods/ModPackage';
import {setModSoundResolver} from '@app/features/mods/ModSoundRegistry';
import type {Mod, ModPart, ModTrack} from '@app/features/mods/ModTypes';
import type {SoundType} from '@app/features/notification/utils/SoundUtils';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {makeAutoObservable, observableRef, runInAction} from 'mobx';

const logger = new Logger('Mods');
const STORAGE_KEY = 'fluxer:mods:settings';

interface ModSettings {
	activeModId: string | null;
	currentTrackId: string | null;
	musicPlaying: boolean;
	volume: number;
	parts: Record<ModPart, boolean>;
	pauseInCalls: boolean;
	pauseWhenUnfocused: boolean;
	showMusicButton: boolean;
	libraryRevision: number;
}

const DEFAULT_SETTINGS: ModSettings = {
	activeModId: null,
	currentTrackId: null,
	musicPlaying: false,
	volume: 40,
	parts: {music: true, theme: true, sounds: true},
	pauseInCalls: true,
	pauseWhenUnfocused: false,
	showMusicButton: true,
	libraryRevision: 0,
};

function readBoolean(value: unknown, fallback: boolean): boolean {
	return typeof value === 'boolean' ? value : fallback;
}

function readId(value: unknown): string | null {
	return typeof value === 'string' && value ? value : null;
}

function readSettings(): ModSettings {
	try {
		const parsed: unknown = JSON.parse(AppStorage.getItem(STORAGE_KEY) ?? '{}');
		if (!isRecord(parsed)) return DEFAULT_SETTINGS;
		const parts = isRecord(parsed.parts) ? parsed.parts : {};
		const volume = typeof parsed.volume === 'number' && Number.isFinite(parsed.volume) ? parsed.volume : 40;
		return {
			activeModId: readId(parsed.activeModId),
			currentTrackId: readId(parsed.currentTrackId),
			musicPlaying: readBoolean(parsed.musicPlaying, false),
			volume: Math.min(100, Math.max(0, volume)),
			parts: {
				music: readBoolean(parts.music, true),
				theme: readBoolean(parts.theme, true),
				sounds: readBoolean(parts.sounds, true),
			},
			pauseInCalls: readBoolean(parsed.pauseInCalls, true),
			pauseWhenUnfocused: readBoolean(parsed.pauseWhenUnfocused, false),
			showMusicButton: readBoolean(parsed.showMusicButton, true),
			libraryRevision: typeof parsed.libraryRevision === 'number' ? parsed.libraryRevision : 0,
		};
	} catch (error) {
		logger.warn('Failed to read mod settings', error);
		return DEFAULT_SETTINGS;
	}
}

class Mods {
	settings: ModSettings = readSettings();
	importedMods: Array<Mod> = [];
	ownTracks: Array<ModTrack> = [];
	loadFailed = false;
	private soundUrls = new Map<string, string>();
	private started = false;

	constructor() {
		makeAutoObservable<this, 'soundUrls' | 'started'>(
			this,
			{
				importedMods: observableRef,
				ownTracks: observableRef,
				settings: observableRef,
				soundUrls: false,
				started: false,
			},
			{autoBind: true},
		);
		setModSoundResolver(this.resolveSoundUrl);
	}

	get mods(): Array<Mod> {
		return [...BUILT_IN_MODS, ...this.importedMods];
	}

	get activeMod(): Mod | null {
		return this.mods.find((mod) => mod.id === this.settings.activeModId) ?? null;
	}

	get modTracks(): Array<ModTrack> {
		return this.settings.parts.music ? (this.activeMod?.tracks ?? []) : [];
	}

	get tracks(): Array<ModTrack> {
		return [...this.modTracks, ...this.ownTracks];
	}

	get currentTrack(): ModTrack | null {
		return this.tracks.find((track) => track.id === this.settings.currentTrackId) ?? this.tracks[0] ?? null;
	}

	get themeCss(): string {
		return this.settings.parts.theme ? (this.activeMod?.themeCss ?? '') : '';
	}

	start(): void {
		if (this.started) return;
		this.started = true;
		void this.loadLibrary();
		AppStorage.subscribe(
			(event) => {
				if (event.key !== null && event.key !== STORAGE_KEY) return;
				const previous = this.settings.libraryRevision;
				runInAction(() => {
					this.settings = readSettings();
				});
				if (this.settings.libraryRevision !== previous) void this.loadLibrary();
			},
			{source: 'external'},
		);
	}

	update(changes: Partial<ModSettings>): void {
		this.settings = {...this.settings, ...changes};
		try {
			AppStorage.setItem(STORAGE_KEY, JSON.stringify(this.settings));
		} catch (error) {
			logger.warn('Failed to save mod settings', error);
		}
	}

	setPart(part: ModPart, enabled: boolean): void {
		this.update({parts: {...this.settings.parts, [part]: enabled}});
	}

	setActiveMod(id: string | null): void {
		const mod = this.mods.find((candidate) => candidate.id === id) ?? null;
		const firstTrack = this.settings.parts.music ? mod?.tracks[0] : undefined;
		const wasPlayingOwnTrack = this.ownTracks.some((track) => track.id === this.settings.currentTrackId);
		this.update({
			activeModId: mod?.id ?? null,
			...(firstTrack
				? {currentTrackId: firstTrack.id, musicPlaying: true}
				: {musicPlaying: this.settings.musicPlaying && wasPlayingOwnTrack}),
		});
	}

	playTrack(id: string): void {
		this.update({currentTrackId: id, musicPlaying: true});
	}

	togglePlaying(): void {
		this.update({musicPlaying: !this.settings.musicPlaying && this.currentTrack !== null});
	}

	skip(): void {
		const current = this.currentTrack;
		if (!current) return;
		const next = this.tracks[(this.tracks.indexOf(current) + 1) % this.tracks.length];
		if (next) this.update({currentTrackId: next.id});
	}

	async importMod(file: File): Promise<Mod> {
		const mod = await readModPackage(file);
		const older = this.importedMods.find((existing) => existing.name === mod.name && existing.author === mod.author);
		if (older) mod.id = older.id;
		await ModDb.saveMod(mod);
		runInAction(() => {
			this.forgetSoundUrls(mod.id);
			this.importedMods = [...this.importedMods.filter((existing) => existing.id !== mod.id), mod];
			this.setActiveMod(mod.id);
			this.markLibraryChanged();
		});
		return mod;
	}

	async deleteMod(id: string): Promise<void> {
		await ModDb.deleteMod(id);
		runInAction(() => {
			if (this.settings.activeModId === id) this.setActiveMod(null);
			this.forgetSoundUrls(id);
			this.importedMods = this.importedMods.filter((mod) => mod.id !== id);
			this.markLibraryChanged();
		});
	}

	async addTracks(files: ReadonlyArray<File>): Promise<void> {
		const added = files.map(trackFromFile);
		for (const track of added) await ModDb.saveTrack(track);
		runInAction(() => {
			this.ownTracks = [...this.ownTracks, ...added];
			this.markLibraryChanged();
		});
	}

	async deleteTrack(id: string): Promise<void> {
		await ModDb.deleteTrack(id);
		runInAction(() => {
			this.ownTracks = this.ownTracks.filter((track) => track.id !== id);
			this.markLibraryChanged();
		});
	}

	private markLibraryChanged(): void {
		this.update({libraryRevision: this.settings.libraryRevision + 1});
	}

	private async loadLibrary(): Promise<void> {
		try {
			const [mods, tracks] = await Promise.all([ModDb.listMods(), ModDb.listTracks()]);
			runInAction(() => {
				this.importedMods = mods.sort((a, b) => a.name.localeCompare(b.name));
				this.ownTracks = tracks.sort((a, b) => a.title.localeCompare(b.title));
				this.loadFailed = false;
			});
		} catch (error) {
			logger.warn('Failed to load the mod library', error);
			runInAction(() => {
				this.loadFailed = true;
			});
		}
	}

	private forgetSoundUrls(modId: string): void {
		for (const [key, url] of this.soundUrls) {
			if (!key.startsWith(`${modId}:`)) continue;
			URL.revokeObjectURL(url);
			this.soundUrls.delete(key);
		}
	}

	private resolveSoundUrl(soundType: string): string | null {
		const mod = this.activeMod;
		const sound = this.settings.parts.sounds ? mod?.sounds[soundType as SoundType] : undefined;
		if (!mod || !sound) return null;
		if ('url' in sound) return sound.url;
		const key = `${mod.id}:${soundType}`;
		const url = this.soundUrls.get(key) ?? URL.createObjectURL(sound.blob);
		this.soundUrls.set(key, url);
		return url;
	}
}

export default new Mods();

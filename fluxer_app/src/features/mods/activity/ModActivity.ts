// SPDX-License-Identifier: AGPL-3.0-or-later

import Authentication from '@app/features/auth/state/Authentication';
import Mods from '@app/features/mods/state/Mods';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import * as UserSettingsCommands from '@app/features/user/commands/UserSettingsCommands';
import {type CustomStatus, normalizeCustomStatus} from '@app/features/user/state/CustomStatus';
import UserSettings from '@app/features/user/state/UserSettings';
import type {ModActivityProgram} from '@fluxer/desktop_ipc/src/ModActivityContract';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {makeAutoObservable, reaction, runInAction} from 'mobx';

const logger = new Logger('ModActivity');
const SETTINGS_KEY = 'fluxer:mods:activity';
const RESTORE_KEY = 'fluxer:mods:activity-restore';
const LOCK_NAME = 'fluxer-mods-activity';
const CHECK_INTERVAL_MS = 20_000;
const SETTLE_MS = 4_000;
/** The status clears itself if Fluxer closes mid-game, so it is given an end time and renewed while the game runs. */
const STATUS_LIFETIME_MS = 2 * 60 * 60 * 1000;
const RENEW_BEFORE_MS = 30 * 60 * 1000;

interface ActivitySettings {
	showGames: boolean;
	showMusic: boolean;
	programs: Array<ModActivityProgram>;
	hidden: Array<string>;
}

interface RestorePoint {
	userId: string;
	text: string;
	previous: CustomStatus | null;
}

const DEFAULT_SETTINGS: ActivitySettings = {showGames: false, showMusic: false, programs: [], hidden: []};

function readStored(key: string): Record<string, unknown> {
	try {
		const parsed: unknown = JSON.parse(AppStorage.getItem(key) ?? '{}');
		return isRecord(parsed) ? parsed : {};
	} catch {
		return {};
	}
}

function readSettings(): ActivitySettings {
	const stored = readStored(SETTINGS_KEY);
	return {
		showGames: stored.showGames === true,
		showMusic: stored.showMusic === true,
		programs: Array.isArray(stored.programs)
			? stored.programs.filter(
					(entry): entry is ModActivityProgram =>
						isRecord(entry) && typeof entry.process === 'string' && typeof entry.name === 'string',
				)
			: [],
		hidden: Array.isArray(stored.hidden)
			? stored.hidden.filter((name): name is string => typeof name === 'string')
			: [],
	};
}

class ModActivity {
	settings: ActivitySettings = {...DEFAULT_SETTINGS, ...readSettings()};
	/** What was found last, including games the user chose to hide. */
	detectedGame: string | null = null;
	private started = false;
	private timer: ReturnType<typeof setInterval> | null = null;
	private settle: ReturnType<typeof setTimeout> | null = null;
	private applying: Promise<void> = Promise.resolve();

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	get canDetectGames(): boolean {
		return Boolean(getElectronAPI()?.modActivity);
	}

	/** The status that should be showing right now, or null when the user's own status should. */
	get wanted(): {text: string; emojiName: string} | null {
		const {showGames, showMusic, hidden} = this.settings;
		const game = this.detectedGame;
		if (showGames && game && !hidden.includes(game)) return {text: `Playing ${game}`, emojiName: '🎮'};
		const track = Mods.settings.musicPlaying ? Mods.currentTrack : null;
		return showMusic && track ? {text: `Listening to ${track.title}`, emojiName: '🎧'} : null;
	}

	start(): void {
		if (this.started) return;
		this.started = true;
		// Only one window may touch the status, or two of them would keep replacing each other's.
		if (navigator.locks) {
			void navigator.locks.request(LOCK_NAME, () => {
				this.run();
				return new Promise<void>(() => {});
			});
		} else {
			this.run();
		}
	}

	update(changes: Partial<ActivitySettings>): void {
		this.settings = {...this.settings, ...changes};
		AppStorage.setItem(SETTINGS_KEY, JSON.stringify(this.settings));
	}

	addProgram(program: ModActivityProgram): void {
		const programs = this.settings.programs.filter((entry) => entry.process !== program.process);
		this.update({programs: [...programs, program]});
		void this.check();
	}

	removeProgram(process: string): void {
		this.update({programs: this.settings.programs.filter((entry) => entry.process !== process)});
		void this.check();
	}

	setHidden(name: string, hidden: boolean): void {
		const others = this.settings.hidden.filter((entry) => entry !== name);
		this.update({hidden: hidden ? [...others, name] : others});
	}

	private run(): void {
		AppStorage.subscribe(
			(event) => {
				if (event.key !== null && event.key !== SETTINGS_KEY) return;
				runInAction(() => {
					this.settings = readSettings();
				});
			},
			{source: 'external'},
		);
		reaction(
			() => this.settings.showGames && this.canDetectGames,
			(enabled) => {
				if (this.timer !== null) clearInterval(this.timer);
				this.timer = enabled ? setInterval(() => void this.check(), CHECK_INTERVAL_MS) : null;
				if (enabled) void this.check();
				else runInAction(() => (this.detectedGame = null));
			},
			{fireImmediately: true},
		);
		reaction(
			() => [this.wanted?.text, Authentication.currentUserId, UserSettings.isHydrated()],
			() => this.scheduleApply(),
			{fireImmediately: true},
		);
	}

	private async check(): Promise<void> {
		const api = getElectronAPI()?.modActivity;
		if (!api || !this.settings.showGames) return;
		try {
			const programs = this.settings.programs.map(({process, name}) => ({process, name}));
			const game = await api.findGame(programs);
			runInAction(() => {
				this.detectedGame = this.settings.showGames ? game : null;
			});
			this.renewIfNeeded();
		} catch (error) {
			logger.warn('Failed to look for a running game', error);
		}
	}

	private renewIfNeeded(): void {
		const {customStatus} = UserSettings;
		if (!this.wanted || customStatus?.text !== this.wanted.text || !customStatus.expiresAt) return;
		if (Date.parse(customStatus.expiresAt) - Date.now() < RENEW_BEFORE_MS) this.scheduleApply(true);
	}

	private scheduleApply(renew = false): void {
		if (this.settle !== null) clearTimeout(this.settle);
		this.settle = setTimeout(() => {
			this.settle = null;
			this.applying = this.applying
				.then(() => this.apply(renew))
				.catch((error: unknown) => logger.warn('Failed to change your status', error));
		}, SETTLE_MS);
	}

	private async apply(renew: boolean): Promise<void> {
		const userId = Authentication.currentUserId;
		if (!userId || !UserSettings.isHydrated()) return;
		const stored = readStored(RESTORE_KEY);
		const restore: RestorePoint | null =
			stored.userId === userId && typeof stored.text === 'string'
				? {userId, text: stored.text, previous: (stored.previous as CustomStatus | null) ?? null}
				: null;
		const current = normalizeCustomStatus(UserSettings.customStatus);
		const showingOurs = restore !== null && current?.text === restore.text;
		const wanted = this.wanted;
		if (wanted) {
			if (showingOurs && current?.text === wanted.text && !renew) return;
			// The user picked a status themselves while this activity was showing. Theirs wins until the activity changes.
			if (restore && !showingOurs && restore.text === wanted.text) return;
			const previous = showingOurs ? restore.previous : current;
			AppStorage.setItem(RESTORE_KEY, JSON.stringify({userId, text: wanted.text, previous}));
			await UserSettingsCommands.update({
				customStatus: {
					text: wanted.text,
					emojiId: null,
					emojiName: wanted.emojiName,
					expiresAt: new Date(Date.now() + STATUS_LIFETIME_MS).toISOString(),
				},
			});
			return;
		}
		if (!restore) return;
		if (showingOurs || current === null) {
			const previous = normalizeCustomStatus(restore.previous);
			if (showingOurs || previous) await UserSettingsCommands.update({customStatus: previous});
		}
		AppStorage.removeItem(RESTORE_KEY);
	}
}

export default new ModActivity();

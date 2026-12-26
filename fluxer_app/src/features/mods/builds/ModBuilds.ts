// SPDX-License-Identifier: AGPL-3.0-or-later

import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import {
	compareModBuildVersions,
	type ModBuild,
	type ModBuildProgress,
	type ModBuildsAPI,
	type ModBuildsFailure,
	type ModBuildsState,
	parseModBuildsRepo,
} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {makeAutoObservable, runInAction} from 'mobx';

const logger = new Logger('ModBuilds');
const ANNOUNCED_KEY = 'fluxer:mods:announced-build';
const CONFIRM_DELAY_MS = 5_000;
const FIRST_CHECK_MS = 30_000;
const CHECK_INTERVAL_MS = 3 * 60 * 60 * 1000;

const FAILURE_MESSAGES: Record<Exclude<ModBuildsFailure, 'cancelled'>, string> = {
	'not-found': "GitHub can't find that. Check the name, and that the repository is public.",
	'rate-limited': 'GitHub is limiting requests from your network. Try again in an hour.',
	offline: "Fluxer couldn't reach GitHub. Check your connection and try again.",
	invalid: "This build is damaged or isn't one Fluxer can use.",
	'needs-full-download': 'This build needs a newer desktop app. Get the full download from its page.',
	disk: "Fluxer couldn't save this build. Check your free disk space.",
	busy: 'Another build is still downloading.',
};

export function describeFailure(reason: ModBuildsFailure): string | null {
	return reason === 'cancelled' ? null : FAILURE_MESSAGES[reason];
}

export interface BuildList {
	loading: boolean;
	builds: ReadonlyArray<ModBuild>;
	error: string | null;
}

class ModBuilds {
	state: ModBuildsState | null = null;
	lists: Record<string, BuildList> = {};
	progress: ModBuildProgress | null = null;
	/** The build being downloaded or switched to. */
	busyId: string | null = null;
	private started = false;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	get api(): ModBuildsAPI | null {
		return getElectronAPI()?.modBuilds ?? null;
	}

	get repos(): Array<string> {
		return this.state ? [this.state.home, ...this.state.sources] : [];
	}

	/** Which version is running, and whose it is. */
	get current(): {id: string | null; repo: string; version: string; title: string} | null {
		if (!this.state) return null;
		const {active, home, builtInVersion} = this.state;
		return active ?? {id: null, repo: home, version: builtInVersion, title: this.builtInTitle};
	}

	get builtInTitle(): string {
		const {home, builtInVersion} = this.state ?? {home: '', builtInVersion: ''};
		return this.lists[home]?.builds.find((build) => build.version === builtInVersion)?.title ?? 'Built-in version';
	}

	get update(): ModBuild | null {
		const {current} = this;
		if (!current) return null;
		const [newest] = [...(this.lists[current.repo]?.builds ?? [])].sort((a, b) =>
			compareModBuildVersions(b.version, a.version),
		);
		return newest && compareModBuildVersions(newest.version, current.version) > 0 ? newest : null;
	}

	isInstalled(id: string): boolean {
		return this.state?.installed.some((build) => build.id === id) ?? false;
	}

	start(): void {
		if (this.started || !this.api) return;
		this.started = true;
		const {api} = this;
		// Tells the desktop app that this build reached a working screen, so it won't be rolled back.
		setTimeout(() => void api.confirmStarted().catch((error: unknown) => logger.warn(error)), CONFIRM_DELAY_MS);
		api.onProgress((progress) => {
			runInAction(() => {
				this.progress = progress;
			});
		});
		void this.loadState().then(() => {
			const failed = this.state?.failed;
			if (failed) this.announce(`failed:${failed.id}`, `“${failed.title}” didn't start, so Fluxer went back.`, true);
		});
		setTimeout(() => void this.checkForUpdate(), FIRST_CHECK_MS);
		setInterval(() => void this.checkForUpdate(), CHECK_INTERVAL_MS);
	}

	async refresh(): Promise<void> {
		await this.loadState();
		await Promise.all(this.repos.map((repo) => this.loadList(repo)));
	}

	async addSource(text: string): Promise<boolean> {
		const {api} = this;
		const repo = parseModBuildsRepo(text);
		if (!api) return false;
		if (!repo) {
			ToastCommands.error('Use the form name/repository, like Crisp3Sounds/fluxer, or paste the GitHub link.');
			return false;
		}
		const result = await api.addSource(repo);
		if (!result.ok) {
			this.showFailure(result.reason);
			return false;
		}
		this.setState(result.value);
		void this.loadList(repo);
		return true;
	}

	async removeSource(repo: string): Promise<void> {
		if (this.api) this.setState(await this.api.removeSource(repo));
	}

	async download(build: ModBuild): Promise<boolean> {
		const {api} = this;
		if (!api || this.busyId) return false;
		runInAction(() => {
			this.busyId = build.id;
			this.progress = null;
		});
		try {
			const result = await api.install(build.repo, build.tag);
			if (!result.ok) this.showFailure(result.reason);
			await this.loadState();
			return result.ok;
		} finally {
			runInAction(() => {
				this.busyId = null;
				this.progress = null;
			});
		}
	}

	async switchTo(id: string | null): Promise<void> {
		const result = await this.api?.activate(id);
		if (result && !result.ok) this.showFailure(result.reason);
		// Still here means the restart was put off, for example to keep a call.
		await this.loadState();
	}

	async updateNow(build: ModBuild): Promise<void> {
		if (this.isInstalled(build.id) || (await this.download(build))) await this.switchTo(build.id);
	}

	async remove(id: string): Promise<void> {
		if (this.api) this.setState(await this.api.remove(id));
	}

	private async checkForUpdate(): Promise<void> {
		await this.loadState();
		const {current} = this;
		if (!current) return;
		await this.loadList(current.repo);
		const {update} = this;
		if (update) this.announce(update.id, `Update ready: ${update.title}. Get it in Settings, Builds.`, false);
	}

	private announce(key: string, message: string, failed: boolean): void {
		if (AppStorage.getItem(ANNOUNCED_KEY) === key) return;
		AppStorage.setItem(ANNOUNCED_KEY, key);
		if (failed) ToastCommands.error(message);
		else ToastCommands.success(message);
	}

	private showFailure(reason: ModBuildsFailure): void {
		const message = describeFailure(reason);
		if (message) ToastCommands.error(message);
	}

	private setState(state: ModBuildsState): void {
		runInAction(() => {
			this.state = state;
		});
	}

	private async loadState(): Promise<void> {
		try {
			if (this.api) this.setState(await this.api.getState());
		} catch (error) {
			logger.warn('Failed to read the builds on this computer', error);
		}
	}

	private async loadList(repo: string): Promise<void> {
		const {api} = this;
		if (!api) return;
		const previous = this.lists[repo]?.builds ?? [];
		runInAction(() => {
			this.lists = {...this.lists, [repo]: {loading: true, builds: previous, error: null}};
		});
		const result = await api.listBuilds(repo);
		runInAction(() => {
			this.lists = {
				...this.lists,
				[repo]: result.ok
					? {loading: false, builds: result.value, error: null}
					: {loading: false, builds: previous, error: describeFailure(result.reason)},
			};
		});
	}
}

export default new ModBuilds();

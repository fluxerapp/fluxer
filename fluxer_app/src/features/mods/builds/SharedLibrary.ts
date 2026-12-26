// SPDX-License-Identifier: AGPL-3.0-or-later

import ModBuilds, {describeFailure} from '@app/features/mods/builds/ModBuilds';
import {ModPackageError} from '@app/features/mods/ModPackage';
import Mods from '@app/features/mods/state/Mods';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import ThemeEditTarget from '@app/features/theme/state/ThemeEditTarget';
import ThemeLibrary from '@app/features/theme/state/ThemeLibrary';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import type {SharedLibraryFile} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {makeAutoObservable, runInAction} from 'mobx';

const logger = new Logger('SharedLibrary');
const ADDED_KEY = 'fluxer:mods:shared-library';
const MAX_SWATCHES = 5;
const IMAGE_PATTERN = /\.(png|jpe?g|webp)$/iu;

interface AddedItem {
	revision: string;
	/** The theme or mod it became on this device. */
	localId: string;
}

export interface SharedItem {
	key: string;
	file: SharedLibraryFile;
	kind: 'theme' | 'mod';
	name: string;
	description: string;
	author: string;
	colors: ReadonlyArray<string>;
	previewUrl: string | null;
}

function baseName(name: string): string {
	return name.replace(/\.[^.]+$/u, '');
}

function titleFrom(name: string): string {
	const words = baseName(name).replace(/[-_]+/gu, ' ').trim();
	return words.charAt(0).toUpperCase() + words.slice(1);
}

function readTag(css: string, tag: string): string {
	return new RegExp(`@${tag}[ \\t]+([^\\n*]+)`, 'iu').exec(css.slice(0, 4000))?.[1]?.trim() ?? '';
}

function readColors(css: string): Array<string> {
	const withoutImages = css.replace(/url\([^)]*\)/gu, '');
	return [...new Set(withoutImages.match(/#[0-9a-f]{6}\b/giu)?.map((color) => color.toLowerCase()))].slice(
		0,
		MAX_SWATCHES,
	);
}

function readAdded(): Record<string, AddedItem> {
	try {
		const parsed: unknown = JSON.parse(AppStorage.getItem(ADDED_KEY) ?? '{}');
		if (!isRecord(parsed)) return {};
		return Object.fromEntries(
			Object.entries(parsed).filter(
				(entry): entry is [string, AddedItem] =>
					isRecord(entry[1]) && typeof entry[1].revision === 'string' && typeof entry[1].localId === 'string',
			),
		);
	} catch {
		return {};
	}
}

/** Themes and mods that people keep in the shared-themes folder of their repositories. */
class SharedLibrary {
	items: Array<SharedItem> = [];
	loading = false;
	errors: Record<string, string> = {};
	busyKey: string | null = null;
	private added = readAdded();
	private bytes = new Map<string, Uint8Array>();

	constructor() {
		makeAutoObservable<this, 'bytes'>(this, {bytes: false}, {autoBind: true});
	}

	status(item: SharedItem): 'new' | 'added' | 'changed' {
		const added = this.localCopy(item);
		if (!added) return 'new';
		return added.revision === item.file.revision ? 'added' : 'changed';
	}

	isOn(item: SharedItem): boolean {
		const added = this.localCopy(item);
		if (!added) return false;
		if (item.kind === 'mod') return Mods.settings.activeModId === added.localId;
		return ThemeLibrary.enabledIdsFor(ThemeEditTarget.target).includes(added.localId);
	}

	async refresh(): Promise<void> {
		const {api, repos} = ModBuilds;
		if (!api || this.loading) return;
		runInAction(() => {
			this.loading = true;
		});
		const items: Array<SharedItem> = [];
		const errors: Record<string, string> = {};
		await Promise.all(
			repos.map(async (repo) => {
				const result = await api.listShared(repo);
				if (result.ok) items.push(...(await this.describe(result.value)));
				else errors[repo] = describeFailure(result.reason) ?? '';
			}),
		);
		runInAction(() => {
			for (const item of this.items) if (item.previewUrl) URL.revokeObjectURL(item.previewUrl);
			this.items = items.sort((a, b) => a.name.localeCompare(b.name));
			this.errors = errors;
			this.loading = false;
		});
	}

	async add(item: SharedItem): Promise<void> {
		if (this.busyKey) return;
		runInAction(() => {
			this.busyKey = item.key;
		});
		try {
			const bytes = await this.read(item.file);
			if (!bytes) {
				ToastCommands.error("Fluxer couldn't download this. Check your connection and try again.");
				return;
			}
			const file = new File([bytes.slice()], item.file.name);
			const previous = this.localCopy(item);
			let localId: string;
			if (item.kind === 'mod') {
				localId = (await Mods.importMod(file)).id;
			} else {
				const [theme] = await ThemeLibrary.importCssFiles([file]);
				if (!theme) return;
				localId = theme.id;
			}
			runInAction(() => {
				this.added = {...this.added, [item.key]: {revision: item.file.revision, localId}};
			});
			AppStorage.setItem(ADDED_KEY, JSON.stringify(this.added));
			if (previous && previous.localId !== localId && item.kind === 'theme') {
				await ThemeLibrary.deleteTheme(previous.localId);
			}
			await this.setOn(item, true);
			ToastCommands.success(`${item.name} is on.`);
		} catch (error) {
			logger.warn('Failed to add a shared item', error);
			ToastCommands.error(
				error instanceof ModPackageError ? error.message : "Fluxer couldn't save this. Check your free disk space.",
			);
		} finally {
			runInAction(() => {
				this.busyKey = null;
			});
		}
	}

	async setOn(item: SharedItem, on: boolean): Promise<void> {
		const added = this.localCopy(item);
		if (!added) return;
		if (item.kind === 'mod') {
			Mods.setActiveMod(on ? added.localId : null);
			if (on) Mods.setPart('theme', true);
			return;
		}
		const {target} = ThemeEditTarget;
		if (on) {
			// Two full themes on top of each other look broken, so the shared ones take turns.
			for (const other of this.items) {
				const copy = other.kind === 'theme' && other.key !== item.key ? this.localCopy(other) : null;
				if (copy && this.isOn(other)) await ThemeLibrary.setThemeEnabled(copy.localId, false, target);
			}
			if (Mods.themeCss) Mods.setPart('theme', false);
		}
		await ThemeLibrary.setThemeEnabled(added.localId, on, target);
	}

	private localCopy(item: SharedItem): AddedItem | null {
		const added = this.added[item.key];
		if (!added) return null;
		const exists =
			item.kind === 'mod' ? Mods.mods.some((mod) => mod.id === added.localId) : ThemeLibrary.has(added.localId);
		return exists ? added : null;
	}

	private async describe(files: ReadonlyArray<SharedLibraryFile>): Promise<Array<SharedItem>> {
		const images = files.filter((file) => IMAGE_PATTERN.test(file.name));
		return await Promise.all(
			files
				.filter((file) => !IMAGE_PATTERN.test(file.name))
				.map(async (file): Promise<SharedItem> => {
					const kind = file.name.toLowerCase().endsWith('.css') ? 'theme' : 'mod';
					const css = kind === 'theme' ? new TextDecoder().decode((await this.read(file)) ?? new Uint8Array()) : '';
					const image = images.find((candidate) => baseName(candidate.name) === baseName(file.name));
					const preview = image ? await this.read(image) : null;
					return {
						key: `${file.repo.toLowerCase()}/${file.name}`,
						file,
						kind,
						name: readTag(css, 'name').slice(0, 80) || titleFrom(file.name),
						description: readTag(css, 'description').slice(0, 300),
						author: file.repo.split('/')[0] ?? file.repo,
						colors: readColors(css),
						previewUrl: preview ? URL.createObjectURL(new Blob([preview.slice()])) : null,
					};
				}),
		);
	}

	private async read(file: SharedLibraryFile): Promise<Uint8Array | null> {
		const cached = this.bytes.get(file.revision);
		if (cached) return cached;
		const result = await ModBuilds.api?.readShared({
			repo: file.repo,
			name: file.name,
			size: file.size,
			revision: file.revision,
		});
		if (!result?.ok) return null;
		this.bytes.set(file.revision, result.value);
		return result.value;
	}
}

export default new SharedLibrary();

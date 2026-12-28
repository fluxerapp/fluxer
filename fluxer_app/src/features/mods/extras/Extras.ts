// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	applyTextReplacements,
	parseTextReplacements,
	type TextReplacement,
} from '@app/features/mods/extras/TextReplacements';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {makeAutoObservable, runInAction} from 'mobx';

const EXTRAS_KEY = 'fluxer:mods:extras';
const logger = new Logger('Extras');

export const EXTRA_IDS = [
	'animateEverywhere',
	'friendsOnline',
	'serverCount',
	'callTimer',
	'silentTyping',
	'plainFileNames',
	'quietReplies',
	'usernames',
	'nameColors',
	'oneSoundPerDm',
	'friendAlerts',
] as const;

export type ExtraId = (typeof EXTRA_IDS)[number];

interface SavedExtras {
	on: ReadonlyArray<ExtraId>;
	replacements: ReadonlyArray<TextReplacement>;
}

function readSaved(): SavedExtras {
	try {
		const saved: unknown = JSON.parse(AppStorage.getItem(EXTRAS_KEY) ?? 'null');
		if (!isRecord(saved)) return {on: [], replacements: []};
		const on = Array.isArray(saved.on) ? saved.on : [];
		return {
			on: EXTRA_IDS.filter((id) => on.includes(id)),
			replacements: parseTextReplacements(saved.replacements),
		};
	} catch (error) {
		logger.debug('Failed to read the extras', error);
		return {on: [], replacements: []};
	}
}

/** Small additions to the app that are each off until someone turns them on. */
class Extras {
	private saved = readSaved();

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		AppStorage.subscribe(
			(event) => {
				if (event.key !== null && event.key !== EXTRAS_KEY) return;
				runInAction(() => {
					this.saved = readSaved();
				});
			},
			{source: 'external'},
		);
	}

	get replacements(): ReadonlyArray<TextReplacement> {
		return this.saved.replacements;
	}

	isOn(id: ExtraId): boolean {
		return this.saved.on.includes(id);
	}

	set(id: ExtraId, enabled: boolean): void {
		const others = this.saved.on.filter((other) => other !== id);
		this.save({...this.saved, on: enabled ? [...others, id] : others});
	}

	setReplacements(replacements: ReadonlyArray<TextReplacement>): void {
		this.save({...this.saved, replacements});
	}

	replaceText(text: string): string {
		return applyTextReplacements(text, this.saved.replacements);
	}

	private save(saved: SavedExtras): void {
		this.saved = saved;
		try {
			AppStorage.setItem(EXTRAS_KEY, JSON.stringify(saved));
		} catch (error) {
			logger.warn('Failed to save the extras', error);
		}
	}
}

export default new Extras();

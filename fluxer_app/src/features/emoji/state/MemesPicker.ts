// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	dedupeBoundedIds,
	makeUsageSyncHooks,
	normalizePlainUsageKey,
	type PendingUse,
	readUsageMap,
	recordUses,
	sanitizePendingUses,
	type UsageMap,
	type UsageRanking,
	UsageRankingCache,
	writeUsageMap,
} from '@app/features/emoji/state/UsageFrecency';
import type {FavoriteMeme} from '@app/features/expressions/models/FavoriteMeme';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import {makeSyncedField} from '@app/features/user/state/SyncedField';
import {
	type MemesPickerState,
	MemesPickerStateSchema,
} from '@fluxer/schema/src/gen/fluxer/user/preferences/v1/pickers_pb';
import {makeAutoObservable, observableRef} from 'mobx';

const MAX_FRECENT_MEMES = 21;
const MAX_FAVORITE_MEMES = 500;
const MAX_COLLAPSED_MEME_CATEGORIES = 200;
const USAGE_SYNC_DEBOUNCE_MS = 1_500;

class MemesPicker {
	memeUsage: UsageMap = {};
	pendingMemeUses: ReadonlyArray<PendingUse> = [];
	favoriteMemes: Array<string> = [];
	collapsedCategories: Array<string> = [];
	private ranking = new UsageRankingCache('general', normalizePlainUsageKey);

	constructor() {
		makeAutoObservable<MemesPicker, 'ranking'>(
			this,
			{
				memeUsage: observableRef,
				pendingMemeUses: observableRef,
				ranking: false,
			},
			{autoBind: true},
		);
		initializeStore(this, () => this.initPersistence());
	}

	private async initPersistence(): Promise<void> {
		await makePersistent(this, 'MemesPickerPendingUses', ['pendingMemeUses'], {
			onRehydrated: () => this.sanitizePendingUses(),
		});
		this.sanitizePendingUses();
		await makeSyncedField(this, {
			field: 'memesPicker',
			schema: MemesPickerStateSchema,
			persist: ['memeUsage', 'favoriteMemes', 'collapsedCategories'],
			debounceMs: USAGE_SYNC_DEBOUNCE_MS,
			toMessage: (s) => ({
				usage: writeUsageMap(s.memeUsage),
				favoriteMemeIds: [...s.favoriteMemes],
				collapsedCategoryIds: [...s.collapsedCategories],
			}),
			applyMessage: (s, m) => {
				s.memeUsage = readUsageMap(m.usage, Date.now(), normalizePlainUsageKey);
				s.favoriteMemes = dedupeBoundedIds(m.favoriteMemeIds, MAX_FAVORITE_MEMES);
				s.collapsedCategories = dedupeBoundedIds(m.collapsedCategoryIds, MAX_COLLAPSED_MEME_CATEGORIES);
			},
			...makeUsageSyncHooks<MemesPickerState>(
				[
					{
						field: 'usage',
						read: (m) => m.usage,
						pending: () => this.pendingMemeUses,
						setPending: (pending) => {
							this.pendingMemeUses = pending;
						},
						normalize: normalizePlainUsageKey,
					},
				],
				(m) => ({
					favoriteMemeIds: [...m.favoriteMemeIds],
					collapsedCategoryIds: [...m.collapsedCategoryIds],
				}),
			),
		});
	}

	private sanitizePendingUses(): void {
		this.pendingMemeUses = sanitizePendingUses(this.pendingMemeUses);
	}

	private getRanking(): UsageRanking {
		return this.ranking.get(this.memeUsage);
	}

	recordMemeUse(memeId: string): void {
		const recorded = recordUses(this.memeUsage, this.pendingMemeUses, [memeId], Date.now(), normalizePlainUsageKey);
		this.memeUsage = recorded.usage;
		this.pendingMemeUses = recorded.pending;
	}

	getFrecentMemes(allMemes: ReadonlyArray<FavoriteMeme>, limit: number = MAX_FRECENT_MEMES): Array<FavoriteMeme> {
		const memesById = new Map(allMemes.map((meme) => [meme.id, meme]));
		const result: Array<FavoriteMeme> = [];
		for (const key of this.getRanking().rankedKeys) {
			const meme = memesById.get(key);
			if (!meme) continue;
			memesById.delete(key);
			result.push(meme);
			if (result.length >= limit) break;
		}
		return result;
	}

	getUsageRankForMeme(meme: FavoriteMeme): number {
		return this.getRanking().rankByIdentity.get(meme.id) ?? 0;
	}
}

export default new MemesPicker();

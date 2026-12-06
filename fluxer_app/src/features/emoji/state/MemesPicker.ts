// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	addPendingUse,
	dedupeBoundedIds,
	findUsageKey,
	normalizePlainUsageKey,
	type PendingUse,
	prunePendingUses,
	rankUsageMap,
	readUsageMap,
	rebaseWireUsage,
	recordUse,
	sanitizePendingUses,
	type UsageMap,
	type UsageRanking,
	writeUsageMap,
} from '@app/features/emoji/state/UsageFrecency';
import type {FavoriteMeme} from '@app/features/expressions/models/FavoriteMeme';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import {makeSyncedField} from '@app/features/user/state/SyncedField';
import {MemesPickerStateSchema} from '@fluxer/schema/src/gen/fluxer/user/preferences/v1/pickers_pb';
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
	private rankingCache: Readonly<{usage: UsageMap; ranking: UsageRanking}> | null = null;
	private rankingVersion = 0;

	constructor() {
		makeAutoObservable<MemesPicker, 'rankingCache' | 'rankingVersion'>(
			this,
			{
				memeUsage: observableRef,
				pendingMemeUses: observableRef,
				rankingCache: false,
				rankingVersion: false,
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
			mergeRemote: (_local, incoming) => ({
				usage: rebaseWireUsage(incoming.usage, this.pendingMemeUses, Date.now(), normalizePlainUsageKey),
				favoriteMemeIds: [...incoming.favoriteMemeIds],
				collapsedCategoryIds: [...incoming.collapsedCategoryIds],
			}),
			rebaseUnsaved: (local, incoming) => ({
				usage: rebaseWireUsage(incoming.usage, this.pendingMemeUses, Date.now(), normalizePlainUsageKey),
				favoriteMemeIds: [...local.favoriteMemeIds],
				collapsedCategoryIds: [...local.collapsedCategoryIds],
			}),
			onPushed: (s, pushed) => {
				s.pendingMemeUses = prunePendingUses(
					s.pendingMemeUses,
					readUsageMap(pushed.usage, Date.now(), normalizePlainUsageKey),
					normalizePlainUsageKey,
				);
			},
		});
	}

	private sanitizePendingUses(): void {
		this.pendingMemeUses = sanitizePendingUses(this.pendingMemeUses);
	}

	private getRanking(): UsageRanking {
		const usage = this.memeUsage;
		if (this.rankingCache?.usage === usage) {
			return this.rankingCache.ranking;
		}
		this.rankingVersion += 1;
		const ranking = rankUsageMap(usage, Date.now(), this.rankingVersion, 'general', normalizePlainUsageKey);
		this.rankingCache = {usage, ranking};
		return ranking;
	}

	recordMemeUse(memeId: string): void {
		const key = findUsageKey(this.memeUsage, memeId, normalizePlainUsageKey);
		if (key === null) return;
		const usedAt = Date.now();
		this.memeUsage = {...this.memeUsage, [key]: recordUse(this.memeUsage[key], usedAt)};
		this.pendingMemeUses = addPendingUse(this.pendingMemeUses, {key, at: usedAt});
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

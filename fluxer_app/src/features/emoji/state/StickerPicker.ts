// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	addPendingUse,
	dedupeBoundedIds,
	findUsageKey,
	isValidUsageKey,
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
import type {GuildSticker} from '@app/features/expressions/models/GuildSticker';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import {makeSyncedField} from '@app/features/user/state/SyncedField';
import {StickerPickerStateSchema} from '@fluxer/schema/src/gen/fluxer/user/preferences/v1/pickers_pb';
import {makeAutoObservable, observableRef} from 'mobx';

type StickerKeyInput = Readonly<Pick<GuildSticker, 'guildId' | 'id'>>;

const MAX_FRECENT_STICKERS = 21;
const MAX_FAVORITE_STICKERS = 500;
const MAX_COLLAPSED_STICKER_CATEGORIES = 200;
const USAGE_SYNC_DEBOUNCE_MS = 1_500;
const logger = new Logger('StickerPicker');

function normalizeStickerUsageKey(key: string): Readonly<{key: string; identity: string}> | null {
	if (!isValidUsageKey(key)) return null;
	const stickerId = key.slice(key.lastIndexOf(':') + 1);
	return stickerId ? {key, identity: stickerId} : null;
}

class StickerPicker {
	stickerUsage: UsageMap = {};
	pendingStickerUses: ReadonlyArray<PendingUse> = [];
	favoriteStickers: Array<string> = [];
	collapsedCategories: Array<string> = [];
	private rankingCache: Readonly<{usage: UsageMap; ranking: UsageRanking}> | null = null;
	private rankingVersion = 0;

	constructor() {
		makeAutoObservable<StickerPicker, 'rankingCache' | 'rankingVersion'>(
			this,
			{
				stickerUsage: observableRef,
				pendingStickerUses: observableRef,
				rankingCache: false,
				rankingVersion: false,
			},
			{autoBind: true},
		);
		initializeStore(this, () => this.initPersistence());
	}

	private async initPersistence(): Promise<void> {
		await makePersistent(this, 'StickerPickerPendingUses', ['pendingStickerUses'], {
			onRehydrated: () => this.sanitizePendingUses(),
		});
		this.sanitizePendingUses();
		await makeSyncedField(this, {
			field: 'stickerPicker',
			schema: StickerPickerStateSchema,
			persist: ['stickerUsage', 'favoriteStickers', 'collapsedCategories'],
			debounceMs: USAGE_SYNC_DEBOUNCE_MS,
			toMessage: (s) => ({
				usage: writeUsageMap(s.stickerUsage),
				favoriteStickerIds: [...s.favoriteStickers],
				collapsedCategoryIds: [...s.collapsedCategories],
			}),
			applyMessage: (s, m) => {
				s.stickerUsage = readUsageMap(m.usage, Date.now(), normalizeStickerUsageKey);
				s.favoriteStickers = dedupeBoundedIds(m.favoriteStickerIds, MAX_FAVORITE_STICKERS);
				s.collapsedCategories = dedupeBoundedIds(m.collapsedCategoryIds, MAX_COLLAPSED_STICKER_CATEGORIES);
			},
			mergeRemote: (_local, incoming) => ({
				usage: rebaseWireUsage(incoming.usage, this.pendingStickerUses, Date.now(), normalizeStickerUsageKey),
				favoriteStickerIds: [...incoming.favoriteStickerIds],
				collapsedCategoryIds: [...incoming.collapsedCategoryIds],
			}),
			rebaseUnsaved: (local, incoming) => ({
				usage: rebaseWireUsage(incoming.usage, this.pendingStickerUses, Date.now(), normalizeStickerUsageKey),
				favoriteStickerIds: [...local.favoriteStickerIds],
				collapsedCategoryIds: [...local.collapsedCategoryIds],
			}),
			onPushed: (s, pushed) => {
				s.pendingStickerUses = prunePendingUses(
					s.pendingStickerUses,
					readUsageMap(pushed.usage, Date.now(), normalizeStickerUsageKey),
					normalizeStickerUsageKey,
				);
			},
		});
	}

	private sanitizePendingUses(): void {
		this.pendingStickerUses = sanitizePendingUses(this.pendingStickerUses);
	}

	private getRanking(): UsageRanking {
		const usage = this.stickerUsage;
		if (this.rankingCache?.usage === usage) {
			return this.rankingCache.ranking;
		}
		this.rankingVersion += 1;
		const ranking = rankUsageMap(usage, Date.now(), this.rankingVersion, 'general', normalizeStickerUsageKey);
		this.rankingCache = {usage, ranking};
		return ranking;
	}

	recordStickerUse(sticker: StickerKeyInput): void {
		const key = findUsageKey(this.stickerUsage, this.getStickerKey(sticker), normalizeStickerUsageKey);
		if (key === null) return;
		const usedAt = Date.now();
		this.stickerUsage = {...this.stickerUsage, [key]: recordUse(this.stickerUsage[key], usedAt)};
		this.pendingStickerUses = addPendingUse(this.pendingStickerUses, {key, at: usedAt});
	}

	toggleFavorite(sticker: StickerKeyInput): void {
		const stickerKey = this.getStickerKey(sticker);
		if (this.favoriteStickers.includes(stickerKey)) {
			const index = this.favoriteStickers.indexOf(stickerKey);
			if (index > -1) {
				this.favoriteStickers.splice(index, 1);
			}
		} else {
			this.favoriteStickers.push(stickerKey);
		}
		ComponentBus.dispatch('STICKER_PICKER_RERENDER');
		logger.debug(`Toggled favorite sticker: ${stickerKey}`);
	}

	toggleCategory(category: string): void {
		if (this.collapsedCategories.includes(category)) {
			const index = this.collapsedCategories.indexOf(category);
			if (index > -1) {
				this.collapsedCategories.splice(index, 1);
			}
		} else {
			this.collapsedCategories.push(category);
		}
		ComponentBus.dispatch('STICKER_PICKER_RERENDER');
		logger.debug(`Toggled category: ${category}`);
	}

	isFavorite(sticker: StickerKeyInput): boolean {
		return this.favoriteStickers.includes(this.getStickerKey(sticker));
	}

	isCategoryCollapsed(categoryId: string): boolean {
		return this.collapsedCategories.includes(categoryId);
	}

	getFrecentStickers(
		allStickers: ReadonlyArray<GuildSticker>,
		limit: number = MAX_FRECENT_STICKERS,
	): Array<GuildSticker> {
		const stickersById = new Map(allStickers.map((sticker) => [sticker.id, sticker]));
		const result: Array<GuildSticker> = [];
		for (const key of this.getRanking().rankedKeys) {
			const identity = normalizeStickerUsageKey(key)?.identity;
			const sticker = identity === undefined ? undefined : stickersById.get(identity);
			if (!sticker) continue;
			stickersById.delete(sticker.id);
			result.push(sticker);
			if (result.length >= limit) break;
		}
		return result;
	}

	getFavoriteStickers(allStickers: ReadonlyArray<GuildSticker>): Array<GuildSticker> {
		const favorites: Array<GuildSticker> = [];
		for (const sticker of allStickers) {
			if (this.isFavorite(sticker)) {
				favorites.push(sticker);
			}
		}
		return favorites;
	}

	getUsageRankForSticker(sticker: StickerKeyInput): number {
		return this.getRanking().rankByIdentity.get(sticker.id) ?? 0;
	}

	private getStickerKey(sticker: StickerKeyInput): string {
		return `${sticker.guildId}:${sticker.id}`;
	}
}

export default new StickerPicker();

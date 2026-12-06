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
	type UsageEntry,
	type UsageMap,
	type UsageRankFormula,
	type UsageRanking,
	writeUsageMap,
} from '@app/features/emoji/state/UsageFrecency';
import type {FlatEmoji} from '@app/features/emoji/types/EmojiTypes';
import UnicodeEmojis from '@app/features/expressions/utils/UnicodeEmojis';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import {makeSyncedField} from '@app/features/user/state/SyncedField';
import {
	type EmojiPickerState,
	EmojiPickerStateSchema,
} from '@fluxer/schema/src/gen/fluxer/user/preferences/v1/pickers_pb';
import {makeAutoObservable, observableRef} from 'mobx';

const logger = new Logger('EmojiPicker');

export const UNICODE_EMOJI_USAGE_KEY_PREFIX = 'unicode:';
export const CUSTOM_EMOJI_USAGE_KEY_PREFIX = 'custom:';

type EmojiUsageKeyInput = Readonly<Pick<FlatEmoji, 'id' | 'guildId' | 'uniqueName'>>;

export function getEmojiUsageKey(emoji: EmojiUsageKeyInput): string {
	if (emoji.id) {
		return `${CUSTOM_EMOJI_USAGE_KEY_PREFIX}${emoji.guildId ?? ''}:${emoji.id}`;
	}
	return `${UNICODE_EMOJI_USAGE_KEY_PREFIX}${emoji.uniqueName}`;
}

export function getCustomEmojiIdFromUsageKey(key: string): string | null {
	if (!key.startsWith(CUSTOM_EMOJI_USAGE_KEY_PREFIX)) return null;
	const emojiId = key.slice(key.lastIndexOf(':') + 1);
	return key.lastIndexOf(':') >= CUSTOM_EMOJI_USAGE_KEY_PREFIX.length && /^\d+$/.test(emojiId) ? emojiId : null;
}

function normalizeEmojiUsageKey(key: string): Readonly<{key: string; identity: string}> | null {
	if (!isValidUsageKey(key)) return null;
	if (key.startsWith(UNICODE_EMOJI_USAGE_KEY_PREFIX)) {
		const emoji = UnicodeEmojis.findEmojiByShortcodeName(key.slice(UNICODE_EMOJI_USAGE_KEY_PREFIX.length));
		const canonicalKey = emoji ? `${UNICODE_EMOJI_USAGE_KEY_PREFIX}${emoji.uniqueName}` : key;
		return {key: canonicalKey, identity: canonicalKey};
	}
	const emojiId = getCustomEmojiIdFromUsageKey(key);
	return emojiId ? {key, identity: `${CUSTOM_EMOJI_USAGE_KEY_PREFIX}${emojiId}`} : null;
}

function getEmojiUsageIdentity(emoji: EmojiUsageKeyInput): string | null {
	return normalizeEmojiUsageKey(getEmojiUsageKey(emoji))?.identity ?? null;
}

const MAX_FRECENT_EMOJIS = 42;
const MAX_FAVORITE_EMOJIS = 500;
const MAX_COLLAPSED_CATEGORIES = 200;
const USAGE_SYNC_DEBOUNCE_MS = 1_500;
const DEFAULT_EMOJI_NAMES = ['thumbsup', 'ok_hand', 'tada', 'heart'];
const DEFAULT_EMOJI_KEYS = DEFAULT_EMOJI_NAMES.map((name) => `${UNICODE_EMOJI_USAGE_KEY_PREFIX}${name}`);

type RankingCacheEntry = Readonly<{usage: UsageMap; ranking: UsageRanking}>;

class EmojiPicker {
	emojiUsage: UsageMap = {};
	reactionUsage: UsageMap = {};
	pendingEmojiUses: ReadonlyArray<PendingUse> = [];
	pendingReactionUses: ReadonlyArray<PendingUse> = [];
	favoriteEmojis: Array<string> = [];
	collapsedCategories: Array<string> = [];
	private _favoriteSet: Set<string> = new Set();
	private _collapsedSet: Set<string> = new Set();
	private rankingCache = new Map<UsageRankFormula, RankingCacheEntry>();
	private rankingVersion = 0;

	constructor() {
		makeAutoObservable<EmojiPicker, '_favoriteSet' | '_collapsedSet' | 'rankingCache' | 'rankingVersion'>(
			this,
			{
				emojiUsage: observableRef,
				reactionUsage: observableRef,
				pendingEmojiUses: observableRef,
				pendingReactionUses: observableRef,
				_favoriteSet: false,
				_collapsedSet: false,
				rankingCache: false,
				rankingVersion: false,
			},
			{autoBind: true},
		);
		initializeStore(this, () => this.initPersistence());
	}

	private async initPersistence(): Promise<void> {
		await makePersistent(this, 'EmojiPickerPendingUses', ['pendingEmojiUses', 'pendingReactionUses'], {
			onRehydrated: () => this.sanitizePendingUses(),
		});
		this.sanitizePendingUses();
		await makeSyncedField(this, {
			field: 'emojiPicker',
			schema: EmojiPickerStateSchema,
			persist: ['emojiUsage', 'reactionUsage', 'favoriteEmojis', 'collapsedCategories'],
			debounceMs: USAGE_SYNC_DEBOUNCE_MS,
			toMessage: (s) => ({
				usage: writeUsageMap(s.emojiUsage),
				reactionUsage: writeUsageMap(s.reactionUsage),
				favoriteEmojiIds: [...s.favoriteEmojis],
				collapsedCategoryIds: [...s.collapsedCategories],
			}),
			applyMessage: (s, m) => {
				const now = Date.now();
				s.emojiUsage = readUsageMap(m.usage, now, normalizeEmojiUsageKey);
				s.reactionUsage = readUsageMap(m.reactionUsage, now, normalizeEmojiUsageKey);
				s.favoriteEmojis = dedupeBoundedIds(m.favoriteEmojiIds, MAX_FAVORITE_EMOJIS);
				s.collapsedCategories = dedupeBoundedIds(m.collapsedCategoryIds, MAX_COLLAPSED_CATEGORIES);
				s._favoriteSet = new Set(s.favoriteEmojis);
				s._collapsedSet = new Set(s.collapsedCategories);
			},
			mergeRemote: (_local, incoming) => ({
				...this.rebaseUsage(incoming),
				favoriteEmojiIds: [...incoming.favoriteEmojiIds],
				collapsedCategoryIds: [...incoming.collapsedCategoryIds],
			}),
			rebaseUnsaved: (local, incoming) => ({
				...this.rebaseUsage(incoming),
				favoriteEmojiIds: [...local.favoriteEmojiIds],
				collapsedCategoryIds: [...local.collapsedCategoryIds],
			}),
			onPushed: (s, pushed) => {
				const now = Date.now();
				s.pendingEmojiUses = prunePendingUses(
					s.pendingEmojiUses,
					readUsageMap(pushed.usage, now, normalizeEmojiUsageKey),
					normalizeEmojiUsageKey,
				);
				s.pendingReactionUses = prunePendingUses(
					s.pendingReactionUses,
					readUsageMap(pushed.reactionUsage, now, normalizeEmojiUsageKey),
					normalizeEmojiUsageKey,
				);
			},
		});
		this._favoriteSet = new Set(this.favoriteEmojis);
		this._collapsedSet = new Set(this.collapsedCategories);
		ComponentBus.dispatch('EMOJI_PICKER_RERENDER');
	}

	private sanitizePendingUses(): void {
		this.pendingEmojiUses = sanitizePendingUses(this.pendingEmojiUses);
		this.pendingReactionUses = sanitizePendingUses(this.pendingReactionUses);
	}

	private rebaseUsage(incoming: EmojiPickerState) {
		const now = Date.now();
		const reactionSource = Object.keys(incoming.reactionUsage).length > 0 ? incoming.reactionUsage : incoming.usage;
		return {
			usage: rebaseWireUsage(incoming.usage, this.pendingEmojiUses, now, normalizeEmojiUsageKey),
			reactionUsage: rebaseWireUsage(reactionSource, this.pendingReactionUses, now, normalizeEmojiUsageKey),
		};
	}

	private getRankingFor(formula: UsageRankFormula, usage: UsageMap): UsageRanking {
		const cached = this.rankingCache.get(formula);
		if (cached?.usage === usage) {
			return cached.ranking;
		}
		this.rankingVersion += 1;
		const ranking = rankUsageMap(usage, Date.now(), this.rankingVersion, formula, normalizeEmojiUsageKey);
		this.rankingCache.set(formula, {usage, ranking});
		return ranking;
	}

	getRanking(): UsageRanking {
		return this.getRankingFor('general', this.emojiUsage);
	}

	getReactionRanking(): UsageRanking {
		return this.getRankingFor('reaction', this.reactionUsage);
	}

	private recordUses(
		usage: UsageMap,
		pending: ReadonlyArray<PendingUse>,
		emojiKeys: ReadonlyArray<string>,
		usedAt: number,
	): {usage: UsageMap; pending: ReadonlyArray<PendingUse>} {
		const next: Record<string, UsageEntry> = {...usage};
		let nextPending = pending;
		for (const emojiKey of emojiKeys) {
			const key = findUsageKey(next, emojiKey, normalizeEmojiUsageKey);
			if (key === null) {
				logger.warn(`Ignored usage tracking for invalid emoji key: ${emojiKey}`);
				continue;
			}
			next[key] = recordUse(next[key], usedAt);
			nextPending = addPendingUse(nextPending, {key, at: usedAt});
		}
		return {usage: next, pending: nextPending};
	}

	recordMessageEmojiUses(emojiKeys: ReadonlyArray<string>): void {
		if (emojiKeys.length === 0) return;
		const recorded = this.recordUses(this.emojiUsage, this.pendingEmojiUses, emojiKeys, Date.now());
		this.emojiUsage = recorded.usage;
		this.pendingEmojiUses = recorded.pending;
	}

	recordReactionEmojiUse(emojiKey: string): void {
		const usedAt = Date.now();
		const general = this.recordUses(this.emojiUsage, this.pendingEmojiUses, [emojiKey], usedAt);
		const reaction = this.recordUses(this.reactionUsage, this.pendingReactionUses, [emojiKey], usedAt);
		this.emojiUsage = general.usage;
		this.pendingEmojiUses = general.pending;
		this.reactionUsage = reaction.usage;
		this.pendingReactionUses = reaction.pending;
	}

	toggleFavorite(emojiKey: string): void {
		if (this._favoriteSet.has(emojiKey)) {
			this._favoriteSet.delete(emojiKey);
			const index = this.favoriteEmojis.indexOf(emojiKey);
			if (index > -1) this.favoriteEmojis.splice(index, 1);
		} else {
			if (this.favoriteEmojis.length >= MAX_FAVORITE_EMOJIS) {
				logger.warn(`Favorite emoji limit of ${MAX_FAVORITE_EMOJIS} reached; ignoring ${emojiKey}`);
				return;
			}
			this._favoriteSet.add(emojiKey);
			this.favoriteEmojis.push(emojiKey);
		}
		ComponentBus.dispatch('EMOJI_PICKER_RERENDER');
	}

	toggleCategory(category: string): void {
		if (this._collapsedSet.has(category)) {
			this._collapsedSet.delete(category);
			const index = this.collapsedCategories.indexOf(category);
			if (index > -1) this.collapsedCategories.splice(index, 1);
		} else {
			if (this.collapsedCategories.length >= MAX_COLLAPSED_CATEGORIES) {
				return;
			}
			this._collapsedSet.add(category);
			this.collapsedCategories.push(category);
		}
		ComponentBus.dispatch('EMOJI_PICKER_RERENDER');
	}

	isFavorite(emoji: FlatEmoji): boolean {
		void this.favoriteEmojis.length;
		return this._favoriteSet.has(getEmojiUsageKey(emoji));
	}

	isCategoryCollapsed(categoryId: string): boolean {
		void this.collapsedCategories.length;
		return this._collapsedSet.has(categoryId);
	}

	getDefaultEmojiKeys(): ReadonlyArray<string> {
		return DEFAULT_EMOJI_KEYS;
	}

	getFrecentEmojiKeys(ranking: UsageRanking): ReadonlyArray<string> {
		return ranking.rankedKeys.length > 0 ? ranking.rankedKeys : DEFAULT_EMOJI_KEYS;
	}

	getFrecentEmojis(
		allEmojis: ReadonlyArray<FlatEmoji>,
		limit: number = MAX_FRECENT_EMOJIS,
		ranking: UsageRanking = this.getRanking(),
	): Array<FlatEmoji> {
		const byIdentity = new Map<string, FlatEmoji>();
		for (const emoji of allEmojis) {
			const identity = getEmojiUsageIdentity(emoji);
			if (identity !== null && !byIdentity.has(identity)) {
				byIdentity.set(identity, emoji);
			}
		}
		const result: Array<FlatEmoji> = [];
		const seen = new Set<string>();
		for (const key of this.getFrecentEmojiKeys(ranking)) {
			const identity = normalizeEmojiUsageKey(key)?.identity;
			if (identity === undefined || seen.has(identity)) continue;
			const emoji = byIdentity.get(identity);
			if (!emoji) continue;
			seen.add(identity);
			result.push(emoji);
			if (limit > 0 && result.length >= limit) break;
		}
		return result;
	}

	getFavoriteEmojis(allEmojis: ReadonlyArray<FlatEmoji>): Array<FlatEmoji> {
		const favorites: Array<FlatEmoji> = [];
		for (const emoji of allEmojis) {
			if (this.isFavorite(emoji)) {
				favorites.push(emoji);
			}
		}
		return favorites;
	}

	getUsageScore(emoji: FlatEmoji, ranking: UsageRanking = this.getRanking()): number {
		const identity = getEmojiUsageIdentity(emoji);
		return identity === null ? 0 : (ranking.scoreByIdentity.get(identity) ?? 0);
	}
}

export default new EmojiPicker();

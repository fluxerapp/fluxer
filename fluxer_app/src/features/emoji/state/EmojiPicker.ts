// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	dedupeBoundedIds,
	isValidUsageKey,
	makeUsageSyncHooks,
	type PendingUse,
	readUsageMap,
	recordUses,
	sanitizePendingUses,
	type UsageMap,
	type UsageRanking,
	UsageRankingCache,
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

function reactionUsageOrGeneral(message: EmojiPickerState): EmojiPickerState['usage'] {
	return Object.keys(message.reactionUsage).length > 0 ? message.reactionUsage : message.usage;
}

class EmojiPicker {
	emojiUsage: UsageMap = {};
	reactionUsage: UsageMap = {};
	pendingEmojiUses: ReadonlyArray<PendingUse> = [];
	pendingReactionUses: ReadonlyArray<PendingUse> = [];
	favoriteEmojis: Array<string> = [];
	collapsedCategories: Array<string> = [];
	private _favoriteSet: Set<string> = new Set();
	private _collapsedSet: Set<string> = new Set();
	private generalRanking = new UsageRankingCache('general', normalizeEmojiUsageKey);
	private reactionRanking = new UsageRankingCache('reaction', normalizeEmojiUsageKey);

	constructor() {
		makeAutoObservable<EmojiPicker, '_favoriteSet' | '_collapsedSet' | 'generalRanking' | 'reactionRanking'>(
			this,
			{
				emojiUsage: observableRef,
				reactionUsage: observableRef,
				pendingEmojiUses: observableRef,
				pendingReactionUses: observableRef,
				_favoriteSet: false,
				_collapsedSet: false,
				generalRanking: false,
				reactionRanking: false,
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
			...makeUsageSyncHooks<EmojiPickerState>(
				[
					{
						field: 'usage',
						read: (m) => m.usage,
						pending: () => this.pendingEmojiUses,
						setPending: (pending) => {
							this.pendingEmojiUses = pending;
						},
						normalize: normalizeEmojiUsageKey,
					},
					{
						field: 'reactionUsage',
						read: reactionUsageOrGeneral,
						pending: () => this.pendingReactionUses,
						setPending: (pending) => {
							this.pendingReactionUses = pending;
						},
						normalize: normalizeEmojiUsageKey,
					},
				],
				(m) => ({
					favoriteEmojiIds: [...m.favoriteEmojiIds],
					collapsedCategoryIds: [...m.collapsedCategoryIds],
				}),
			),
			onServerLoaded: (s) => s.seedDefaultUsage(),
		});
		this._favoriteSet = new Set(this.favoriteEmojis);
		this._collapsedSet = new Set(this.collapsedCategories);
		ComponentBus.dispatch('EMOJI_PICKER_RERENDER');
	}

	private sanitizePendingUses(): void {
		this.pendingEmojiUses = sanitizePendingUses(this.pendingEmojiUses);
		this.pendingReactionUses = sanitizePendingUses(this.pendingReactionUses);
	}

	private seedDefaultUsage(): void {
		if (Object.keys(this.emojiUsage).length === 0 && this.pendingEmojiUses.length === 0) {
			this.emojiUsage = recordUses({}, [], DEFAULT_EMOJI_KEYS, Date.now(), normalizeEmojiUsageKey).usage;
		}
		if (Object.keys(this.reactionUsage).length === 0 && this.pendingReactionUses.length === 0) {
			this.reactionUsage = this.emojiUsage;
		}
	}

	getRanking(): UsageRanking {
		return this.generalRanking.get(this.emojiUsage);
	}

	getReactionRanking(): UsageRanking {
		return this.reactionRanking.get(this.reactionUsage);
	}

	private recordUses(
		usage: UsageMap,
		pending: ReadonlyArray<PendingUse>,
		emojiKeys: ReadonlyArray<string>,
		usedAt: number,
	): {usage: UsageMap; pending: ReadonlyArray<PendingUse>} {
		const recorded = recordUses(usage, pending, emojiKeys, usedAt, normalizeEmojiUsageKey);
		for (const key of recorded.invalidKeys) {
			logger.warn(`Ignored usage tracking for invalid emoji key: ${key}`);
		}
		return recorded;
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

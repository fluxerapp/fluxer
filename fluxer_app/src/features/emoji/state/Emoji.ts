// SPDX-License-Identifier: AGPL-3.0-or-later

import Initialization from '@app/features/app/state/Initialization';
import type {Channel} from '@app/features/channel/models/Channel';
import EmojiPicker, {
	getCustomEmojiIdFromUsageKey,
	getEmojiUsageKey,
	UNICODE_EMOJI_USAGE_KEY_PREFIX,
} from '@app/features/emoji/state/EmojiPicker';
import {createEmojiSearchIndex, type EmojiSearchIndex} from '@app/features/emoji/state/EmojiSearchIndex';
import type {FlatEmoji, UnicodeEmoji} from '@app/features/emoji/types/EmojiTypes';
import {GuildEmoji} from '@app/features/expressions/models/GuildEmoji';
import {patchGuildEmojiCacheFromGateway} from '@app/features/expressions/state/GuildExpressionTabCache';
import {
	checkEmojiAvailability,
	checkRoleIconEmojiAvailability,
} from '@app/features/expressions/utils/ExpressionPermissionUtils';
import UnicodeEmojis from '@app/features/expressions/utils/UnicodeEmojis';
import type {GuildReadyData} from '@app/features/gateway/types/GatewayGuildTypes';
import GuildList from '@app/features/guild/state/GuildList';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import {makeSyncedField} from '@app/features/user/state/SyncedField';
import {compareStrings} from '@app/lib/list/CompareStrings';
import type {GuildEmoji as WireGuildEmoji} from '@fluxer/schema/src/domains/guild/GuildEmojiSchemas';
import type {Guild as WireGuild} from '@fluxer/schema/src/domains/guild/GuildResponseSchemas';
import {EmojiStateSchema} from '@fluxer/schema/src/gen/fluxer/user/preferences/v1/pickers_pb';
import {sortBySnowflakeDesc} from '@fluxer/snowflake/src/SnowflakeUtils';
import {i18n} from '@lingui/core';
import isEqual from 'lodash/isEqual';
import {makeAutoObservable} from 'mobx';

type GuildEmojiContext = Readonly<{
	emojis: ReadonlyArray<GuildEmoji>;
	usableEmojis: ReadonlyArray<GuildEmoji>;
}>;

const PUNCTUATION_QUERY_ALIASES: Record<string, string> = {
	'!': 'exclamation',
	'!!': 'bangbang',
	'!?': 'interrobang',
	'?': 'question',
	'+1': 'thumbsup',
	'-1': 'thumbsdown',
};

export function normalizeEmojiSearchQuery(query: string): string {
	const trimmed = query['trim']().replace(/^:+/, '').replace(/:+$/, '').replace(/ /g, '_');
	return PUNCTUATION_QUERY_ALIASES[trimmed] ?? trimmed;
}

const MAX_ALL_EMOJI_CONTEXT_CACHE_SIZE = 4;
const MESSAGE_CODE_PATTERN = /```[\s\S]*?```|`[^`\n]*`/g;
const MESSAGE_CUSTOM_EMOJI_PATTERN = /<a?:[\w~+-]+:(\d+)>/g;
const MESSAGE_EMOJI_SHORTCODE_PATTERN = /:([^\s:]+):(?::skin-tone-[1-5]:)?/g;

export type EmojiUsageHistory = 'general' | 'reaction';

type EmojiSearchOptions = Readonly<{
	history?: EmojiUsageHistory;
	filter?: (emoji: FlatEmoji) => boolean;
}>;

function toFlatUnicodeEmoji(unicodeEmoji: UnicodeEmoji): FlatEmoji {
	return {
		...unicodeEmoji,
		name: unicodeEmoji.uniqueName,
		url: unicodeEmoji.url || undefined,
		useSpriteSheet: unicodeEmoji.useSpriteSheet,
		index: unicodeEmoji.index,
		skinToneIndex: unicodeEmoji.skinToneIndex,
		hasSkinTones: unicodeEmoji.hasSkinTones,
	};
}

type BaseUnicodeEmojiIndex = Readonly<{
	emojis: ReadonlyArray<FlatEmoji>;
	byUsageName: ReadonlyMap<string, FlatEmoji>;
	reservedNames: ReadonlySet<string>;
}>;

let cachedBaseUnicodeEmojiIndex: BaseUnicodeEmojiIndex | null = null;

function getBaseUnicodeEmojiIndex(): BaseUnicodeEmojiIndex {
	if (!cachedBaseUnicodeEmojiIndex) {
		const emojis: ReadonlyArray<FlatEmoji> = Object.freeze(UnicodeEmojis.all().map(toFlatUnicodeEmoji));
		const byUsageName = new Map<string, FlatEmoji>();
		const reservedNames = new Set<string>();
		for (const emoji of emojis) {
			byUsageName.set(emoji.uniqueName, emoji);
			for (const name of emoji.names ?? [emoji.name]) {
				reservedNames.add(name.toLowerCase());
			}
		}
		cachedBaseUnicodeEmojiIndex = {emojis, byUsageName, reservedNames};
	}
	return cachedBaseUnicodeEmojiIndex;
}

function compareGuildEmojiNames(a: GuildEmoji, b: GuildEmoji): number {
	return (
		compareStrings(a.name.toLowerCase(), b.name.toLowerCase()) ||
		compareStrings(a.name, b.name) ||
		a.id.length - b.id.length ||
		compareStrings(a.id, b.id)
	);
}

type EmojiContext = Readonly<{
	emojis: ReadonlyArray<FlatEmoji>;
	customEmojisByLowerName: ReadonlyMap<string, FlatEmoji>;
}>;

type AllEmojiContextCacheEntry = EmojiContext & {
	version: number;
	guilds: ReadonlyArray<{id: string}>;
	searchIndex?: EmojiSearchIndex<FlatEmoji>;
};

class EmojiGuildRegistry {
	private guilds = new Map<string, GuildEmojiContext>();
	private customEmojisById = new Map<string, GuildEmoji>();
	private emojiIdsByGuild = new Map<string, Set<string>>();
	private allEmojiContextCache = new Map<string, AllEmojiContextCacheEntry>();
	private version = 0;

	guildIds(): Iterable<string> {
		return this.guilds.keys();
	}

	reset(): void {
		this.guilds.clear();
		this.customEmojisById.clear();
		this.emojiIdsByGuild.clear();
		this.invalidateCaches();
	}

	deleteGuild(guildId: string): void {
		const didDelete = this.deleteGuildIndexes(guildId);
		if (didDelete) {
			this.invalidateCaches();
		}
	}

	private deleteGuildIndexes(guildId: string): boolean {
		const didDeleteGuild = this.guilds.delete(guildId);
		const previousIds = this.emojiIdsByGuild.get(guildId);
		if (previousIds) {
			for (const emojiId of previousIds) {
				this.customEmojisById.delete(emojiId);
			}
			this.emojiIdsByGuild.delete(guildId);
		}
		return didDeleteGuild || previousIds !== undefined;
	}

	updateGuild(guildId: string, guildEmojis?: ReadonlyArray<WireGuildEmoji>): boolean {
		const existing = this.guilds.get(guildId)?.emojis;
		if (existing !== undefined && guildEmojis !== undefined && existing.length === guildEmojis.length) {
			const incoming = new Map(guildEmojis.map((emoji) => [emoji.id, emoji]));
			if (
				existing.every((emoji) => {
					const next = incoming.get(emoji.id);
					return (
						next !== undefined &&
						emoji.name === next.name &&
						emoji.animated === next.animated &&
						isEqual(emoji.user, next.user)
					);
				})
			)
				return false;
		}
		const didDelete = this.deleteGuildIndexes(guildId);
		if (!guildEmojis) {
			if (didDelete) {
				this.invalidateCaches();
			}
			return didDelete;
		}
		const emojiRecords = guildEmojis.map((emoji) => new GuildEmoji(guildId, emoji));
		const sortedEmojis = sortBySnowflakeDesc(emojiRecords);
		const frozenEmojis = Object.freeze(sortedEmojis);
		this.guilds.set(guildId, {
			emojis: frozenEmojis,
			usableEmojis: frozenEmojis,
		});
		this.indexGuildEmojis(guildId, frozenEmojis);
		this.invalidateCaches();
		return true;
	}

	private indexGuildEmojis(guildId: string, emojis: ReadonlyArray<GuildEmoji>): void {
		const ids = new Set<string>();
		for (const emoji of emojis) {
			this.customEmojisById.set(emoji.id, emoji);
			ids.add(emoji.id);
		}
		this.emojiIdsByGuild.set(guildId, ids);
	}

	private invalidateCaches(): void {
		this.version++;
		this.allEmojiContextCache.clear();
	}

	getGuildEmojis(guildId: string): ReadonlyArray<GuildEmoji> {
		return this.guilds.get(guildId)?.usableEmojis ?? [];
	}

	getCustomEmojiById(emojiId: string): GuildEmoji | undefined {
		return this.customEmojisById.get(emojiId);
	}

	getCustomEmojiByDisplayName(guildId: string | null | undefined, emojiName: string): FlatEmoji | undefined {
		return this.getEmojiContext(guildId).customEmojisByLowerName.get(emojiName.toLowerCase());
	}

	getAllEmojis(guildId?: string | null): ReadonlyArray<FlatEmoji> {
		return this.getEmojiContext(guildId).emojis;
	}

	search(
		guildId: string | null | undefined,
		query: string,
		count: number,
		canUse: (emoji: FlatEmoji) => boolean,
		history: EmojiUsageHistory,
	): ReadonlyArray<FlatEmoji> {
		const context = this.getEmojiContext(guildId);
		if (!query) {
			return count > 0 ? context.emojis.slice(0, count) : context.emojis;
		}
		context.searchIndex ??= createEmojiSearchIndex(context.emojis);
		const ranking = history === 'reaction' ? EmojiPicker.getReactionRanking() : EmojiPicker.getRanking();
		return context.searchIndex.search(query, {
			count,
			canUse,
			getUsageScore: (emoji) => EmojiPicker.getUsageScore(emoji, ranking),
		});
	}

	private getEmojiContext(guildId?: string | null): AllEmojiContextCacheEntry {
		const cacheKey = guildId ?? '';
		const guilds = GuildList.guilds;
		const cached = this.allEmojiContextCache.get(cacheKey);
		if (cached && cached.version === this.version && cached.guilds === guilds) {
			return cached;
		}
		const context: AllEmojiContextCacheEntry = {
			...this.buildEmojiContext(guildId ?? null, guilds),
			version: this.version,
			guilds,
		};
		this.allEmojiContextCache.set(cacheKey, context);
		if (this.allEmojiContextCache.size > MAX_ALL_EMOJI_CONTEXT_CACHE_SIZE) {
			const firstKey = this.allEmojiContextCache.keys().next().value;
			if (firstKey !== undefined) this.allEmojiContextCache.delete(firstKey);
		}
		return context;
	}

	private buildEmojiContext(guildId: string | null, guilds: ReadonlyArray<{id: string}>): EmojiContext {
		const baseUnicodeEmojiIndex = getBaseUnicodeEmojiIndex();
		const customEmojisByLowerName = new Map<string, FlatEmoji>();
		if (this.guilds.size === 0) {
			return {emojis: baseUnicodeEmojiIndex.emojis, customEmojisByLowerName};
		}
		const takenNames = new Set(baseUnicodeEmojiIndex.reservedNames);
		const nextSuffixByName = new Map<string, number>();
		const result: Array<FlatEmoji> = [...baseUnicodeEmojiIndex.emojis];
		const takeDisplayName = (emoji: GuildEmoji): string => {
			const lowerName = emoji.name.toLowerCase();
			if (!takenNames.has(lowerName)) {
				takenNames.add(lowerName);
				return emoji.name;
			}
			let suffix = nextSuffixByName.get(lowerName) ?? 1;
			while (takenNames.has(`${lowerName}~${suffix}`)) suffix++;
			nextSuffixByName.set(lowerName, suffix + 1);
			takenNames.add(`${lowerName}~${suffix}`);
			return `${emoji.name}~${suffix}`;
		};
		const addGuildEmojis = (guildIdToAdd: string): void => {
			const guildEmoji = this.guilds.get(guildIdToAdd);
			if (!guildEmoji) return;
			const displayNames = new Map<string, string>();
			for (const emoji of [...guildEmoji.usableEmojis].sort(compareGuildEmojiNames)) {
				displayNames.set(emoji.id, takeDisplayName(emoji));
			}
			for (const emoji of guildEmoji.usableEmojis) {
				const displayName = displayNames.get(emoji.id) ?? emoji.name;
				const flatEmoji: FlatEmoji =
					displayName === emoji.name
						? emoji
						: {
								...emoji,
								name: displayName,
								uniqueName: emoji.name,
								allNamesString: `:${displayName}:`,
								useSpriteSheet: false,
							};
				result.push(flatEmoji);
				customEmojisByLowerName.set(displayName.toLowerCase(), flatEmoji);
			}
		};
		if (guildId) {
			addGuildEmojis(guildId);
		}
		for (const guild of guilds) {
			if (guild.id !== guildId) {
				addGuildEmojis(guild.id);
			}
		}
		return {emojis: Object.freeze(result), customEmojisByLowerName};
	}
}

const emojiGuildRegistry = new EmojiGuildRegistry();

class Emoji {
	skinTone = '';

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		initializeStore(this, () => this.initPersistence());
	}

	private async initPersistence(): Promise<void> {
		await makeSyncedField(this, {
			field: 'emoji',
			schema: EmojiStateSchema,
			persist: ['skinTone'],
			toMessage: (s) => ({skinTone: s.skinTone}),
			applyMessage: (s, m) => {
				s.skinTone = m.skinTone;
			},
		});
		UnicodeEmojis.setDefaultSkinTone(this.skinTone);
	}

	getGuildEmoji(guildId: string): ReadonlyArray<GuildEmoji> {
		return emojiGuildRegistry.getGuildEmojis(guildId);
	}

	getEmojiById(emojiId: string): FlatEmoji | undefined {
		return emojiGuildRegistry.getCustomEmojiById(emojiId);
	}

	private findBaseUnicodeEmoji(emojiName: string): FlatEmoji | undefined {
		const unicodeEmoji = UnicodeEmojis.findEmojiByShortcodeName(emojiName);
		return unicodeEmoji ? getBaseUnicodeEmojiIndex().byUsageName.get(unicodeEmoji.uniqueName) : undefined;
	}

	private resolveMessageShortcode(channel: Channel | null, emojiName: string): FlatEmoji | undefined {
		return (
			this.findBaseUnicodeEmoji(emojiName) ??
			emojiGuildRegistry.getCustomEmojiByDisplayName(channel?.guildId, emojiName)
		);
	}

	private findMessageEmojis(channel: Channel | null, content: string): Array<FlatEmoji> {
		const emojis: Array<FlatEmoji> = [];
		const text = content
			.replace(MESSAGE_CODE_PATTERN, ' ')
			.replace(MESSAGE_CUSTOM_EMOJI_PATTERN, (_match, emojiId: string) => {
				const emoji = emojiGuildRegistry.getCustomEmojiById(emojiId);
				if (emoji) emojis.push(emoji);
				return ' ';
			});
		const shortcodePattern = new RegExp(MESSAGE_EMOJI_SHORTCODE_PATTERN.source, 'g');
		const textPieces: Array<string> = [];
		let pieceStart = 0;
		for (let match = shortcodePattern.exec(text); match !== null; match = shortcodePattern.exec(text)) {
			const emoji = this.resolveMessageShortcode(channel, match[1]);
			if (!emoji) {
				shortcodePattern.lastIndex = match.index + match[1].length + 1;
				continue;
			}
			emojis.push(emoji);
			textPieces.push(text.slice(pieceStart, match.index));
			pieceStart = shortcodePattern.lastIndex;
		}
		textPieces.push(text.slice(pieceStart));
		const remainingText = textPieces.join(' ');
		for (const match of UnicodeEmojis.matchEmojiSurrogates(remainingText)) {
			const emoji = match.name ? this.findBaseUnicodeEmoji(match.name) : undefined;
			if (emoji) emojis.push(emoji);
		}
		return emojis;
	}

	recordMessageEmojiUses(channel: Channel | null, content: string): void {
		const usageKeys = this.findMessageEmojis(channel, content)
			.filter((emoji) => checkEmojiAvailability(i18n, emoji, channel).canUse)
			.map((emoji) => getEmojiUsageKey(emoji));
		EmojiPicker.recordMessageEmojiUses(usageKeys);
	}

	recordReactionEmojiUse(emoji: Readonly<{id?: string | null; name: string}>): void {
		const resolved = emoji.id
			? emojiGuildRegistry.getCustomEmojiById(emoji.id)
			: this.findBaseUnicodeEmoji(UnicodeEmojis.getSurrogateName(emoji.name) ?? '');
		if (resolved) {
			EmojiPicker.recordReactionEmojiUse(getEmojiUsageKey(resolved));
		}
	}

	getEmojiByUsageKey(emojiKey: string): FlatEmoji | undefined {
		if (emojiKey.startsWith(UNICODE_EMOJI_USAGE_KEY_PREFIX)) {
			return this.findBaseUnicodeEmoji(emojiKey.slice(UNICODE_EMOJI_USAGE_KEY_PREFIX.length));
		}
		const emojiId = getCustomEmojiIdFromUsageKey(emojiKey);
		return emojiId ? emojiGuildRegistry.getCustomEmojiById(emojiId) : undefined;
	}

	findCustomEmojiForShortcode(
		channel: Channel | null,
		emojiName: string,
		guildIdFallback: string | null = null,
	): FlatEmoji | undefined {
		return emojiGuildRegistry.getCustomEmojiByDisplayName(channel?.guildId ?? guildIdFallback, emojiName);
	}

	getEmojiMarkdown(emoji: FlatEmoji): string {
		if (emoji.id) {
			return `<${emoji.animated ? 'a' : ''}:${emoji.uniqueName}:${emoji.id}>`;
		}
		if (emoji.hasSkinTones && this.skinTone) {
			const skinToneName = UnicodeEmojis.nameForSurrogate(this.skinTone, false);
			if (skinToneName) {
				return `:${emoji.uniqueName}::${skinToneName}:`;
			}
		}
		return `:${emoji.uniqueName}:`;
	}

	getAllEmojis(channel: Channel | null): ReadonlyArray<FlatEmoji> {
		return emojiGuildRegistry.getAllEmojis(channel?.guildId);
	}

	getQuickReactionEmojis(channel: Channel | null, count: number): Array<FlatEmoji> {
		const result: Array<FlatEmoji> = [];
		const seen = new Set<string>();
		const addEmoji = (emojiKey: string): void => {
			const emoji = this.getEmojiByUsageKey(emojiKey);
			if (!emoji || result.length >= count) return;
			const identity = emoji.id ?? emoji.uniqueName;
			if (seen.has(identity) || !checkEmojiAvailability(i18n, emoji, channel).canUse) return;
			seen.add(identity);
			result.push(emoji);
		};
		const ranking = EmojiPicker.getReactionRanking();
		for (const emojiKey of [
			...EmojiPicker.favoriteEmojis,
			...EmojiPicker.getFrecentEmojiKeys(ranking),
			...EmojiPicker.getDefaultEmojiKeys(),
		]) {
			addEmoji(emojiKey);
			if (result.length >= count) break;
		}
		return result;
	}

	search(
		channel: Channel | null,
		query: string,
		count = 0,
		options: EmojiSearchOptions = {},
	): ReadonlyArray<FlatEmoji> {
		const {filter, history = 'general'} = options;
		return emojiGuildRegistry.search(
			channel?.guildId,
			normalizeEmojiSearchQuery(query),
			count,
			(emoji) => (!filter || filter(emoji)) && checkEmojiAvailability(i18n, emoji, channel).canUse,
			history,
		);
	}

	getAllEmojisForRoleIcon(guildId: string): ReadonlyArray<FlatEmoji> {
		return emojiGuildRegistry.getAllEmojis(guildId);
	}

	searchForRoleIcon(guildId: string, query: string): ReadonlyArray<FlatEmoji> {
		return emojiGuildRegistry.search(
			guildId,
			normalizeEmojiSearchQuery(query),
			0,
			(emoji) => checkRoleIconEmojiAvailability(emoji, guildId).canUse,
			'general',
		);
	}

	setSkinTone(skinTone: string): void {
		this.skinTone = skinTone;
		UnicodeEmojis.setDefaultSkinTone(skinTone);
	}

	handleGatewayReady({guilds}: {guilds: ReadonlyArray<GuildReadyData>}): void {
		if (Initialization.isStale) {
			const present = new Set(guilds.map((guild) => guild.id));
			for (const guildId of emojiGuildRegistry.guildIds()) {
				if (!present.has(guildId)) this.handleGuildDelete({guildId});
			}
		}
		this.hydrateFromSnapshot(
			guilds.map((guild) => ({guildId: guild.id, emojis: guild.emojis})),
			{append: Initialization.isStale},
		);
	}

	hydrateFromSnapshot(
		guildEmojis: ReadonlyArray<{guildId: string; emojis: ReadonlyArray<WireGuildEmoji>}>,
		options: {append: boolean} = {append: false},
	): void {
		if (!options.append) emojiGuildRegistry.reset();
		let changed = !options.append;
		for (const {guildId, emojis} of guildEmojis) {
			changed = emojiGuildRegistry.updateGuild(guildId, emojis) || changed;
		}
		if (changed) ComponentBus.dispatch('EMOJI_PICKER_RERENDER');
	}

	handleGuildUpdate({guild}: {guild: GuildReadyData | WireGuild}): void {
		if (!('emojis' in guild)) {
			ComponentBus.dispatch('EMOJI_PICKER_RERENDER');
			return;
		}
		emojiGuildRegistry.updateGuild(guild.id, guild.emojis);
		ComponentBus.dispatch('EMOJI_PICKER_RERENDER');
	}

	handleGuildEmojiUpdated({guildId, emojis}: {guildId: string; emojis: ReadonlyArray<WireGuildEmoji>}): void {
		emojiGuildRegistry.updateGuild(guildId, emojis);
		patchGuildEmojiCacheFromGateway(guildId, emojis);
		ComponentBus.dispatch('EMOJI_PICKER_RERENDER');
	}

	handleGuildDelete({guildId}: {guildId: string}): void {
		emojiGuildRegistry.deleteGuild(guildId);
		ComponentBus.dispatch('EMOJI_PICKER_RERENDER');
	}
}

export default new Emoji();

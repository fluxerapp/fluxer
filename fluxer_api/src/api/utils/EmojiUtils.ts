// SPDX-License-Identifier: AGPL-3.0-or-later

import type {EmojiID, GuildID, UserID, WebhookID} from '@app/api/BrandedTypes';
import {createEmojiID} from '@app/api/BrandedTypes';
import {createMessageResponseDataService} from '@app/api/channel/services/message/MessageResponseDataService';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {resolveLimitSafe} from '@app/api/limits/LimitConfigUtils';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import type {GuildEmoji} from '@app/api/models/GuildEmoji';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {MESSAGE_MARKDOWN_PARSER_FLAGS} from '@fluxer/markdown_parser/ts/ParserFlags';

type EmojiGuildRepository = Pick<GuildRepository, 'getEmoji' | 'getEmojiById' | 'findUnique'>;
type EmojiUserRepository = Pick<UserRepository, 'findUnique'>;

interface SanitizeCustomEmojisParams {
	content: string;
	userId: UserID | null;
	webhookId: WebhookID | null;
	guildId: GuildID | null;
	userRepository: EmojiUserRepository;
	guildRepository: EmojiGuildRepository;
	limitConfigService: LimitConfigService;
	hasPermission?: (permission: bigint) => Promise<boolean>;
	parserFlags?: number;
}

interface EmojiMatch {
	name: string;
	emojiId: EmojiID;
	animated: boolean;
	span: readonly [number, number] | null;
}

export async function sanitizeCustomEmojis(params: SanitizeCustomEmojisParams): Promise<string> {
	const {
		content,
		userId,
		webhookId,
		guildId,
		userRepository,
		guildRepository,
		limitConfigService,
		hasPermission,
		parserFlags = MESSAGE_MARKDOWN_PARSER_FLAGS,
	} = params;
	const emojiMatches = await collectEmojiMatches(content, parserFlags);
	if (emojiMatches.length === 0) {
		return content;
	}
	const hasGlobalExpressions = userId
		? await checkUserGlobalExpressions(userId, userRepository, limitConfigService)
		: 0;
	const isWebhook = webhookId != null;
	const emojiLookups = await batchFetchEmojis(emojiMatches, guildId, guildRepository);
	let canUseExternalEmojis: boolean | null = null;
	if (hasGlobalExpressions > 0 && hasPermission && guildId) {
		const hasExternalEmojis = emojiLookups.some((lookup) => lookup.guildEmoji === null && lookup.globalEmoji !== null);
		if (hasExternalEmojis) {
			canUseExternalEmojis = await hasPermission(Permissions.USE_EXTERNAL_EMOJIS);
		}
	}
	const replacements = await determineReplacements({
		emojiMatches,
		emojiLookups,
		guildId,
		isWebhook,
		hasGlobalExpressions,
		canUseExternalEmojis,
	});
	return applyReplacements(content, replacements);
}

async function collectEmojiMatches(content: string, parserFlags: number): Promise<Array<EmojiMatch>> {
	if (!content.includes('<')) return [];
	const [refs] = await createMessageResponseDataService().analyzeContents([content], parserFlags);
	return (refs?.custom_emoji ?? []).map((emoji) => ({
		name: emoji.name,
		emojiId: createEmojiID(BigInt(emoji.id)),
		animated: emoji.animated,
		span: emoji.span ?? null,
	}));
}

export async function checkUserGlobalExpressions(
	userId: UserID,
	userRepository: EmojiUserRepository,
	limitConfigService: LimitConfigService,
): Promise<number> {
	const user = await userRepository.findUnique(userId);
	const ctx = createLimitMatchContext({user});
	return resolveLimitSafe(limitConfigService.getConfigSnapshot(), ctx, 'feature_global_expressions', 0);
}

interface EmojiLookupResult {
	emojiId: EmojiID;
	guildEmoji: GuildEmoji | null;
	globalEmoji: GuildEmoji | null;
}

async function batchFetchEmojis(
	matches: Array<EmojiMatch>,
	guildId: GuildID | null,
	guildRepository: EmojiGuildRepository,
): Promise<Array<EmojiLookupResult>> {
	const uniqueEmojiIds = [...new Set(matches.map((m) => m.emojiId))];
	const lookupResults = await Promise.all(
		uniqueEmojiIds.map(async (emojiId) => {
			const [guildEmoji, globalEmoji] = await Promise.all([
				guildId ? guildRepository.getEmoji(emojiId, guildId) : Promise.resolve(null),
				guildRepository.getEmojiById(emojiId),
			]);
			return {emojiId, guildEmoji, globalEmoji};
		}),
	);
	const lookupMap = new Map<EmojiID, EmojiLookupResult>();
	for (const result of lookupResults) {
		lookupMap.set(result.emojiId, result);
	}
	return matches.map((match) => lookupMap.get(match.emojiId)!);
}

type Replacement = {span: readonly [number, number]; replacement: string} | {token: string; replacement: string};

async function determineReplacements(params: {
	emojiMatches: Array<EmojiMatch>;
	emojiLookups: Array<EmojiLookupResult>;
	guildId: GuildID | null;
	isWebhook: boolean;
	hasGlobalExpressions: number;
	canUseExternalEmojis: boolean | null;
}): Promise<Array<Replacement>> {
	const {emojiMatches, emojiLookups, guildId, isWebhook, hasGlobalExpressions, canUseExternalEmojis} = params;
	const replacements: Array<Replacement> = [];
	for (let i = 0; i < emojiMatches.length; i++) {
		const match = emojiMatches[i];
		const lookup = emojiLookups[i];
		const shouldReplace = await shouldReplaceEmoji({
			lookup,
			guildId,
			isWebhook,
			hasGlobalExpressions,
			canUseExternalEmojis,
		});
		if (shouldReplace) {
			const replacement = `:${match.name}:`;
			replacements.push(
				match.span === null
					? {token: `<${match.animated ? 'a' : ''}:${match.name}:${match.emojiId}>`, replacement}
					: {span: match.span, replacement},
			);
		}
	}
	return replacements;
}

async function shouldReplaceEmoji(params: {
	lookup: EmojiLookupResult;
	guildId: GuildID | null;
	isWebhook: boolean;
	hasGlobalExpressions: number;
	canUseExternalEmojis: boolean | null;
}): Promise<boolean> {
	const {lookup, guildId, isWebhook, hasGlobalExpressions, canUseExternalEmojis} = params;
	if (!guildId) {
		if (!lookup.globalEmoji) return true;
		if (!isWebhook && hasGlobalExpressions === 0) return true;
		return false;
	}
	if (lookup.guildEmoji) {
		return false;
	}
	if (!lookup.globalEmoji) return true;
	if (!isWebhook && hasGlobalExpressions === 0) return true;
	if (hasGlobalExpressions > 0 && canUseExternalEmojis === false) return true;
	return false;
}

function applyReplacements(content: string, replacements: Array<Replacement>): string {
	if (replacements.length === 0) return content;
	const spanned = replacements.flatMap((entry) => ('span' in entry ? [entry] : []));
	let result = content;
	for (const {span, replacement} of spanned.sort((a, b) => b.span[0] - a.span[0])) {
		result = result.substring(0, span[0]) + replacement + result.substring(span[1]);
	}
	for (const entry of replacements) {
		if ('token' in entry) result = result.split(entry.token).join(entry.replacement);
	}
	return result;
}

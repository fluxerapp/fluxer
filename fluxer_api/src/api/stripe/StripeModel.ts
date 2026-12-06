// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID} from '@app/api/BrandedTypes';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import {type GiftCode, getGiftShareCode, getGiftShareState, isGiftLinkExpired} from '@app/api/models/GiftCode';
import type {GiftClaimGuild} from '@app/api/stripe/services/GiftSharingService';
import type {
	GiftClaimRulesResponse,
	GiftCodeMetadataResponse,
	GiftCodeResponse,
} from '@fluxer/schema/src/domains/premium/GiftCodeSchemas';

type FindClaimGuild = (guildId: GuildID) => Promise<GiftClaimGuild | null>;

interface MapGiftCodeToResponseParams {
	giftCode: GiftCode;
	shareCode: string;
	userCacheService: UserCacheService;
	requestCache: RequestCache;
	findClaimGuild: FindClaimGuild;
	includeCreator?: boolean;
}

interface MapGiftCodeToMetadataResponseParams {
	giftCode: GiftCode;
	codeAsShareCode?: boolean;
	userCacheService: UserCacheService;
	requestCache: RequestCache;
	findClaimGuild: FindClaimGuild;
}

async function mapGiftClaimRules(
	giftCode: GiftCode,
	userCacheService: UserCacheService,
	requestCache: RequestCache,
	findClaimGuild: FindClaimGuild,
): Promise<GiftClaimRulesResponse> {
	const [recipient, guild] = await Promise.all([
		giftCode.recipientUserId ? userCacheService.getUserPartialResponse(giftCode.recipientUserId, requestCache) : null,
		giftCode.recipientGuildId ? findClaimGuild(giftCode.recipientGuildId) : null,
	]);
	return {
		recipient,
		guild: giftCode.recipientGuildId
			? {
					id: giftCode.recipientGuildId.toString(),
					name: guild?.name ?? null,
					icon: guild?.iconHash ?? null,
				}
			: null,
		non_premium_only: giftCode.nonPremiumOnly,
	};
}

export async function mapGiftCodeToResponse({
	giftCode,
	shareCode,
	userCacheService,
	requestCache,
	findClaimGuild,
	includeCreator = false,
}: MapGiftCodeToResponseParams): Promise<GiftCodeResponse> {
	const [createdBy, rules] = await Promise.all([
		includeCreator ? userCacheService.getUserPartialResponse(giftCode.createdByUserId, requestCache) : null,
		mapGiftClaimRules(giftCode, userCacheService, requestCache, findClaimGuild),
	]);
	return {
		code: shareCode,
		duration_type: giftCode.durationType,
		duration_quantity: giftCode.durationQuantity,
		redeemed: !!giftCode.redeemedAt,
		created_by: createdBy,
		rules,
		expired: isGiftLinkExpired(giftCode),
	};
}

export async function mapGiftCodeToMetadataResponse({
	giftCode,
	codeAsShareCode = false,
	userCacheService,
	requestCache,
	findClaimGuild,
}: MapGiftCodeToMetadataResponseParams): Promise<GiftCodeMetadataResponse> {
	const [createdBy, redeemedBy, rules] = await Promise.all([
		userCacheService.getUserPartialResponse(giftCode.createdByUserId, requestCache),
		giftCode.redeemedByUserId ? userCacheService.getUserPartialResponse(giftCode.redeemedByUserId, requestCache) : null,
		mapGiftClaimRules(giftCode, userCacheService, requestCache, findClaimGuild),
	]);
	const shareCode = getGiftShareCode(giftCode);
	return {
		code: codeAsShareCode && giftCode.redeemedAt === null && shareCode !== null ? shareCode : giftCode.code,
		duration_type: giftCode.durationType,
		duration_quantity: giftCode.durationQuantity,
		created_at: giftCode.createdAt.toISOString(),
		purchased_at: giftCode.createdAt.toISOString(),
		created_by: createdBy,
		redeemed_at: giftCode.redeemedAt?.toISOString() ?? null,
		redeemed_by: redeemedBy,
		rules,
		state: getGiftShareState(giftCode),
		share_code: shareCode,
		link_expires_at: giftCode.linkCode ? (giftCode.linkExpiresAt?.toISOString() ?? null) : null,
	};
}

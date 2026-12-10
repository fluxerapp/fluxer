// SPDX-License-Identifier: AGPL-3.0-or-later

import {recordAdminRead, recordAdminWrite} from '@app/api/admin/AdminAuditRecorder';
import {Config} from '@app/api/Config';
import {SYSTEM_USER_ID} from '@app/api/constants/Core';
import {requireAdminACL} from '@app/api/middleware/AdminMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {type GiftCode, getGiftShareState} from '@app/api/models/GiftCode';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import {getEffectiveBillingConfig, isPremiumTieringActive} from '@app/api/stripe/BillingConfigCache';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {FeatureNotAvailableSelfHostedError} from '@fluxer/errors/src/domains/core/FeatureNotAvailableSelfHostedError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {CodesResponse, GenerateGiftCodesRequest} from '@fluxer/schema/src/domains/admin/AdminSchemas';
import {GiftCodeParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {AdminGiftCodeResponse} from '@fluxer/schema/src/domains/premium/GiftCodeSchemas';

function trimTrailingSlash(value: string): string {
	return value.endsWith('/') ? value.slice(0, -1) : value;
}

function mapAdminGiftCode(gift: GiftCode): AdminGiftCodeResponse {
	return {
		code: gift.code,
		state: getGiftShareState(gift),
		revoked: gift.revokedAt !== null,
		duration_type: gift.durationType,
		duration_quantity: gift.durationQuantity,
		created_by_user_id: gift.createdByUserId.toString(),
		created_at: gift.createdAt.toISOString(),
		stripe_payment_intent_id: gift.stripePaymentIntentId,
		link_only: gift.linkOnly,
		has_link: gift.linkCode !== null,
		link_created_at: gift.linkCreatedAt?.toISOString() ?? null,
		link_expires_at: gift.linkCode ? (gift.linkExpiresAt?.toISOString() ?? null) : null,
		recipient_user_id: gift.recipientUserId?.toString() ?? null,
		recipient_guild_id: gift.recipientGuildId?.toString() ?? null,
		non_premium_only: gift.nonPremiumOnly,
		redeemed_by_user_id: gift.redeemedByUserId?.toString() ?? null,
		redeemed_at: gift.redeemedAt?.toISOString() ?? null,
		redeemed_geoip_country_code: gift.redeemedGeoipCountryCode,
		redeemed_billing_country_code: gift.redeemedBillingCountryCode,
	};
}

export function CodesAdminController(app: HonoApp) {
	app.post(
		'/admin/gift-codes',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_CODE_GENERATION),
		requireAdminACL(AdminACLs.GIFT_CODES_GENERATE),
		Validator('json', GenerateGiftCodesRequest),
		OpenAPI({
			operationId: 'create_admin_gift_codes',
			summary: 'Issue gift codes',
			description:
				'Create one-use premium gift codes and return their complete redemption links. Use a positive duration, or the duration type lifetime for premium that never ends when the billing setting lifetime_gift_codes allows it. On self-hosted instances the premium mode must be mirror. Requires GIFT_CODES_GENERATE permission.',
			responseSchema: CodesResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			if (!isPremiumTieringActive()) {
				throw new FeatureNotAvailableSelfHostedError();
			}
			const adminService = ctx.get('adminService');
			const {count, duration_type, duration_quantity} = ctx.req.valid('json');
			if (duration_type === 'lifetime' && !getEffectiveBillingConfig().lifetimeGiftCodes) {
				throw InputValidationError.create('duration_type', 'Lifetime gift codes are turned off on this instance');
			}
			const codes = await adminService.codeGenerationService.generateGiftCodes({
				count,
				durationType: duration_type,
				durationQuantity: duration_quantity,
				createdByUserId: Config.instance.selfHosted ? ctx.get('adminUserId') : SYSTEM_USER_ID,
			});
			await recordAdminWrite(ctx, {
				targetType: 'gift_code',
				targetId: BigInt(0),
				action: 'generate_gift_codes',
				metadata: {
					count: codes.length.toString(),
					duration_type: duration_type,
					duration_quantity: duration_quantity.toString(),
				},
			});
			const baseUrl = trimTrailingSlash(Config.endpoints.gift);
			return ctx.json({
				codes: codes.map((code) => `${baseUrl}/${code}`),
			});
		},
	);
	app.delete(
		'/admin/gift-codes/:code',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_CODE_GENERATION),
		requireAdminACL(AdminACLs.GIFT_CODES_GENERATE),
		Validator('param', GiftCodeParam),
		OpenAPI({
			operationId: 'revoke_admin_gift_code',
			summary: 'Revoke gift code',
			description:
				'Revoke a gift code that nobody has redeemed, so it can no longer be redeemed. Pass the code, which is the last part of the redemption link. Returns 404 when the code is unknown or already revoked, and 400 when it was redeemed, in which case Remove user premium ends the premium it gave, or when a customer bought it. Creates audit log entry. Requires GIFT_CODES_GENERATE permission.',
			responseSchema: null,
			statusCode: 204,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const giftCode = await ctx.get('adminService').codeGenerationService.revokeGiftCode(ctx.req.valid('param').code);
			await recordAdminWrite(ctx, {
				targetType: 'gift_code',
				targetId: BigInt(0),
				action: 'revoke_gift_code',
				metadata: {
					code: giftCode.code,
					duration_type: giftCode.durationType,
					duration_quantity: giftCode.durationQuantity.toString(),
				},
			});
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/admin/gift-codes/:code',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_CODE_GENERATION),
		requireAdminACL(AdminACLs.GIFT_CODES_GENERATE),
		Validator('param', GiftCodeParam),
		OpenAPI({
			operationId: 'get_admin_gift_code',
			summary: 'Look up gift code',
			description:
				'Returns one gift code with its state, claim rules, link state, payment intent, redeemer and the countries stored at redemption. Pass the gift code or the code from its link. Creates audit log entry. Requires GIFT_CODES_GENERATE permission.',
			responseSchema: AdminGiftCodeResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const gift = await ctx.get('adminService').codeGenerationService.lookupGiftCode(ctx.req.valid('param').code);
			await recordAdminRead(ctx, {
				targetType: 'gift_code',
				targetId: BigInt(0),
				action: 'view_gift_code',
				metadata: {code: gift.code},
			});
			return ctx.json(mapAdminGiftCode(gift));
		},
	);
	app.delete(
		'/admin/gift-codes/:code/link',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_CODE_GENERATION),
		requireAdminACL(AdminACLs.GIFT_CODES_GENERATE),
		Validator('param', GiftCodeParam),
		OpenAPI({
			operationId: 'stop_admin_gift_code_link',
			summary: 'Stop gift link',
			description:
				'Stops the link of a gift nobody has redeemed. The gift goes back to its owner as ready to send, and the owner can make a new link. Pass the gift code or the code from its link. Returns 404 when the code is unknown or revoked and 400 when it was redeemed. Creates audit log entry. Requires GIFT_CODES_GENERATE permission.',
			responseSchema: AdminGiftCodeResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const found = await ctx.get('adminService').codeGenerationService.lookupGiftCode(ctx.req.valid('param').code);
			const gift = await ctx.get('stripeService').giftSharing.stopLinkAsStaff(found.code);
			await recordAdminWrite(ctx, {
				targetType: 'gift_code',
				targetId: BigInt(0),
				action: 'stop_gift_code_link',
				metadata: {code: gift.code},
			});
			return ctx.json(mapAdminGiftCode(gift));
		},
	);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {GIFT_CODE_DURATION_TYPE_DEFINITIONS} from '@fluxer/constants/src/GiftCodeConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {CnpjSchema} from '@fluxer/schema/src/domains/premium/Cnpj';
import {DistributionQueryParam, DistributionTokenParam} from '@fluxer/schema/src/domains/premium/DistributionSchemas';
import {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {
	createNamedStringLiteralUnion,
	createStringType,
	SnowflakeStringType,
	SnowflakeType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

export const GIFT_CHECKOUT_MAX_QUANTITY = 99;

export const CheckoutPaymentMethodEnum = z.enum(['card', 'pix', 'upi']);

export type CheckoutPaymentMethod = z.infer<typeof CheckoutPaymentMethodEnum>;

export const CreateCheckoutSessionRequest = z.object({
	price_id: createStringType().describe('The Stripe price ID for the subscription plan'),
	country_code: createStringType(2, 2)
		.optional()
		.describe(
			'Two-letter country code used for regional pricing. Only used when the server cannot geolocate the request; otherwise the request GeoIP country wins.',
		),
	client_geoip_country_code: createStringType(2, 2)
		.optional()
		.describe('Two-letter country code observed by the client GeoIP store before checkout'),
	eu_withdrawal_waiver_accepted: z
		.boolean()
		.optional()
		.describe('Whether the EU/EEA digital content withdrawal waiver was expressly accepted before checkout'),
	payment_method: CheckoutPaymentMethodEnum.optional().describe(
		'Preferred payment method. card (default) uses the account Payment Method Configuration. pix requires a BRL recurring price and enables Pix Automático. upi requires an INR recurring price and enables RBI-compliant UPI mandates.',
	),
	is_business: z
		.boolean()
		.optional()
		.describe(
			'Whether the purchase is for a business. When true, Stripe Checkout requires a billing address for the invoice. When false or omitted, billing address collection is left to Stripe (auto).',
		),
	cnpj: CnpjSchema.optional(),
	distribution: DistributionQueryParam,
	distribution_token: DistributionTokenParam,
	quantity: z
		.number()
		.int()
		.min(1)
		.max(GIFT_CHECKOUT_MAX_QUANTITY)
		.optional()
		.describe(
			'How many gifts of the chosen length to buy, from 1 to 99. Only gift checkouts accept it, and the instance billing config can set a lower limit.',
		),
	gift_links: z
		.boolean()
		.optional()
		.describe(
			'Whether the client can send gifts through gift links. When true, the gifts start held and only their owner can redeem their own codes. When false or omitted, they get codes anyone can redeem. Only gift checkouts use it.',
		),
});

export type CreateCheckoutSessionRequest = z.infer<typeof CreateCheckoutSessionRequest>;

export const GiftCodeDurationTypeSchema = createNamedStringLiteralUnion(
	GIFT_CODE_DURATION_TYPE_DEFINITIONS,
	'Gift code duration unit',
);

export const GiftClaimGuildResponse = z.object({
	id: SnowflakeStringType.describe('The ID of the community'),
	name: z.string().nullable().describe('The name of the community, or null when it no longer exists'),
	icon: z.string().nullish().describe('The hash of the community icon'),
});

export type GiftClaimGuildResponse = z.infer<typeof GiftClaimGuildResponse>;

export const GiftClaimRulesResponse = z.object({
	recipient: z
		.lazy(() => UserPartialResponse)
		.nullable()
		.describe('The only user who can claim the gift, or null when it is not for one person'),
	guild: GiftClaimGuildResponse.nullable().describe(
		'The community whose members can claim the gift, or null when it is not for one community',
	),
	non_premium_only: z.boolean().describe('Whether people who already have premium are refused'),
});

export type GiftClaimRulesResponse = z.infer<typeof GiftClaimRulesResponse>;

export const GiftCodeResponse = z.object({
	code: z.string().describe('The code from the gift link'),
	duration_type: GiftCodeDurationTypeSchema.describe('Duration unit for the gift entitlement'),
	duration_quantity: z.number().int().describe('Duration quantity for the selected duration unit'),
	redeemed: z.boolean().describe('Whether the gift code has been redeemed'),
	created_by: z
		.lazy(() => UserPartialResponse)
		.nullish()
		.describe('The user who created the gift code'),
	rules: GiftClaimRulesResponse.describe('Who can claim the gift'),
	expired: z.boolean().describe('Whether the gift link has expired'),
});

export type GiftCodeResponse = z.infer<typeof GiftCodeResponse>;

export const GiftShareStateSchema = z
	.enum(['held', 'shared', 'expired', 'redeemed'])
	.describe(
		'held has no working link, shared has a link that works, expired has a link past its expiry, and redeemed has been claimed',
	);

export const GiftCodeMetadataResponse = GiftCodeResponse.omit({redeemed: true, expired: true}).extend({
	code: z.string().describe('The ID of the gift for the owner routes. Links use share_code.'),
	created_at: z.iso.datetime().describe('Timestamp when the gift code was created'),
	purchased_at: z.iso.datetime().describe('When the gift was bought, in UTC'),
	created_by: z.lazy(() => UserPartialResponse).describe('The user who created the gift code'),
	redeemed_at: z.iso.datetime().nullish().describe('Timestamp when the gift code was redeemed'),
	redeemed_by: z
		.lazy(() => UserPartialResponse)
		.nullish()
		.describe('The user who redeemed the gift code'),
	state: GiftShareStateSchema,
	share_code: z.string().nullable().describe('The code that goes in the gift link, or null when the gift is held'),
	link_expires_at: z.iso.datetime().nullable().describe('When the current link stops working, or null for never'),
});

export type GiftCodeMetadataResponse = z.infer<typeof GiftCodeMetadataResponse>;

export const GiftCodeMetadataListResponse = z.array(GiftCodeMetadataResponse);

export const GIFT_LINKS_CAPABILITY = 'gift_links';

export const GiftClientCapabilitiesHeader = z.object({
	'x-fluxer-capabilities': z
		.string()
		.nullish()
		.describe(
			'Comma-separated client capabilities. A client that lists gift_links gets each gift as it is. Without it, every unredeemed gift with no working link gets one, and code holds the link code, so the client shares a link that works.',
		),
});

export function hasGiftLinksCapability(headerValue: string | null | undefined): boolean {
	if (!headerValue || headerValue.length > 512) {
		return false;
	}
	return headerValue.split(',').some((name) => name.trim().toLowerCase() === GIFT_LINKS_CAPABILITY);
}

export const UpdateGiftClaimRulesRequest = z
	.object({
		recipient_user_id: SnowflakeType.nullish().describe(
			'The only user who can claim the gift. null clears it, and leaving it out keeps the current value.',
		),
		guild_id: SnowflakeType.nullish().describe(
			'The community whose members can claim the gift. null clears it, and leaving it out keeps the current value.',
		),
		non_premium_only: z
			.boolean()
			.nullish()
			.describe('Whether people who already have premium are refused. null turns it off.'),
	})
	.superRefine((value, ctx) => {
		if (value.recipient_user_id != null && value.guild_id != null) {
			ctx.addIssue({
				code: 'custom',
				message: ValidationErrorCodes.GIFT_RECIPIENT_AND_COMMUNITY_EXCLUSIVE,
				path: ['guild_id'],
			});
		}
	});

export type UpdateGiftClaimRulesRequest = z.infer<typeof UpdateGiftClaimRulesRequest>;

export const GIFT_LINK_EXPIRY_SECONDS = [3600, 86400, 604800, 2592000] as const;

export const GiftLinkExpiresInSchema = z
	.literal(GIFT_LINK_EXPIRY_SECONDS)
	.describe('Seconds until a gift link stops working: 3600, 86400, 604800 or 2592000');

export const CreateGiftLinkRequest = z.object({
	expires_in: GiftLinkExpiresInSchema.nullish().describe(
		'Seconds until the link stops working (3600, 86400, 604800 or 2592000), or null for never',
	),
});

export type CreateGiftLinkRequest = z.infer<typeof CreateGiftLinkRequest>;

export const GIFT_BULK_LINK_MAX_COUNT = GIFT_CHECKOUT_MAX_QUANTITY;

export const CreateGiftLinksRequest = z
	.strictObject({
		duration_type: GiftCodeDurationTypeSchema.optional().describe(
			'The duration unit of the gifts to send. Send it with duration_quantity and count, or send codes.',
		),
		duration_quantity: z
			.number()
			.int()
			.min(0)
			.optional()
			.describe('The duration quantity of the gifts to send, where 0 is lifetime'),
		codes: z
			.array(createStringType(1, 64))
			.min(1)
			.max(GIFT_BULK_LINK_MAX_COUNT)
			.optional()
			.describe('The IDs of the gifts to send, from 1 to 99. Gifts that are not ready to send are left out.'),
		count: z
			.number()
			.int()
			.min(1)
			.max(GIFT_BULK_LINK_MAX_COUNT)
			.optional()
			.describe(
				'How many links to make, from 1 to 99. Required with a gift length. With codes it defaults to the number of codes.',
			),
		recipient_user_id: SnowflakeType.nullish().describe('The only user who can claim each gift'),
		guild_id: SnowflakeType.nullish().describe('The community whose members can claim each gift'),
		non_premium_only: z.boolean().nullish().describe('Whether people who already have premium are refused'),
		expires_in: GiftLinkExpiresInSchema.nullish().describe(
			'Seconds until the links stop working (3600, 86400, 604800 or 2592000), or null for never',
		),
		idempotency_key: createStringType(1, 64)
			.optional()
			.describe(
				'A key you choose for this request. A retry with the same key within 24 hours returns the same gifts and makes no new links.',
			),
	})
	.superRefine((value, ctx) => {
		const byLength = value.duration_type !== undefined || value.duration_quantity !== undefined;
		if (byLength && value.codes !== undefined) {
			ctx.addIssue({code: 'custom', message: ValidationErrorCodes.INVALID_FORMAT, path: ['codes']});
		}
		if (!byLength && value.codes === undefined) {
			ctx.addIssue({code: 'custom', message: ValidationErrorCodes.INVALID_FORMAT, path: ['duration_type']});
		}
		if (byLength && (value.duration_type === undefined || value.duration_quantity === undefined)) {
			ctx.addIssue({
				code: 'custom',
				message: ValidationErrorCodes.INVALID_FORMAT,
				path: [value.duration_type === undefined ? 'duration_type' : 'duration_quantity'],
			});
		}
		if (byLength && value.count === undefined) {
			ctx.addIssue({code: 'custom', message: ValidationErrorCodes.INVALID_FORMAT, path: ['count']});
		}
		if (value.codes !== undefined && value.count !== undefined && value.count > value.codes.length) {
			ctx.addIssue({code: 'custom', message: ValidationErrorCodes.INVALID_FORMAT, path: ['count']});
		}
		if (value.recipient_user_id != null && value.guild_id != null) {
			ctx.addIssue({
				code: 'custom',
				message: ValidationErrorCodes.GIFT_RECIPIENT_AND_COMMUNITY_EXCLUSIVE,
				path: ['guild_id'],
			});
		}
	});

export type CreateGiftLinksRequest = z.infer<typeof CreateGiftLinksRequest>;

export const CreateGiftLinksResponse = z.object({
	requested: z.number().int().describe('How many links the request asked for'),
	gifts: z
		.array(GiftCodeMetadataResponse)
		.describe('The gifts that got a link, oldest first. It has fewer than requested when fewer gifts were ready.'),
});

export type CreateGiftLinksResponse = z.infer<typeof CreateGiftLinksResponse>;

export const AdminGiftCodeResponse = z.object({
	code: z.string().describe('The gift code'),
	state: GiftShareStateSchema,
	revoked: z.boolean().describe('Whether the gift code was revoked'),
	duration_type: GiftCodeDurationTypeSchema.describe('Duration unit for the gift entitlement'),
	duration_quantity: z.number().int().describe('Duration quantity for the selected duration unit'),
	created_by_user_id: SnowflakeStringType.describe('The ID of the user who bought or created the gift'),
	created_at: z.string().describe('ISO 8601 timestamp of when the gift was created'),
	stripe_payment_intent_id: z.string().nullable().describe('The Stripe payment intent that paid for the gift'),
	link_only: z.boolean().describe('Whether the gift code works only for its owner and others claim it through a link'),
	has_link: z.boolean().describe('Whether the gift has a link right now'),
	link_created_at: z.string().nullable().describe('ISO 8601 timestamp of when the current link was made'),
	link_expires_at: z.string().nullable().describe('ISO 8601 timestamp of when the current link stops working'),
	recipient_user_id: SnowflakeStringType.nullable().describe('The only user who can claim the gift'),
	recipient_guild_id: SnowflakeStringType.nullable().describe('The community whose members can claim the gift'),
	non_premium_only: z.boolean().describe('Whether people who already have premium are refused'),
	redeemed_by_user_id: SnowflakeStringType.nullable().describe('The ID of the user who redeemed the gift'),
	redeemed_at: z.string().nullable().describe('ISO 8601 timestamp of when the gift was redeemed'),
	redeemed_geoip_country_code: z.string().nullable().describe('Country of the IP address the gift was redeemed from'),
	redeemed_billing_country_code: z
		.string()
		.nullable()
		.describe('Billing country of the newest payment of the user who redeemed the gift'),
});

export type AdminGiftCodeResponse = z.infer<typeof AdminGiftCodeResponse>;

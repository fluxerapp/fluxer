// SPDX-License-Identifier: AGPL-3.0-or-later

import {createGuildID, createUserID, type GuildID} from '@app/api/BrandedTypes';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {HostedOnlyRoute, routeAvailableWhen} from '@app/api/middleware/BillingRouteAvailability';
import {CaptchaMiddleware} from '@app/api/middleware/CaptchaMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import {
	getEffectiveBillingConfig,
	isBillingActive,
	isPremiumTieringActive,
	isStripeServiceable,
} from '@app/api/stripe/BillingConfigCache';
import {mapGiftCodeToMetadataResponse, mapGiftCodeToResponse} from '@app/api/stripe/StripeModel';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {assertTierAllows, NO_TIER_CONTEXT} from '@app/api/user/AccountTier';
import {lookupGeoip} from '@app/api/utils/IpUtils';
import {Validator} from '@app/api/Validator';
import {relayBillingEventToExtensions} from '@app/api/worker/tasks/RelayBillingEvent';
import {TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {StripeWebhookNotAvailableError} from '@fluxer/errors/src/domains/payment/StripeWebhookNotAvailableError';
import {StripeWebhookSignatureInvalidError} from '@fluxer/errors/src/domains/payment/StripeWebhookSignatureInvalidError';
import {StripeWebhookSignatureMissingError} from '@fluxer/errors/src/domains/payment/StripeWebhookSignatureMissingError';
import {GiftCodeParam, SuccessResponse} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {
	CreateCheckoutSessionRequest,
	CreateGiftLinkRequest,
	CreateGiftLinksRequest,
	CreateGiftLinksResponse,
	GiftClientCapabilitiesHeader,
	GiftCodeMetadataListResponse,
	GiftCodeMetadataResponse,
	GiftCodeResponse,
	hasGiftLinksCapability,
	UpdateGiftClaimRulesRequest,
} from '@fluxer/schema/src/domains/premium/GiftCodeSchemas';
import {
	BillingDocumentFileResponse,
	BillingDocumentIdParam,
	BillingDocumentListQuery,
	BillingDocumentListResponse,
	ChangeSubscriptionRequest,
	CurrentSubscriptionPriceResponse,
	PlutoniumWithdrawalIdParam,
	PlutoniumWithdrawalListResponse,
	PlutoniumWithdrawRequest,
	PriceIdsQueryRequest,
	PriceIdsResponse,
	SelfServeRefundEligibilityResponse,
	SelfServeRefundResponse,
	SwitchToListPriceResponse,
	UrlResponse,
	WebhookReceivedResponse,
} from '@fluxer/schema/src/domains/premium/PremiumSchemas';

async function getPurchaseGeoipCountryCode(request: Request): Promise<string | null> {
	const geoip = await lookupGeoip(request);
	return geoip.countryCode ?? null;
}

function isStripeWebhookAvailable(): boolean {
	const billing = getEffectiveBillingConfig();
	return billing.webhookSecret !== null && isStripeServiceable(billing);
}

const GiftRouteAvailable = routeAvailableWhen(isPremiumTieringActive);
const BillingRouteAvailable = routeAvailableWhen(() => isBillingActive());
const StripeServicingRouteAvailable = routeAvailableWhen(() => isStripeServiceable());
const StripeWebhookRouteAvailable = routeAvailableWhen(isStripeWebhookAvailable);

export function StripeController(app: HonoApp) {
	app.post(
		'/premium/refund-latest',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'self_serve_refund_latest_purchase',
			responseSchema: SelfServeRefundResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Billing',
		}),
	);
	app.get(
		'/premium/refund-eligibility',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'get_self_serve_refund_eligibility',
			responseSchema: SelfServeRefundEligibilityResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Billing',
		}),
	);
	app.get(
		'/premium/withdrawals',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'list_plutonium_withdrawals',
			responseSchema: PlutoniumWithdrawalListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Billing',
		}),
	);
	app.post(
		'/premium/withdrawals/:purchase_id',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'withdraw_plutonium_purchase',
			requestSchema: PlutoniumWithdrawRequest,
			responseSchema: SelfServeRefundResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Billing',
		}),
		Validator('param', PlutoniumWithdrawalIdParam),
	);
	app.post(
		'/premium/visionary/rejoin',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'rejoin_visionary_guild',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
	);
	app.get(
		'/users/@me/billing/documents',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'list_billing_documents',
			responseSchema: BillingDocumentListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Billing',
		}),
		Validator('query', BillingDocumentListQuery),
	);
	app.get(
		'/users/@me/billing/documents/:document_id/pdf',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'download_billing_document',
			responseSchema: BillingDocumentFileResponse,
			responseContentType: 'application/pdf',
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Billing',
		}),
		Validator('param', BillingDocumentIdParam),
	);
	app.post(
		'/stripe/webhook',
		StripeWebhookRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_WEBHOOK),
		OpenAPI({
			operationId: 'process_stripe_webhook',
			summary: 'Process Stripe webhook',
			description: 'Handles incoming Stripe webhook events.',
			responseSchema: WebhookReceivedResponse,
			statusCode: 200,
			security: [],
			tags: 'Billing',
		}),
		async (ctx) => {
			const signature = ctx.req.header('stripe-signature');
			if (!signature) {
				throw new StripeWebhookSignatureMissingError();
			}
			const stripe = ctx.get('stripeService').getStripe();
			const webhookSecret = getEffectiveBillingConfig().webhookSecret;
			if (!stripe || !webhookSecret) {
				throw new StripeWebhookNotAvailableError();
			}
			const body = await ctx.req.text();
			try {
				stripe.webhooks.constructEvent(body, signature, webhookSecret);
			} catch {
				throw new StripeWebhookSignatureInvalidError();
			}
			await ctx.get('workerService').addJob('processStripeWebhook', {body, signature});
			await relayBillingEventToExtensions(ctx.get('workerService'), body);
			return ctx.json({received: true});
		},
	);
	app.post(
		'/stripe/checkout/subscription',
		BillingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_CHECKOUT_SUBSCRIPTION),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'create_checkout_session',
			summary: 'Create checkout session',
			description: 'Starts a Stripe checkout session for a premium subscription.',
			responseSchema: UrlResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Billing',
		}),
		Validator('json', CreateCheckoutSessionRequest),
		async (ctx) => {
			const {
				price_id,
				country_code,
				client_geoip_country_code,
				eu_withdrawal_waiver_accepted,
				payment_method,
				is_business,
				cnpj,
				distribution,
				distribution_token,
				quantity,
			} = ctx.req.valid('json');
			const userId = ctx.get('user').id;
			const checkoutUrl = await ctx.get('stripeService').createCheckoutSession({
				userId,
				priceId: price_id,
				isGift: false,
				countryCode: country_code,
				clientGeoipCountryCode: client_geoip_country_code,
				purchaseGeoipCountryCode: await getPurchaseGeoipCountryCode(ctx.req.raw),
				consentAccepted: eu_withdrawal_waiver_accepted,
				paymentMethod: payment_method,
				isBusiness: is_business,
				taxId: cnpj,
				distribution,
				distributionToken: distribution_token,
				quantity,
			});
			return ctx.json({url: checkoutUrl});
		},
	);
	app.post(
		'/stripe/checkout/gift',
		BillingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_CHECKOUT_GIFT),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'create_gift_checkout_session',
			summary: 'Create gift checkout session',
			description: 'Starts a checkout session for buying premium gifts.',
			responseSchema: UrlResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Billing',
		}),
		Validator('json', CreateCheckoutSessionRequest),
		async (ctx) => {
			const {
				price_id,
				country_code,
				client_geoip_country_code,
				eu_withdrawal_waiver_accepted,
				is_business,
				cnpj,
				distribution,
				distribution_token,
				quantity,
				gift_links,
			} = ctx.req.valid('json');
			const userId = ctx.get('user').id;
			const checkoutUrl = await ctx.get('stripeService').createCheckoutSession({
				userId,
				priceId: price_id,
				isGift: true,
				countryCode: country_code,
				clientGeoipCountryCode: client_geoip_country_code,
				purchaseGeoipCountryCode: await getPurchaseGeoipCountryCode(ctx.req.raw),
				consentAccepted: eu_withdrawal_waiver_accepted,
				isBusiness: is_business,
				taxId: cnpj,
				distribution,
				distributionToken: distribution_token,
				quantity,
				giftLinks: gift_links === true,
			});
			return ctx.json({url: checkoutUrl});
		},
	);
	app.get(
		'/gifts/:code',
		GiftRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.GIFT_CODE_GET),
		OpenAPI({
			operationId: 'get_gift_code',
			summary: 'Get gift code',
			description: 'Returns details about a gift code.',
			responseSchema: GiftCodeResponse,
			statusCode: 200,
			security: [],
			tags: 'Gifts',
		}),
		Validator('param', GiftCodeParam),
		async (ctx) => {
			const {code} = ctx.req.valid('param');
			const stripeService = ctx.get('stripeService');
			const giftCode = await stripeService.gifts.getGiftCode(code);
			const response = await mapGiftCodeToResponse({
				giftCode,
				shareCode: code,
				userCacheService: ctx.get('userCacheService'),
				requestCache: ctx.get('requestCache'),
				findClaimGuild: (guildId) => stripeService.giftSharing.findClaimGuild(guildId),
				includeCreator: true,
			});
			return ctx.json(response);
		},
	);
	app.post(
		'/gifts/:code/redeem',
		GiftRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.GIFT_CODE_REDEEM),
		LoginRequired,
		DefaultUserOnly,
		CaptchaMiddleware,
		OpenAPI({
			operationId: 'redeem_gift_code',
			summary: 'Redeem gift code',
			description: 'Redeems a gift code for the current user.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Gifts',
		}),
		Validator('param', GiftCodeParam),
		async (ctx) => {
			const {code} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			assertTierAllows(ctx.get('user'), TierGatedActions.GIFT_REDEEM, NO_TIER_CONTEXT);
			await ctx
				.get('stripeService')
				.gifts.redeemGiftCode(userId, code, await getPurchaseGeoipCountryCode(ctx.req.raw).catch(() => null));
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/users/@me/gifts',
		GiftRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.GIFTS_LIST),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'list_user_gifts',
			summary: 'List user gifts',
			description: 'Lists the gift codes created by the current user.',
			responseSchema: GiftCodeMetadataListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Users',
		}),
		Validator('header', GiftClientCapabilitiesHeader),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const stripeService = ctx.get('stripeService');
			const giftLinks = hasGiftLinksCapability(ctx.req.valid('header')['x-fluxer-capabilities']);
			const listed = await stripeService.gifts.getUserGifts(userId);
			const gifts = giftLinks ? listed : await stripeService.giftSharing.shareHeldGiftsByLink(userId, listed);
			const responses = await Promise.all(
				gifts.map((gift) =>
					mapGiftCodeToMetadataResponse({
						giftCode: gift,
						codeAsShareCode: !giftLinks,
						userCacheService: ctx.get('userCacheService'),
						requestCache: ctx.get('requestCache'),
						findClaimGuild: (guildId) => stripeService.giftSharing.findClaimGuild(guildId),
					}),
				),
			);
			return ctx.json(responses);
		},
	);
	app.patch(
		'/users/@me/gifts/:code',
		GiftRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.GIFT_MANAGE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'update_user_gift_claim_rules',
			summary: 'Update gift claim rules',
			description: 'Sets who can claim an unredeemed gift of the current user.',
			responseSchema: GiftCodeMetadataResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Users',
		}),
		Validator('param', GiftCodeParam),
		Validator('json', UpdateGiftClaimRulesRequest),
		async (ctx) => {
			const {code} = ctx.req.valid('param');
			const {recipient_user_id, guild_id, non_premium_only} = ctx.req.valid('json');
			const stripeService = ctx.get('stripeService');
			const gift = await stripeService.giftSharing.updateClaimRules(ctx.get('user').id, code, {
				recipientUserId: recipient_user_id == null ? recipient_user_id : createUserID(recipient_user_id),
				guildId: guild_id == null ? guild_id : createGuildID(guild_id),
				nonPremiumOnly: non_premium_only,
			});
			return ctx.json(
				await mapGiftCodeToMetadataResponse({
					giftCode: gift,
					userCacheService: ctx.get('userCacheService'),
					requestCache: ctx.get('requestCache'),
					findClaimGuild: (guildId) => stripeService.giftSharing.findClaimGuild(guildId),
				}),
			);
		},
	);
	app.post(
		'/users/@me/gifts/:code/link',
		GiftRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.GIFT_MANAGE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'create_user_gift_link',
			summary: 'Create gift link',
			description: 'Creates a new link for an unredeemed gift and stops the previous one.',
			responseSchema: GiftCodeMetadataResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Users',
		}),
		Validator('param', GiftCodeParam),
		Validator('json', CreateGiftLinkRequest),
		async (ctx) => {
			const {code} = ctx.req.valid('param');
			const {expires_in} = ctx.req.valid('json');
			const stripeService = ctx.get('stripeService');
			const gift = await stripeService.giftSharing.createLink(ctx.get('user').id, code, expires_in ?? null);
			return ctx.json(
				await mapGiftCodeToMetadataResponse({
					giftCode: gift,
					userCacheService: ctx.get('userCacheService'),
					requestCache: ctx.get('requestCache'),
					findClaimGuild: (guildId) => stripeService.giftSharing.findClaimGuild(guildId),
				}),
			);
		},
	);
	app.delete(
		'/users/@me/gifts/:code/link',
		GiftRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.GIFT_MANAGE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'delete_user_gift_link',
			summary: 'Stop gift link',
			description: 'Stops the link of an unredeemed gift.',
			responseSchema: GiftCodeMetadataResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Users',
		}),
		Validator('param', GiftCodeParam),
		async (ctx) => {
			const {code} = ctx.req.valid('param');
			const stripeService = ctx.get('stripeService');
			const gift = await stripeService.giftSharing.stopLink(ctx.get('user').id, code);
			return ctx.json(
				await mapGiftCodeToMetadataResponse({
					giftCode: gift,
					userCacheService: ctx.get('userCacheService'),
					requestCache: ctx.get('requestCache'),
					findClaimGuild: (guildId) => stripeService.giftSharing.findClaimGuild(guildId),
				}),
			);
		},
	);
	app.post(
		'/users/@me/gifts/links',
		GiftRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.GIFT_BULK_LINK),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'create_user_gift_links',
			summary: 'Create gift links in bulk',
			description: 'Creates links for up to 99 gifts at once.',
			responseSchema: CreateGiftLinksResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Users',
		}),
		Validator('json', CreateGiftLinksRequest),
		async (ctx) => {
			const body = ctx.req.valid('json');
			const stripeService = ctx.get('stripeService');
			const result = await stripeService.giftSharing.createLinks(ctx.get('user').id, {
				length:
					body.duration_type !== undefined && body.duration_quantity !== undefined
						? {durationType: body.duration_type, durationQuantity: body.duration_quantity}
						: null,
				codes: body.codes ?? null,
				count: body.count ?? body.codes?.length ?? 0,
				rules: {
					recipientUserId: body.recipient_user_id == null ? null : createUserID(body.recipient_user_id),
					guildId: body.guild_id == null ? null : createGuildID(body.guild_id),
					nonPremiumOnly: body.non_premium_only ?? false,
				},
				expiresInSeconds: body.expires_in ?? null,
				idempotencyKey: body.idempotency_key ?? null,
			});
			const claimGuilds = new Map<GuildID, ReturnType<typeof stripeService.giftSharing.findClaimGuild>>();
			const findClaimGuild = (guildId: GuildID) => {
				let guild = claimGuilds.get(guildId);
				if (!guild) {
					guild = stripeService.giftSharing.findClaimGuild(guildId);
					claimGuilds.set(guildId, guild);
				}
				return guild;
			};
			const gifts = await Promise.all(
				result.gifts.map((gift) =>
					mapGiftCodeToMetadataResponse({
						giftCode: gift,
						userCacheService: ctx.get('userCacheService'),
						requestCache: ctx.get('requestCache'),
						findClaimGuild,
					}),
				),
			);
			return ctx.json({requested: result.requested, gifts});
		},
	);
	app.get(
		'/premium/price-ids',
		BillingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_PRICE_IDS),
		Validator('query', PriceIdsQueryRequest),
		OpenAPI({
			operationId: 'get_price_ids',
			summary: 'Get Stripe price IDs',
			description: 'Returns the Stripe price IDs for premium based on location.',
			responseSchema: PriceIdsResponse,
			statusCode: 200,
			security: [],
			tags: 'Premium',
		}),
		async (ctx) => {
			const {country_code, distribution} = ctx.req.valid('query');
			const geoipCountryCode = await getPurchaseGeoipCountryCode(ctx.req.raw);
			const priceIds = await ctx
				.get('stripeService')
				.checkout.getPriceIds(geoipCountryCode ?? country_code, distribution);
			return ctx.json(priceIds);
		},
	);
	app.get(
		'/premium/current-subscription-price',
		StripeServicingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_CURRENT_SUBSCRIPTION_PRICE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'get_current_subscription_price',
			summary: 'Get current subscription price',
			description: 'Returns the price the current user pays for their subscription.',
			responseSchema: CurrentSubscriptionPriceResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const price = await ctx.get('stripeService').subscriptions.getCurrentSubscriptionPrice(userId);
			return ctx.json(price);
		},
	);
	app.post(
		'/premium/customer-portal',
		StripeServicingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_CUSTOMER_PORTAL),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'create_customer_portal',
			summary: 'Create customer portal',
			description: 'Creates a Stripe customer portal session for managing the subscription.',
			responseSchema: UrlResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const url = await ctx.get('stripeService').checkout.createCustomerPortalSession(userId);
			return ctx.json({url});
		},
	);
	app.post(
		'/premium/grace/end',
		StripeServicingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_PREMIUM_GRACE_END),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'end_premium_grace_period',
			summary: 'End premium grace period now',
			description: 'Ends the grace period after cancellation and removes premium right away.',
			responseSchema: SuccessResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			await ctx.get('stripeService').premium.endGracePeriod(userId);
			return ctx.json({success: true as const});
		},
	);
	app.post(
		'/premium/cancel-subscription',
		StripeServicingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_SUBSCRIPTION_CANCEL),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'cancel_subscription',
			summary: 'Cancel subscription',
			description: 'Cancels the premium subscription at the end of the billing period.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			await ctx.get('stripeService').subscriptions.cancelSubscriptionAtPeriodEnd(userId, 'customer_request');
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/premium/reactivate-subscription',
		StripeServicingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_SUBSCRIPTION_REACTIVATE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'reactivate_subscription',
			summary: 'Reactivate subscription',
			description: 'Reactivates a cancelled premium subscription.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			await ctx.get('stripeService').subscriptions.reactivateSubscription(userId);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/premium/change-subscription',
		StripeServicingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_SUBSCRIPTION_CHANGE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'change_subscription_billing_cycle',
			summary: 'Change subscription billing cycle',
			description: 'Switches the subscription between monthly and yearly billing.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
		Validator('json', ChangeSubscriptionRequest),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const {billing_cycle, effective_at} = ctx.req.valid('json');
			await ctx.get('stripeService').subscriptions.changeBillingCycle(userId, billing_cycle, effective_at);
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/premium/switch-to-list-price',
		HostedOnlyRoute,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_SUBSCRIPTION_CHANGE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'switch_subscription_to_list_price',
			summary: 'Switch subscription to the current list price',
			description: 'Moves a grandfathered subscription to the current list price from the next billing period.',
			responseSchema: SwitchToListPriceResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const result = await ctx.get('stripeService').subscriptions.switchToCurrentListPrice(userId);
			return ctx.json(result);
		},
	);
	app.post(
		'/premium/cancel-pending-subscription-change',
		StripeServicingRouteAvailable,
		RateLimitMiddleware(RateLimitConfigs.STRIPE_SUBSCRIPTION_CHANGE),
		LoginRequired,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'cancel_pending_subscription_change',
			summary: 'Cancel pending subscription billing cycle change',
			description: 'Cancels a pending billing cycle change.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			await ctx.get('stripeService').subscriptions.cancelPendingSubscriptionChange(userId);
			return ctx.body(null, 204);
		},
	);
}

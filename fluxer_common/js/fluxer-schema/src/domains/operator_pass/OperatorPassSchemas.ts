// SPDX-License-Identifier: AGPL-3.0-or-later

import {PurchaseBlockedReasons} from '@fluxer/constants/src/AccountTierConstants';
import type {ValueOf} from '@fluxer/constants/src/ValueOf';
import {
	countOperatorPassCertificateNameCharacters,
	OPERATOR_PASS_CERTIFICATE_NAME_MAX_CODE_UNITS,
	OPERATOR_PASS_CERTIFICATE_NAME_MAX_LENGTH,
	OPERATOR_PASS_WALL_NAME_MAX_LENGTH,
} from '@fluxer/schema/src/domains/operator_pass/OperatorPassNames';
import {OPERATOR_PASS_WALL_QUOTE_MAX_CODE_UNITS} from '@fluxer/schema/src/domains/operator_pass/OperatorPassWallQuote';
import {CnpjSchema} from '@fluxer/schema/src/domains/premium/Cnpj';
import {
	createNamedStringLiteralUnion,
	createStringType,
	SnowflakeStringType,
	SnowflakeType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {DiscriminatorType, UsernameType} from '@fluxer/schema/src/primitives/UserValidators';
import {z} from 'zod';

export {
	OPERATOR_PASS_CERTIFICATE_NAME_MAX_CODE_UNITS,
	OPERATOR_PASS_WALL_NAME_MAX_LENGTH,
	truncateOperatorPassCertificateName,
} from '@fluxer/schema/src/domains/operator_pass/OperatorPassNames';

export const OPERATOR_PASS_PHASES = ['early_bird', 'standard'] as const;

export type OperatorPassPhase = (typeof OPERATOR_PASS_PHASES)[number];

export const OperatorPassPhaseSchema = createNamedStringLiteralUnion([
	['early_bird', 'EARLY_BIRD'],
	['standard', 'STANDARD'],
]);

export const OPERATOR_PASS_CURRENCIES = [
	'USD',
	'EUR',
	'AUD',
	'BRL',
	'CAD',
	'DKK',
	'GBP',
	'INR',
	'ISK',
	'NOK',
	'PLN',
	'SEK',
	'TRY',
] as const;

export type OperatorPassCurrency = (typeof OPERATOR_PASS_CURRENCIES)[number];

export const OperatorPassCurrencySchema = z.enum(OPERATOR_PASS_CURRENCIES);

export const OPERATOR_PASS_SOURCES = ['purchase', 'transfer', 'visionary', 'admin'] as const;

export const OperatorPassHolderSourceSchema = createNamedStringLiteralUnion([
	['purchase', 'PURCHASE'],
	['transfer', 'TRANSFER'],
	['visionary', 'VISIONARY'],
	['admin', 'ADMIN'],
]);

const OperatorPassPurchaseBlockedReasons = {
	...PurchaseBlockedReasons,
	PURCHASE_DISABLED: 'purchase_disabled',
	PAYMENT_DISPUTE_OPEN: 'payment_dispute_open',
	EMAIL_UNDELIVERABLE: 'email_undeliverable',
	REMOVED: 'removed',
} as const;

export type OperatorPassPurchaseBlockedReason = ValueOf<typeof OperatorPassPurchaseBlockedReasons>;

export const OperatorPassPurchaseBlockedReasonSchema = createNamedStringLiteralUnion([
	[PurchaseBlockedReasons.EMAIL_UNVERIFIED, 'EMAIL_UNVERIFIED'],
	[PurchaseBlockedReasons.UNCLAIMED, 'UNCLAIMED'],
	[OperatorPassPurchaseBlockedReasons.PURCHASE_DISABLED, 'PURCHASE_DISABLED'],
	[OperatorPassPurchaseBlockedReasons.PAYMENT_DISPUTE_OPEN, 'PAYMENT_DISPUTE_OPEN'],
	[OperatorPassPurchaseBlockedReasons.EMAIL_UNDELIVERABLE, 'EMAIL_UNDELIVERABLE'],
	[OperatorPassPurchaseBlockedReasons.REMOVED, 'REMOVED'],
]);

export const OPERATOR_PASS_MAX_QUANTITY = 100;

export const OPERATOR_PASS_VISIONARY_BOX_VERSION = 'visionary-terms-2026-10-31';

export const OperatorPassCertificateNameType = z
	.string()
	.normalize('NFC')
	.trim()
	.min(1)
	.max(OPERATOR_PASS_CERTIFICATE_NAME_MAX_CODE_UNITS)
	.refine(
		(name) => countOperatorPassCertificateNameCharacters(name) <= OPERATOR_PASS_CERTIFICATE_NAME_MAX_LENGTH,
		'The name can have at most 48 characters',
	)
	.regex(/^[^\r\n]*$/u, 'The name cannot contain line breaks');

export const OperatorPassWallNameType = z
	.string()
	.trim()
	.min(1)
	.max(OPERATOR_PASS_WALL_NAME_MAX_LENGTH)
	.regex(/^[^\r\n]*$/u, 'The name cannot contain line breaks');

export const OperatorPassListingStatusSchema = createNamedStringLiteralUnion([
	['listed', 'LISTED'],
	['not_listed', 'NOT_LISTED'],
]);

const OperatorPassCountryCode = createStringType(2, 2);

export const OperatorPassStateQuery = z.object({
	country_code: OperatorPassCountryCode.optional(),
});

export type OperatorPassStateQuery = z.infer<typeof OperatorPassStateQuery>;

export const OperatorPassHolderResponse = z.object({
	since: z.iso.datetime(),
	source: OperatorPassHolderSourceSchema,
	count: z.number().int(),
	recognition_count: z.number().int().min(0).optional(),
	wall_chosen: z.boolean(),
});

export const OperatorPassWithdrawalRuleResponse = z.object({
	country: z.string(),
	days: z.number().int(),
});

export type OperatorPassWithdrawalRuleResponse = z.infer<typeof OperatorPassWithdrawalRuleResponse>;

export type OperatorPassHolderResponse = z.infer<typeof OperatorPassHolderResponse>;

export const OperatorPassStateResponse = z.object({
	phase: OperatorPassPhaseSchema,
	now: z.iso.datetime(),
	currency: OperatorPassCurrencySchema,
	price_minor: z.number().int(),
	max_quantity: z.number().int(),
	withdrawal_rule: OperatorPassWithdrawalRuleResponse.nullable(),
	quote: z.string(),
	holder: OperatorPassHolderResponse.nullable(),
	purchase_blocked_reason: OperatorPassPurchaseBlockedReasonSchema.nullable(),
	seller_phone: z.string().nullish(),
});

export type OperatorPassStateResponse = z.infer<typeof OperatorPassStateResponse>;

export const OperatorPassCheckoutRequest = z.object({
	quantity: z.number().int().min(1).max(OPERATOR_PASS_MAX_QUANTITY).default(1),
	country_code: OperatorPassCountryCode.optional(),
	quote: z.string().max(2048).optional(),
	delivery_consent: z.boolean().optional(),
	certificate_names: z.array(OperatorPassCertificateNameType).max(OPERATOR_PASS_MAX_QUANTITY).optional(),
	wall_name: OperatorPassWallNameType.nullish(),
	wall_opt_out: z.boolean().optional(),
	labs_greeting: z.boolean().optional(),
	consent_locale: z.string().max(16).optional(),
	age_confirmed: z.boolean().optional(),
	is_business: z.boolean().optional(),
	cnpj: CnpjSchema.optional(),
});

export type OperatorPassCheckoutRequest = z.infer<typeof OperatorPassCheckoutRequest>;

export const OperatorPassCheckoutResponse = z.object({
	url: z.url(),
	session_id: z.string(),
	expires_at: z.iso.datetime(),
});

export type OperatorPassCheckoutResponse = z.infer<typeof OperatorPassCheckoutResponse>;

export const OperatorPassPriceChangedErrorData = z.object({
	phase: OperatorPassPhaseSchema,
	currency: OperatorPassCurrencySchema,
	price_minor: z.number().int(),
	quote: z.string(),
});

export type OperatorPassPriceChangedErrorData = z.infer<typeof OperatorPassPriceChangedErrorData>;

export const OperatorPassPurchaseStatusSchema = createNamedStringLiteralUnion([
	['pending', 'PENDING'],
	['completed', 'COMPLETED'],
	['withdrawn', 'WITHDRAWN'],
	['refunded', 'REFUNDED'],
	['disputed', 'DISPUTED'],
	['dispute_lost', 'DISPUTE_LOST'],
	['duplicate_refunded', 'DUPLICATE_REFUNDED'],
]);

export const OperatorPassPurchaseResponse = z.object({
	id: z.string(),
	status: OperatorPassPurchaseStatusSchema,
	order_number: z.string().nullable(),
	quantity: z.number().int(),
	amount_minor: z.number().int(),
	currency: OperatorPassCurrencySchema,
	purchased_at: z.iso.datetime().nullable(),
	delivered_at: z.iso.datetime().nullable(),
	waiver_consent_at: z.iso.datetime().nullable(),
	withdrawal_country: z.string().nullable(),
	withdrawal_ends_at: z.iso.datetime().nullable(),
	withdrawal_ends_on: z.iso.date().nullable().optional(),
	certificate_available: z.boolean(),
	withdrawn_at: z.iso.datetime().nullable(),
	pages: z.array(
		z.object({
			pass_id: z.string(),
			name: z.string(),
			certificate_url: z.string().nullable(),
		}),
	),
	can_withdraw: z.boolean(),
	refundable_minor: z.number().int(),
	certificate_emailed: z.boolean(),
	refusal_reason: z.enum(['removed', 'names_missing', 'email_undeliverable']).nullable(),
});

export type OperatorPassPurchaseResponse = z.infer<typeof OperatorPassPurchaseResponse>;

export const OperatorPassCertificateTokenParam = z.object({
	token: z.string().regex(/^[A-Za-z0-9_-]{22}$/),
});

export type OperatorPassCertificateTokenParam = z.infer<typeof OperatorPassCertificateTokenParam>;

export const OperatorPassCertificateFileResponse = z.file();

export const OperatorPassCertificateStatusSchema = createNamedStringLiteralUnion([
	['valid', 'VALID'],
	['cancelled', 'CANCELLED'],
]);

export const OperatorPassCertificateSourceSchema = createNamedStringLiteralUnion([
	['purchase', 'PURCHASE'],
	['visionary', 'VISIONARY'],
]);

export const OperatorPassCertificateResponse = z.object({
	number: z.number().int(),
	status: OperatorPassCertificateStatusSchema,
	name: z.string().nullable(),
	source: OperatorPassCertificateSourceSchema,
	paid_at: z.iso.datetime(),
	issued_at: z.iso.datetime().nullable(),
});

export type OperatorPassCertificateResponse = z.infer<typeof OperatorPassCertificateResponse>;

export const OperatorPassCertificateLinkResponse = z.object({
	certificate_url: z.string(),
});

export type OperatorPassCertificateLinkResponse = z.infer<typeof OperatorPassCertificateLinkResponse>;

export const OperatorPassPurchaseListResponse = z.array(OperatorPassPurchaseResponse);

export type OperatorPassPurchaseListResponse = z.infer<typeof OperatorPassPurchaseListResponse>;

export const OperatorPassPurchaseIdParam = z.object({
	purchase_id: z.string().trim().min(1).max(256),
});

export type OperatorPassPurchaseIdParam = z.infer<typeof OperatorPassPurchaseIdParam>;

export const OperatorPassPurchaseListQuery = z.object({
	session_id: z.string().trim().min(1).max(256).optional(),
});

export type OperatorPassPurchaseListQuery = z.infer<typeof OperatorPassPurchaseListQuery>;

export const OperatorPassWithdrawRequest = z.object({
	name: z.string().trim().min(1).max(200),
});

export type OperatorPassWithdrawRequest = z.infer<typeof OperatorPassWithdrawRequest>;

export const OperatorPassUnitStatusSchema = createNamedStringLiteralUnion([
	['held', 'HELD'],
	['withdrawn', 'WITHDRAWN'],
	['revoked', 'REVOKED'],
]);

export const OperatorPassOfferStatusSchema = createNamedStringLiteralUnion([
	['pending', 'PENDING'],
	['accepted', 'ACCEPTED'],
	['completed', 'COMPLETED'],
	['declined', 'DECLINED'],
	['withdrawn', 'WITHDRAWN'],
	['cancelled', 'CANCELLED'],
]);

export const OperatorPassOfferUserResponse = z.object({
	id: SnowflakeStringType,
	username: z.string(),
	global_name: z.string().nullable(),
	avatar: z.string().nullable(),
});

export const OperatorPassOfferResponse = z.object({
	id: z.string(),
	pass_id: z.string(),
	status: OperatorPassOfferStatusSchema,
	sender: OperatorPassOfferUserResponse.nullable(),
	recipient: OperatorPassOfferUserResponse.nullable(),
	created_at: z.iso.datetime(),
	accepted_at: z.iso.datetime().nullable(),
	ended_at: z.iso.datetime().nullable(),
});

export type OperatorPassOfferResponse = z.infer<typeof OperatorPassOfferResponse>;

export const OperatorPassUnitResponse = z.object({
	id: z.string(),
	source: z.enum(OPERATOR_PASS_SOURCES),
	status: OperatorPassUnitStatusSchema,
	purchase_id: z.string().nullable(),
	delivered_at: z.iso.datetime(),
	purchased_at: z.iso.datetime().nullable().optional(),
	paused: z.boolean(),
	can_pass_on: z.boolean(),
	can_withdraw: z.boolean(),
	withdrawal_ends_at: z.iso.datetime().nullable(),
	withdrawal_ends_on: z.iso.date().nullable().optional(),
	offer: OperatorPassOfferResponse.nullable(),
	received_from: OperatorPassOfferUserResponse.nullable().optional(),
	certificate_number: z.number().int().nullable(),
});

export type OperatorPassUnitResponse = z.infer<typeof OperatorPassUnitResponse>;

export const OperatorPassVisionaryStateSchema = createNamedStringLiteralUnion([
	['available', 'AVAILABLE'],
	['on', 'ON'],
	['ended', 'ENDED'],
	['unavailable', 'UNAVAILABLE'],
]);

export const OperatorPassVisionaryUnavailableReasonSchema = z.literal('removed');

export const OperatorPassVisionaryResponse = z.object({
	state: OperatorPassVisionaryStateSchema,
	reason: OperatorPassVisionaryUnavailableReasonSchema.nullable(),
	since: z.iso.datetime(),
	pass_id: z.string().nullable(),
	certificate_number: z.number().int().nullable(),
	certificate_url: z.string().nullable(),
	labs_member: z.boolean(),
	terms_version: z.string(),
});

export type OperatorPassVisionaryResponse = z.infer<typeof OperatorPassVisionaryResponse>;

export const OperatorPassVisionaryTurnOnRequest = z.object({
	certificate_name: OperatorPassCertificateNameType,
	show_badge: z.boolean(),
	wall: z
		.discriminatedUnion('opted_out', [
			z.object({opted_out: z.literal(true)}),
			z.object({opted_out: z.literal(false), name: OperatorPassWallNameType}),
		])
		.optional(),
	labs_greeting: z.boolean().optional(),
	terms_accepted: z.boolean(),
	age_confirmed: z.boolean(),
	terms_version: z.string().max(64),
	box_text_version: z.string().max(64),
	consent_locale: z.string().max(16).optional(),
});

export type OperatorPassVisionaryTurnOnRequest = z.infer<typeof OperatorPassVisionaryTurnOnRequest>;

export const OperatorPassLabsResponse = z.object({
	greeting: z.boolean(),
	show_operators: z.boolean(),
	greeted: z.boolean(),
	left: z.boolean(),
	member: z.boolean(),
	guild_id: SnowflakeStringType.nullable(),
	operators_channel_id: SnowflakeStringType.nullable(),
});

export type OperatorPassLabsResponse = z.infer<typeof OperatorPassLabsResponse>;

export const OperatorPassLabsJoinResponse = z.object({
	status: z.enum(['joined', 'left', 'banned', 'unavailable']),
	guild_id: SnowflakeStringType.nullable(),
	operators_channel_id: SnowflakeStringType.nullable(),
});

export type OperatorPassLabsJoinResponse = z.infer<typeof OperatorPassLabsJoinResponse>;

export const OperatorPassLabsGreetingRequest = z.object({
	greeting: z.boolean(),
});

export type OperatorPassLabsGreetingRequest = z.infer<typeof OperatorPassLabsGreetingRequest>;

export const OperatorPassLabsOperatorsRequest = z.object({
	show_operators: z.boolean(),
});

export type OperatorPassLabsOperatorsRequest = z.infer<typeof OperatorPassLabsOperatorsRequest>;

export const OperatorPassPassesResponse = z.object({
	count: z.number().int(),
	recognition_count: z.number().int().min(0).optional(),
	passes: z.array(OperatorPassUnitResponse),
	incoming_offers: z.array(OperatorPassOfferResponse),
	outgoing_offers: z.array(OperatorPassOfferResponse),
	passed_on: z.array(OperatorPassOfferResponse).optional(),
	visionary: OperatorPassVisionaryResponse.optional(),
	labs: OperatorPassLabsResponse,
});

export type OperatorPassPassesResponse = z.infer<typeof OperatorPassPassesResponse>;

export const OperatorPassPassIdParam = z.object({
	pass_id: z.string().trim().min(1).max(256),
});

export type OperatorPassPassIdParam = z.infer<typeof OperatorPassPassIdParam>;

export const OperatorPassOfferIdParam = z.object({
	offer_id: z.string().trim().min(1).max(64),
});

export type OperatorPassOfferIdParam = z.infer<typeof OperatorPassOfferIdParam>;

export const OperatorPassOfferCreateRequest = z.object({
	recipient_id: SnowflakeType.optional(),
	username: UsernameType.optional(),
	discriminator: DiscriminatorType.optional(),
	confirm_last_pass: z.boolean().optional(),
});

export type OperatorPassOfferCreateRequest = z.infer<typeof OperatorPassOfferCreateRequest>;

export const OperatorPassOfferAcceptRequest = z.object({
	accept_terms: z.boolean(),
	wall_name: OperatorPassWallNameType.nullish(),
	wall_opt_out: z.boolean().optional(),
	labs_greeting: z.boolean().optional(),
});

export type OperatorPassOfferAcceptRequest = z.infer<typeof OperatorPassOfferAcceptRequest>;

export const OperatorPassWallDisplayStateSchema = createNamedStringLiteralUnion([
	['live', 'LIVE'],
	['fallback', 'FALLBACK'],
	['hidden', 'HIDDEN'],
	['removed', 'REMOVED'],
]);

export const OperatorPassListingResponse = z.object({
	wall_name: z.string().nullable(),
	wall_quote: z.string().nullable(),
	wall_opt_out: z.boolean(),
	keep_as_is: z.boolean(),
	release_list_opt_in: z.boolean(),
	status: OperatorPassListingStatusSchema,
	display_state: OperatorPassWallDisplayStateSchema.nullable(),
	shown_name: z.string().nullable(),
	shown_avatar_url: z.url().nullable(),
	listed_at: z.iso.datetime().nullable(),
	release_year: z.number().int().nullable(),
	has_wall: z.boolean(),
	pass_count: z.number().int(),
});

export type OperatorPassListingResponse = z.infer<typeof OperatorPassListingResponse>;

export const OperatorPassListingUpdateRequest = z.object({
	wall_name: OperatorPassWallNameType.nullish(),
	wall_opt_out: z.boolean(),
	wall_quote: z.string().max(OPERATOR_PASS_WALL_QUOTE_MAX_CODE_UNITS).nullish(),
	keep_as_is: z.boolean().optional(),
	release_list_opt_in: z.boolean().optional(),
});

export type OperatorPassListingUpdateRequest = z.infer<typeof OperatorPassListingUpdateRequest>;

export const OperatorPassWallOperatorResponse = z.object({
	id: z.string(),
	name: z.string(),
	avatar: z.string().nullable(),
	avatar_url: z.url().nullable(),
	count: z.number().int().optional(),
	tier: z.number().int(),
	business: z.literal(true).optional(),
	quote: z.string().optional(),
});

export const OperatorPassWallResponse = z.object({
	version: z.number().int(),
	operators: z.array(OperatorPassWallOperatorResponse),
});

export type OperatorPassWallResponse = z.infer<typeof OperatorPassWallResponse>;

export const OperatorPassReleaseResponse = z.object({
	year: z.number().int(),
	tag: z.string(),
	released_at: z.iso.datetime(),
	names: z.array(z.string()),
});

export type OperatorPassReleaseResponse = z.infer<typeof OperatorPassReleaseResponse>;

export const OperatorPassLatestReleaseResponse = z.object({
	release: OperatorPassReleaseResponse.nullable(),
});

export type OperatorPassLatestReleaseResponse = z.infer<typeof OperatorPassLatestReleaseResponse>;

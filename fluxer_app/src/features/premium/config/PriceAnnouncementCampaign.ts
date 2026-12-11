// SPDX-License-Identifier: AGPL-3.0-or-later

import {isCountryCode} from '@fluxer/constants/src/CountryCodes';
import {Locales} from '@fluxer/constants/src/Locales';
import {getRegionDisplayName} from '@fluxer/geo_utils/src/RegionFormatting';
import type {PremiumStateResponse} from '@fluxer/schema/src/domains/premium/PremiumSchemas';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const PRICE_ANNOUNCEMENT_MESSAGE_DESCRIPTOR = msg({
	message:
		'We lowered the price of {premiumProductName} in {country}. It is now {monthlyPrice} a month or {yearlyPrice} a year.',
	comment:
		"Nagbar body announcing a price cut to people in one country who do not have a paid subscription. {premiumProductName} is the short paid product name. {country} is a country name already localized by code in the reader's language, so never translate it or write a country into the translation. The name comes in its basic form, so if your language changes country names after a word like in, phrase the sentence so the name can stay as it is. {monthlyPrice} and {yearlyPrice} are currency amounts already formatted and localized by code, so never write an amount into the translation. Keep the tone calm and plain.",
});
const LEGACY_PRICE_OPT_IN_MONTHLY_MESSAGE_DESCRIPTOR = msg({
	message:
		'{premiumProductName} costs less now. Switch from {currentPrice} to {newPrice} a month starting {effectiveDate}, and nothing is charged today.',
	comment:
		'Nagbar body shown to monthly subscribers who are still billed the older, higher price after a price cut. {premiumProductName} is the short paid product name. {currentPrice} and {newPrice} are monthly currency amounts already formatted and localized by code, and {effectiveDate} is a date already formatted and localized by code; never write an amount or a date into the translation. Keep the tone calm and plain.',
});
const LEGACY_PRICE_OPT_IN_YEARLY_MESSAGE_DESCRIPTOR = msg({
	message:
		'{premiumProductName} costs less now. Switch from {currentPrice} to {newPrice} a year starting {effectiveDate}, and nothing is charged today.',
	comment:
		'Nagbar body shown to yearly subscribers who are still billed the older, higher price after a price cut. {premiumProductName} is the short paid product name. {currentPrice} and {newPrice} are yearly currency amounts already formatted and localized by code, and {effectiveDate} is a date already formatted and localized by code; never write an amount or a date into the translation. Keep the tone calm and plain.',
});

interface PriceAnnouncementCampaign {
	readonly id: string;
	readonly announcementMessage: MessageDescriptor;
	readonly optInMonthlyMessage: MessageDescriptor;
	readonly optInYearlyMessage: MessageDescriptor;
}

export interface ResolvedPriceAnnouncementCampaign {
	readonly campaign: PriceAnnouncementCampaign;
	readonly country: string;
	readonly currency: string;
	readonly monthlyAmountMinor: number;
	readonly yearlyAmountMinor: number;
}

export function resolvePriceAnnouncementCampaign(
	premiumState: PremiumStateResponse | null,
): ResolvedPriceAnnouncementCampaign | null {
	if (premiumState == null) return null;
	if (premiumState.effective.self_hosted || premiumState.effective.premium_purchase_disabled) return null;
	const announcement = premiumState.pricing.announcement;
	if (
		announcement == null ||
		!isCountryCode(announcement.country) ||
		premiumState.pricing.country_code !== announcement.country
	) {
		return null;
	}
	const campaign: PriceAnnouncementCampaign = {
		id: announcement.id,
		announcementMessage: PRICE_ANNOUNCEMENT_MESSAGE_DESCRIPTOR,
		optInMonthlyMessage: LEGACY_PRICE_OPT_IN_MONTHLY_MESSAGE_DESCRIPTOR,
		optInYearlyMessage: LEGACY_PRICE_OPT_IN_YEARLY_MESSAGE_DESCRIPTOR,
	};
	const localized = premiumState.pricing.localized;
	if (localized == null || localized.currency !== announcement.currency) return null;
	const monthlyAmountMinor = localized.monthly_amount_minor;
	const yearlyAmountMinor = localized.yearly_amount_minor;
	if (monthlyAmountMinor == null || yearlyAmountMinor == null) return null;
	if (
		monthlyAmountMinor > announcement.monthly_ceiling_minor ||
		yearlyAmountMinor > announcement.yearly_ceiling_minor
	) {
		return null;
	}
	return {
		campaign,
		country: announcement.country,
		currency: announcement.currency,
		monthlyAmountMinor,
		yearlyAmountMinor,
	};
}

const LOCALES_SHOWING_ENGLISH_TEXT: ReadonlySet<string> = new Set([Locales.TOK]);

export function resolvePriceAnnouncementLocale(locale: string): string {
	if (LOCALES_SHOWING_ENGLISH_TEXT.has(locale)) return Locales.EN_US;
	try {
		return Intl.DisplayNames.supportedLocalesOf(Intl.NumberFormat.supportedLocalesOf(locale))[0] ?? Locales.EN_US;
	} catch (error) {
		if (error instanceof RangeError) return Locales.EN_US;
		throw error;
	}
}

export function formatPriceAnnouncementCountry(country: string, locale: string): string | null {
	return getRegionDisplayName(country, {locale}) ?? null;
}

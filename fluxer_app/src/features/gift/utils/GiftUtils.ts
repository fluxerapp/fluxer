// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import type {Gift, GiftClaimRules, GiftDurationType} from '@app/features/gift/commands/GiftCommands';
import {
	GIFT_COMMUNITY_MEMBERS_ONLY_DESCRIPTOR,
	GIFT_COMMUNITY_MEMBERS_ONLY_UNKNOWN_DESCRIPTOR,
	GIFT_FOR_ANYONE_DESCRIPTOR,
	GIFT_FOR_COMMUNITY_MEMBERS_DESCRIPTOR,
	GIFT_FOR_SOMEONE_ELSE_DESCRIPTOR,
	GIFT_FOR_USER_DESCRIPTOR,
	GIFT_LINK_EXPIRED_DESCRIPTOR,
	GIFT_LINK_EXPIRED_SHORT_DESCRIPTOR,
	GIFT_LINK_EXPIRES_DESCRIPTOR,
	GIFT_NON_PREMIUM_ONLY_DESCRIPTOR,
	GIFT_ONLY_WITHOUT_PREMIUM_DESCRIPTOR,
} from '@app/features/gift/utils/GiftMessageDescriptors';
import Guilds from '@app/features/guild/state/Guilds';
import {getPremiumProductName} from '@app/features/premium/utils/PremiumUtils';
import {getRelativeTimeFormat} from '@app/features/ui/utils/RelativeDayLabels';
import type {User} from '@app/features/user/models/User';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {MS_PER_DAY, MS_PER_HOUR, MS_PER_MINUTE} from '@fluxer/date_utils/src/DateConstants';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const VISIONARY_LIFETIME_DESCRIPTOR = msg({
	message: 'Visionary (lifetime {premiumProductName})',
	comment: 'Gift duration label for a lifetime Visionary benefit that includes the premium product name.',
});
const OTHER_OF_DESCRIPTOR = msg({
	message: '{durationQuantity, plural, one {# day} other {# days}} of {premiumProductName}',
	comment: 'Gift duration label. PREMIUM_PRODUCT_NAME is the paid plan name.',
});
const OTHER_OF_2_DESCRIPTOR = msg({
	message: '{durationQuantity, plural, one {# week} other {# weeks}} of {premiumProductName}',
	comment: 'Gift duration label. PREMIUM_PRODUCT_NAME is the paid plan name.',
});
const OTHER_OF_3_DESCRIPTOR = msg({
	message: '{durationQuantity, plural, one {# month} other {# months}} of {premiumProductName}',
	comment: 'Gift duration label. PREMIUM_PRODUCT_NAME is the paid plan name.',
});
const OTHER_OF_4_DESCRIPTOR = msg({
	message: '{durationQuantity, plural, one {# year} other {# years}} of {premiumProductName}',
	comment: 'Gift duration label. PREMIUM_PRODUCT_NAME is the paid plan name.',
});
const LIFETIME_DESCRIPTOR = msg({
	message: 'Lifetime {premiumProductName}',
	comment: 'Gift duration label for a lifetime premium gift.',
});

const LENGTH_DAYS_DESCRIPTOR = msg({
	message: '{durationQuantity, plural, one {# day} other {# days}}',
	comment: 'Short gift length in the gift list, where every gift is Plutonium.',
});
const LENGTH_WEEKS_DESCRIPTOR = msg({
	message: '{durationQuantity, plural, one {# week} other {# weeks}}',
	comment: 'Short gift length in the gift list, where every gift is Plutonium.',
});
const LENGTH_MONTHS_DESCRIPTOR = msg({
	message: '{durationQuantity, plural, one {# month} other {# months}}',
	comment: 'Short gift length in the gift list, where every gift is Plutonium.',
});
const LENGTH_YEARS_DESCRIPTOR = msg({
	message: '{durationQuantity, plural, one {# year} other {# years}}',
	comment: 'Short gift length in the gift list, where every gift is Plutonium.',
});

interface GiftDurationTextConfig {
	lifetime: string;
	days: (durationQuantity: number) => string;
	weeks: (durationQuantity: number) => string;
	months: (durationQuantity: number) => string;
	years: (durationQuantity: number) => string;
}

interface GiftDurationPayload {
	duration_type: GiftDurationType;
	duration_quantity: number;
}

function resolveGiftDuration(gift: Gift | GiftDurationPayload): {
	durationType: GiftDurationType;
	durationQuantity: number;
} {
	return {
		durationType: gift.duration_type,
		durationQuantity: gift.duration_quantity,
	};
}

function formatGiftDurationText(
	durationType: GiftDurationType,
	durationQuantity: number,
	config: GiftDurationTextConfig,
): string {
	if (durationQuantity === 0) {
		return config.lifetime;
	}
	switch (durationType) {
		case 'days':
			return config.days(durationQuantity);
		case 'weeks':
			return config.weeks(durationQuantity);
		case 'months':
			return config.months(durationQuantity);
		case 'years':
			return config.years(durationQuantity);
		default:
			throw new Error('Unsupported gift duration type');
	}
}

function getDurationConfig(i18n: I18n, lifetimeDescriptor: MessageDescriptor): GiftDurationTextConfig {
	return {
		lifetime: i18n._(lifetimeDescriptor, {premiumProductName: getPremiumProductName()}),
		days: (durationQuantity: number) =>
			i18n._(OTHER_OF_DESCRIPTOR, {durationQuantity, premiumProductName: getPremiumProductName()}),
		weeks: (durationQuantity: number) =>
			i18n._(OTHER_OF_2_DESCRIPTOR, {durationQuantity, premiumProductName: getPremiumProductName()}),
		months: (durationQuantity: number) =>
			i18n._(OTHER_OF_3_DESCRIPTOR, {durationQuantity, premiumProductName: getPremiumProductName()}),
		years: (durationQuantity: number) =>
			i18n._(OTHER_OF_4_DESCRIPTOR, {durationQuantity, premiumProductName: getPremiumProductName()}),
	};
}

export function getGiftDurationText(i18n: I18n, gift: Gift | GiftDurationPayload): string {
	const duration = resolveGiftDuration(gift);
	return formatGiftDurationText(
		duration.durationType,
		duration.durationQuantity,
		getDurationConfig(i18n, RuntimeConfig.isSelfHosted() ? LIFETIME_DESCRIPTOR : VISIONARY_LIFETIME_DESCRIPTOR),
	);
}

export function getGiftLengthText(i18n: I18n, gift: Gift | GiftDurationPayload): string {
	const duration = resolveGiftDuration(gift);
	return formatGiftDurationText(duration.durationType, duration.durationQuantity, {
		...getDurationConfig(i18n, RuntimeConfig.isSelfHosted() ? LIFETIME_DESCRIPTOR : VISIONARY_LIFETIME_DESCRIPTOR),
		days: (durationQuantity) => i18n._(LENGTH_DAYS_DESCRIPTOR, {durationQuantity}),
		weeks: (durationQuantity) => i18n._(LENGTH_WEEKS_DESCRIPTOR, {durationQuantity}),
		months: (durationQuantity) => i18n._(LENGTH_MONTHS_DESCRIPTOR, {durationQuantity}),
		years: (durationQuantity) => i18n._(LENGTH_YEARS_DESCRIPTOR, {durationQuantity}),
	});
}

export function getPremiumGiftDurationText(i18n: I18n, gift: Gift | GiftDurationPayload): string {
	const duration = resolveGiftDuration(gift);
	return formatGiftDurationText(
		duration.durationType,
		duration.durationQuantity,
		getDurationConfig(i18n, LIFETIME_DESCRIPTOR),
	);
}

export function extractGiftCode(input: string): string {
	const trimmed = input.trim();
	const lastSlashIndex = trimmed.lastIndexOf('/');
	if (lastSlashIndex === -1) {
		return trimmed;
	}
	return trimmed.slice(lastSlashIndex + 1);
}

export function giftShareUrl(shareCode: string): string {
	return `${RuntimeConfig.giftEndpoint}/${shareCode}`;
}

export function giftDurationKey(gift: GiftDurationPayload): string {
	return `${gift.duration_type}:${gift.duration_quantity}`;
}

export function giftCommunityName(rules: GiftClaimRules): string | null {
	if (!rules.guild) return null;
	return Guilds.getGuild(rules.guild.id)?.name ?? rules.guild.name;
}

export function getGiftClaimErrorText(i18n: I18n, code: string | undefined, gift: Gift | null): string | null {
	switch (code) {
		case APIErrorCodes.GIFT_LINK_EXPIRED:
			return i18n._(GIFT_LINK_EXPIRED_DESCRIPTOR);
		case APIErrorCodes.GIFT_CODE_RECIPIENT_ONLY:
			return i18n._(GIFT_FOR_SOMEONE_ELSE_DESCRIPTOR);
		case APIErrorCodes.GIFT_CODE_COMMUNITY_MEMBERS_ONLY: {
			const communityName = gift ? giftCommunityName(gift.rules) : null;
			return communityName
				? i18n._(GIFT_COMMUNITY_MEMBERS_ONLY_DESCRIPTOR, {communityName})
				: i18n._(GIFT_COMMUNITY_MEMBERS_ONLY_UNKNOWN_DESCRIPTOR);
		}
		case APIErrorCodes.GIFT_CODE_NON_PREMIUM_ONLY:
			return i18n._(GIFT_NON_PREMIUM_ONLY_DESCRIPTOR, {premiumProductName: getPremiumProductName()});
		default:
			return null;
	}
}

export type GiftClaimStatus =
	| {kind: 'claimable'}
	| {kind: 'sender'}
	| {kind: 'blocked'; reason: string; short: string; expired: boolean};

export function getGiftClaimStatus(i18n: I18n, gift: Gift, viewer: User | null | undefined): GiftClaimStatus {
	if (viewer && gift.created_by?.id === viewer.id) return {kind: 'sender'};
	if (gift.expired) {
		return {
			kind: 'blocked',
			reason: i18n._(GIFT_LINK_EXPIRED_DESCRIPTOR),
			short: i18n._(GIFT_LINK_EXPIRED_SHORT_DESCRIPTOR),
			expired: true,
		};
	}
	const {rules} = gift;
	if (rules.recipient && rules.recipient.id !== viewer?.id) {
		return {
			kind: 'blocked',
			reason: i18n._(GIFT_FOR_SOMEONE_ELSE_DESCRIPTOR),
			short: i18n._(GIFT_FOR_USER_DESCRIPTOR, {userTag: NicknameUtils.getDisplayName(rules.recipient)}),
			expired: false,
		};
	}
	if (rules.guild && Guilds.getGuild(rules.guild.id) === undefined) {
		return {
			kind: 'blocked',
			reason: i18n._(GIFT_COMMUNITY_MEMBERS_ONLY_DESCRIPTOR, {communityName: rules.guild.name}),
			short: i18n._(GIFT_FOR_COMMUNITY_MEMBERS_DESCRIPTOR, {communityName: rules.guild.name}),
			expired: false,
		};
	}
	if (rules.non_premium_only && viewer?.hasPremiumEntitlement()) {
		const premiumProductName = getPremiumProductName();
		return {
			kind: 'blocked',
			reason: i18n._(GIFT_NON_PREMIUM_ONLY_DESCRIPTOR, {premiumProductName}),
			short: i18n._(GIFT_ONLY_WITHOUT_PREMIUM_DESCRIPTOR, {premiumProductName}),
			expired: false,
		};
	}
	return {kind: 'claimable'};
}

export function getGiftRuleLines(
	i18n: I18n,
	rules: GiftClaimRules,
	{includeAnyone}: {includeAnyone: boolean},
): Array<string> {
	const lines: Array<string> = [];
	const communityName = giftCommunityName(rules);
	if (rules.recipient) {
		lines.push(i18n._(GIFT_FOR_USER_DESCRIPTOR, {userTag: NicknameUtils.getDisplayName(rules.recipient)}));
	} else if (communityName) {
		lines.push(i18n._(GIFT_FOR_COMMUNITY_MEMBERS_DESCRIPTOR, {communityName}));
	} else if (includeAnyone) {
		lines.push(i18n._(GIFT_FOR_ANYONE_DESCRIPTOR));
	}
	if (rules.non_premium_only) {
		lines.push(i18n._(GIFT_ONLY_WITHOUT_PREMIUM_DESCRIPTOR, {premiumProductName: getPremiumProductName()}));
	}
	return lines;
}

export function getGiftLinkExpiryText(i18n: I18n, linkExpiresAt: string | null, now = Date.now()): string | null {
	if (linkExpiresAt === null) return null;
	const remaining = Date.parse(linkExpiresAt) - now;
	if (Number.isNaN(remaining)) return null;
	if (remaining <= 0) return i18n._(GIFT_LINK_EXPIRED_SHORT_DESCRIPTOR);
	const formatter = getRelativeTimeFormat(getFormattingLocale());
	let relativeTime: string;
	if (remaining < MS_PER_HOUR) relativeTime = formatter.format(Math.ceil(remaining / MS_PER_MINUTE), 'minute');
	else if (remaining < MS_PER_DAY) relativeTime = formatter.format(Math.round(remaining / MS_PER_HOUR), 'hour');
	else relativeTime = formatter.format(Math.round(remaining / MS_PER_DAY), 'day');
	return i18n._(GIFT_LINK_EXPIRES_DESCRIPTOR, {relativeTime});
}

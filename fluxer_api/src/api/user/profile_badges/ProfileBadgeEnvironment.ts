// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {loadExtensionFields, loadSourceBadges, type SourceBadge} from '@app/api/extension/ExtensionUserData';
import {getCustomBadgeCatalog, getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import {getBillingBranding} from '@app/api/stripe/BillingBranding';
import {isPremiumTieringActive} from '@app/api/stripe/BillingConfigCache';
import type {ProfileBadgeEnvironment, ProfileBadgeHolder} from '@app/api/user/profile_badges/ProfileBadgeRegistry';
import {CustomBadgeTypes} from '@fluxer/constants/src/BadgeConstants';

async function loadProfileBadgeEnvironment(customBadgeIds: Iterable<bigint>): Promise<ProfileBadgeEnvironment> {
	const selfHosted = Config.instance.selfHosted;
	const instanceConfigRepository = getInstanceConfigRepository();
	const [branding, premiumInfoUrl, customBadges, builtInImages] = await Promise.all([
		getBillingBranding(),
		selfHosted
			? instanceConfigRepository.getAppPublicConfig().then((config) => config.branding.premium_info_url)
			: Promise.resolve(null),
		getCustomBadgeCatalog().getByIds(customBadgeIds, CustomBadgeTypes.USER),
		instanceConfigRepository.getBuiltInBadgeImages(),
	]);
	return {
		selfHosted,
		premiumTieringActive: isPremiumTieringActive(),
		productName: branding.productName,
		premiumName: branding.premiumName,
		premiumInfoUrl,
		marketingUrl: Config.endpoints.marketing,
		mediaUrl: Config.endpoints.media,
		customBadges,
		builtInImages,
	};
}

export interface ExtensionBadgeState {
	holder: ProfileBadgeHolder | null;
	quote: string | null;
	lifetimeSequence: number | null;
}

function readExtensionBadgeState(
	fields: Readonly<Record<string, unknown>>,
	storedLifetimeSequence: number | null,
): ExtensionBadgeState {
	const since = typeof fields.operator_pass_since === 'string' ? new Date(fields.operator_pass_since) : null;
	const count = typeof fields.operator_pass_count === 'number' ? fields.operator_pass_count : 1;
	return {
		holder: since && !Number.isNaN(since.getTime()) ? {since, count} : null,
		quote: typeof fields.operator_pass_quote === 'string' ? fields.operator_pass_quote : null,
		lifetimeSequence:
			typeof fields.premium_lifetime_sequence === 'number' ? fields.premium_lifetime_sequence : storedLifetimeSequence,
	};
}

async function loadExtensionBadgeState(
	userId: UserID,
	storedLifetimeSequence: number | null,
): Promise<ExtensionBadgeState> {
	return readExtensionBadgeState(await loadExtensionFields(userId), storedLifetimeSequence);
}

export async function loadUserBadgeContext(
	userId: UserID,
	customBadgeIds: Iterable<bigint>,
	storedLifetimeSequence: number | null = null,
): Promise<{environment: ProfileBadgeEnvironment; sourceBadges: Array<SourceBadge>; extension: ExtensionBadgeState}> {
	const [sourceBadges, extension] = await Promise.all([
		loadSourceBadges(userId),
		loadExtensionBadgeState(userId, storedLifetimeSequence),
	]);
	const environment = await loadProfileBadgeEnvironment([
		...customBadgeIds,
		...sourceBadges.map((badge) => badge.badgeId),
	]);
	return {environment, sourceBadges, extension};
}

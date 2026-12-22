// SPDX-License-Identifier: AGPL-3.0-or-later

import {resolveContentLocale} from '@app/api/content_i18n/ContentI18n';
import type {SourceBadge} from '@app/api/extension/ExtensionUserData';
import {customBadgeImageUrl} from '@app/api/instance/InstanceAssetReferences';
import type {User} from '@app/api/models/User';
import {
	applyPremiumBadgeMasking,
	isOperatorPassCountHidden,
	isOperatorPassTimestampHidden,
} from '@app/api/user/profile_badges/PremiumBadgeMasking';
import {
	PROFILE_BADGE_REGISTRY,
	type ProfileBadgeEnvironment,
	type ProfileBadgeHolder,
	type ProfileBadgeView,
	type VisibleOperatorPass,
} from '@app/api/user/profile_badges/ProfileBadgeRegistry';
import {
	customProfileBadgeKey,
	isReplaceableProfileBadgeKind,
	type ProfileBadgeKey,
	type ProfileBadgeKind,
} from '@fluxer/constants/src/BadgeConstants';
import {PremiumFlags, stripHiddenProfileBadgeFlags} from '@fluxer/constants/src/UserConstants';
import type {
	AdminProfileBadgeResponse,
	OwnProfileBadgeResponse,
	ProfileBadgeResponse,
} from '@fluxer/schema/src/domains/user/ProfileBadgeSchemas';

export type ProfileBadgeSubject = Pick<
	User,
	| 'flags'
	| 'premiumFlags'
	| 'premiumType'
	| 'premiumSince'
	| 'premiumLifetimeSequence'
	| 'badgeIds'
	| 'hiddenProfileBadges'
>;

export interface ProfileBadgeInput {
	user: ProfileBadgeSubject;
	operatorPass: ProfileBadgeHolder | null;
	operatorPassQuote?: string | null;
	lifetimeSequence?: number | null;
	locale: string | null | undefined;
	timeZone?: string | null;
	environment: ProfileBadgeEnvironment;
	restricted?: boolean;
	profileHidden?: boolean;
	sourceBadges?: ReadonlyArray<SourceBadge>;
}

type ViewSource = Omit<ProfileBadgeView, 'shown'> & {
	customBadgeIds: ReadonlySet<bigint>;
	sourceBadges: ReadonlyArray<SourceBadge>;
};

const NO_HIDDEN_BADGES: ReadonlySet<ProfileBadgeKey> = new Set();

function withLifetimeSequence(input: ProfileBadgeInput): ProfileBadgeSubject {
	const {user} = input;
	return {
		flags: user.flags,
		premiumFlags: user.premiumFlags,
		premiumType: user.premiumType,
		premiumSince: user.premiumSince,
		premiumLifetimeSequence:
			input.lifetimeSequence === undefined ? user.premiumLifetimeSequence : input.lifetimeSequence,
		badgeIds: user.badgeIds,
		hiddenProfileBadges: user.hiddenProfileBadges,
	};
}

function visibleOperatorPass(holder: ProfileBadgeHolder, input: ProfileBadgeInput): VisibleOperatorPass {
	const {premiumFlags} = input.user;
	return {
		since: isOperatorPassTimestampHidden(premiumFlags) ? null : holder.since,
		count: isOperatorPassCountHidden(premiumFlags) ? null : holder.count,
		quote: input.operatorPassQuote ?? null,
	};
}

function publicOperatorPass(input: ProfileBadgeInput): VisibleOperatorPass | null {
	if (!input.operatorPass || input.user.hiddenProfileBadges.has('operator_pass')) return null;
	return visibleOperatorPass(input.operatorPass, input);
}

function publicViewSource(input: ProfileBadgeInput): ViewSource | null {
	if (input.profileHidden) return null;
	const {user, environment} = input;
	const hidden = user.hiddenProfileBadges;
	const restricted = input.restricted === true;
	return {
		flags: stripHiddenProfileBadgeFlags(user.flags, hidden),
		premium: applyPremiumBadgeMasking(withLifetimeSequence(input), {
			premiumFlags: user.premiumFlags,
			hidden,
			selfHosted: environment.selfHosted,
			restricted,
		}),
		operatorPass: restricted ? null : publicOperatorPass(input),
		environment,
		locale: resolveContentLocale(input.locale),
		timeZone: input.timeZone ?? 'UTC',
		customBadgeIds: new Set([...user.badgeIds].filter((id) => !hidden.has(customProfileBadgeKey(id.toString())))),
		sourceBadges: restricted
			? []
			: (input.sourceBadges ?? []).filter(
					(badge) => !badge.hidden && !hidden.has(customProfileBadgeKey(badge.badgeId.toString())),
				),
	};
}

function heldViewSource(input: ProfileBadgeInput, premiumFlags: number): ViewSource {
	const {user, environment} = input;
	return {
		flags: user.flags,
		premium: applyPremiumBadgeMasking(withLifetimeSequence(input), {
			premiumFlags,
			hidden: NO_HIDDEN_BADGES,
			selfHosted: environment.selfHosted,
			restricted: false,
		}),
		operatorPass: input.operatorPass ? visibleOperatorPass(input.operatorPass, input) : null,
		environment,
		locale: resolveContentLocale(input.locale),
		timeZone: input.timeZone ?? 'UTC',
		customBadgeIds: user.badgeIds,
		sourceBadges: input.sourceBadges ?? [],
	};
}

type KeyedProfileBadge = ProfileBadgeResponse & {key: ProfileBadgeKey};

function render(source: ViewSource | null): Array<KeyedProfileBadge> {
	if (!source) return [];
	const {selfHosted} = source.environment;
	const shown = new Set<ProfileBadgeKind>();
	const badges: Array<KeyedProfileBadge> = [];
	for (const definition of PROFILE_BADGE_REGISTRY) {
		if (definition.availability === (selfHosted ? 'hosted' : 'self_hosted')) continue;
		const content = definition.qualify({...source, shown});
		if (!content) continue;
		shown.add(definition.kind);
		const replacement = isReplaceableProfileBadgeKind(definition.kind)
			? source.environment.builtInImages[definition.kind]
			: undefined;
		badges.push({
			key: definition.kind,
			kind: definition.kind,
			label: content.label,
			...(replacement
				? {asset: null, asset_url: customBadgeImageUrl(replacement, source.environment.mediaUrl), aspect_ratio: null}
				: {
						asset: content.asset ?? definition.asset,
						asset_url: null,
						...(content.smallAsset ? {small_asset: content.smallAsset} : {}),
						aspect_ratio: content.aspectRatio ?? null,
					}),
			caption: content.caption ?? null,
			href: definition.href(source.environment),
			...(content.count !== undefined ? {count: content.count} : {}),
			...(content.accessibleLabel !== undefined ? {accessible_label: content.accessibleLabel} : {}),
			...(content.details !== undefined ? {details: content.details} : {}),
			...(content.quote !== undefined ? {quote: content.quote} : {}),
		});
	}
	for (const badge of source.environment.customBadges) {
		if (!source.customBadgeIds.has(BigInt(badge.id))) continue;
		badges.push({
			key: customProfileBadgeKey(badge.id),
			kind: 'custom',
			label: badge.name,
			asset: null,
			asset_url: customBadgeImageUrl(badge.asset, source.environment.mediaUrl),
			aspect_ratio: null,
			caption: null,
			href: badge.href,
			...(badge.description !== null ? {details: {title: badge.name, lines: [badge.description]}} : {}),
		});
	}
	const catalog = new Map(source.environment.customBadges.map((badge) => [badge.id.toString(), badge]));
	for (const sourceBadge of source.sourceBadges) {
		const badge = catalog.get(sourceBadge.badgeId.toString());
		const key = customProfileBadgeKey(sourceBadge.badgeId.toString());
		if (!badge || badges.some((shown) => shown.key === key)) continue;
		const label = sourceBadge.label ?? badge.name;
		badges.push({
			key,
			kind: 'custom',
			label,
			asset: null,
			asset_url: customBadgeImageUrl(badge.asset, source.environment.mediaUrl),
			aspect_ratio: null,
			caption: null,
			href: badge.href,
			...(sourceBadge.number !== null ? {count: sourceBadge.number} : {}),
			...(badge.description !== null ? {details: {title: label, lines: [badge.description]}} : {}),
		});
	}
	return badges;
}

export function buildProfileBadges(input: ProfileBadgeInput): Array<ProfileBadgeResponse> {
	return render(publicViewSource(input));
}

export function buildOwnProfileBadges(input: ProfileBadgeInput): Array<OwnProfileBadgeResponse> {
	const hidden = input.user.hiddenProfileBadges;
	const sourceHidden = new Set(
		(input.sourceBadges ?? [])
			.filter((badge) => badge.hidden)
			.map((badge) => customProfileBadgeKey(badge.badgeId.toString())),
	);
	return render(heldViewSource(input, input.user.premiumFlags & ~PremiumFlags.BADGE_MASKED)).map((badge) => ({
		...badge,
		hidden: hidden.has(badge.key) || sourceHidden.has(badge.key),
	}));
}

export function buildOperatorProfileBadges(input: ProfileBadgeInput): Array<AdminProfileBadgeResponse> {
	const publicKeys = new Set(render(publicViewSource({...input, restricted: false})).map((badge) => badge.key));
	return render(heldViewSource(input, 0)).map((badge) => ({...badge, suppressed: !publicKeys.has(badge.key)}));
}

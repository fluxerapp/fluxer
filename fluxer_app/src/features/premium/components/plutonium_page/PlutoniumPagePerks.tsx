// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {Limits} from '@app/features/app/utils/UserLimits';
import FavoritesRollout from '@app/features/favorites/state/FavoritesRollout';
import {formatNumber} from '@app/features/i18n/utils/IntlCache';
import {formatFileSize} from '@app/features/messaging/utils/FileUtils';
import styles from '@app/features/premium/components/plutonium_page/PlutoniumPage.module.css';
import {
	PlutoniumPageIcon,
	type PlutoniumPageIconName,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageIcons';
import {
	ADDS_TITLE_DESCRIPTOR,
	FREE_COLUMN_DESCRIPTOR,
	PERK_ANIMATED_PROFILE_DESCRIPTOR,
	PERK_BOOKMARKS_DESCRIPTOR,
	PERK_CAMERA_DESCRIPTOR,
	PERK_COMMUNITIES_DESCRIPTOR,
	PERK_CUSTOM_TAG_DESCRIPTOR,
	PERK_ENTRANCE_SOUND_DESCRIPTOR,
	PERK_GLOBAL_EXPRESSIONS_DESCRIPTOR,
	PERK_MESSAGE_CHARACTERS_DESCRIPTOR,
	PERK_PER_COMMUNITY_PROFILES_DESCRIPTOR,
	PERK_PROFILE_BADGE_DESCRIPTOR,
	PERK_SAVED_MEDIA_DESCRIPTOR,
	PERK_SCREEN_SHARE_DESCRIPTOR,
	PERK_UPLOAD_SIZE_DESCRIPTOR,
	PERK_VIDEO_BACKGROUNDS_DESCRIPTOR,
	TAG_FOOTNOTE_MARKER_DESCRIPTOR,
	VIDEO_QUALITY_VALUE_DESCRIPTOR,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageMessages';
import {
	PlutoniumPageShowcase,
	showcasePerkIds,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageShowcase';
import {getPremiumProductName, shouldShowFluxerPremiumIcon} from '@app/features/premium/utils/PremiumUtils';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {
	BASE_VIDEO_QUALITY_CAPS,
	FULL_VIDEO_QUALITY_CAPS,
	type VideoQualityCaps,
} from '@app/features/voice/utils/VideoQualityCaps';
import {
	isBooleanTierPerk,
	isNumericTierPerk,
	LIMIT_TIER_PERKS,
	type LimitTierPerk,
} from '@fluxer/constants/src/LimitTierPerks';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {CrownIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

type PerkId =
	| 'max_attachment_file_size'
	| 'max_message_length'
	| 'max_guilds'
	| 'max_bookmarks'
	| 'max_favorite_memes'
	| 'custom_video_backgrounds'
	| 'screen_share'
	| 'camera'
	| 'global_expressions'
	| 'animated_profile'
	| 'per_guild_profiles'
	| 'custom_discriminator'
	| 'profile_badge'
	| 'entrance_sounds';

interface PerkRow {
	id: PerkId;
	icon: PlutoniumPageIconName;
	label: MessageDescriptor;
	values: {free: string; premium: string} | null;
}

const PERK_DEFINITIONS: ReadonlyArray<{id: PerkId; icon: PlutoniumPageIconName; label: MessageDescriptor}> = [
	{id: 'max_attachment_file_size', icon: 'paperclip', label: PERK_UPLOAD_SIZE_DESCRIPTOR},
	{id: 'max_message_length', icon: 'chatCenteredText', label: PERK_MESSAGE_CHARACTERS_DESCRIPTOR},
	{id: 'max_guilds', icon: 'usersThree', label: PERK_COMMUNITIES_DESCRIPTOR},
	{id: 'max_bookmarks', icon: 'bookmark', label: PERK_BOOKMARKS_DESCRIPTOR},
	{id: 'max_favorite_memes', icon: 'images', label: PERK_SAVED_MEDIA_DESCRIPTOR},
	{id: 'custom_video_backgrounds', icon: 'image', label: PERK_VIDEO_BACKGROUNDS_DESCRIPTOR},
	{id: 'screen_share', icon: 'monitor', label: PERK_SCREEN_SHARE_DESCRIPTOR},
	{id: 'camera', icon: 'videoCamera', label: PERK_CAMERA_DESCRIPTOR},
	{id: 'global_expressions', icon: 'globe', label: PERK_GLOBAL_EXPRESSIONS_DESCRIPTOR},
	{id: 'animated_profile', icon: 'gif', label: PERK_ANIMATED_PROFILE_DESCRIPTOR},
	{id: 'per_guild_profiles', icon: 'userCircle', label: PERK_PER_COMMUNITY_PROFILES_DESCRIPTOR},
	{id: 'custom_discriminator', icon: 'hash', label: PERK_CUSTOM_TAG_DESCRIPTOR},
	{id: 'profile_badge', icon: 'atom', label: PERK_PROFILE_BADGE_DESCRIPTOR},
	{id: 'entrance_sounds', icon: 'speakerHigh', label: PERK_ENTRANCE_SOUND_DESCRIPTOR},
];

const FAVORITES_REPLACED_PERKS: ReadonlySet<PerkId> = new Set(['max_bookmarks', 'max_favorite_memes']);

function findPerk(id: string): LimitTierPerk | undefined {
	return LIMIT_TIER_PERKS.find((perk) => perk.id === id);
}

function formatVideoResolution(height: number): string {
	return height >= 2160 ? '4K' : `${height}p`;
}

function resolveVideoCaps(): {free: VideoQualityCaps; premium: VideoQualityCaps} {
	const perk = findPerk('video_quality');
	const limitKey = perk?.limitKey;
	const freeFull = limitKey ? Limits.hasRestrictedFeature(limitKey, false) : false;
	const premiumFull = limitKey ? Limits.hasStockFeature(limitKey, true) : true;
	return {
		free: freeFull ? FULL_VIDEO_QUALITY_CAPS : BASE_VIDEO_QUALITY_CAPS,
		premium: premiumFull ? FULL_VIDEO_QUALITY_CAPS : BASE_VIDEO_QUALITY_CAPS,
	};
}

export function resolveTierValue(id: string, tier: 'free' | 'premium', locale: string): string | null {
	const perk = findPerk(id);
	const value = resolveTierCount(id, tier);
	if (!perk || !isNumericTierPerk(perk) || value === null) return null;
	return perk.unit === 'bytes' ? formatFileSize(locale, value) : formatNumber(value, locale);
}

export function resolveTierCount(id: string, tier: 'free' | 'premium'): number | null {
	const perk = findPerk(id);
	if (!perk || !isNumericTierPerk(perk)) return null;
	const fallback = tier === 'free' ? perk.restrictedValue : perk.stockValue;
	if (!perk.limitKey) return fallback;
	return tier === 'free'
		? Limits.getRestrictedValue(perk.limitKey, fallback)
		: Limits.getStockValue(perk.limitKey, fallback);
}

function videoValue(i18n: I18n, caps: VideoQualityCaps): string {
	return i18n._(VIDEO_QUALITY_VALUE_DESCRIPTOR, {
		resolution: formatVideoResolution(caps.screenShareMaxHeight),
		fps: formatNumber(caps.screenShareMaxFrameRate, i18n.locale),
	});
}

function resolveValues(i18n: I18n, id: PerkId): PerkRow['values'] | 'same' {
	if (id === 'screen_share' || id === 'camera') {
		const caps = resolveVideoCaps();
		const values =
			id === 'screen_share'
				? {free: videoValue(i18n, caps.free), premium: videoValue(i18n, caps.premium)}
				: {
						free: formatVideoResolution(caps.free.cameraMaxHeight),
						premium: formatVideoResolution(caps.premium.cameraMaxHeight),
					};
		return values.free === values.premium ? 'same' : values;
	}
	const perk = findPerk(id);
	if (!perk) return 'same';
	if (isBooleanTierPerk(perk)) {
		const free = perk.limitKey
			? Limits.hasRestrictedFeature(perk.limitKey, perk.restrictedValue)
			: perk.restrictedValue;
		const premium = perk.limitKey ? Limits.hasStockFeature(perk.limitKey, perk.stockValue) : perk.stockValue;
		return premium && !free ? null : 'same';
	}
	const free = resolveTierValue(id, 'free', i18n.locale);
	const premium = resolveTierValue(id, 'premium', i18n.locale);
	return free === null || premium === null || free === premium ? 'same' : {free, premium};
}

function buildRows(i18n: I18n): Array<PerkRow> {
	const rows: Array<PerkRow> = [];
	for (const definition of PERK_DEFINITIONS) {
		if (definition.id === 'custom_discriminator' && RuntimeConfig.usesUniqueUsernames) continue;
		if (FAVORITES_REPLACED_PERKS.has(definition.id) && FavoritesRollout.enabled) continue;
		const values = resolveValues(i18n, definition.id);
		if (values === 'same') continue;
		rows.push({...definition, values});
	}
	return rows;
}

interface PlutoniumPagePerksProps {
	footnoteId: string;
	onFootnoteClick: (event: React.MouseEvent<HTMLAnchorElement>) => void;
	footnote: React.ReactNode;
}

export const PlutoniumPagePerks = observer(function PlutoniumPagePerks({
	footnoteId,
	onFootnoteClick,
	footnote,
}: PlutoniumPagePerksProps) {
	const {i18n} = useLingui();
	const rows = buildRows(i18n);
	const showFluxerPremiumIcon = shouldShowFluxerPremiumIcon();
	const streamCaps = resolveVideoCaps().premium;
	if (rows.length === 0) return null;
	const shown = showcasePerkIds();
	const freeLabel = i18n._(FREE_COLUMN_DESCRIPTOR);
	const freeValues = new Map(rows.flatMap((row) => (row.values ? [[row.id, row.values.free] as const] : [])));
	const numbers = rows.filter((row) => row.values && !shown.has(row.id));
	const extras = rows.filter((row) => !row.values && !shown.has(row.id));
	return (
		<section
			className={styles.section}
			aria-labelledby="plutonium-page-adds-heading"
			data-flx="premium.plutonium-page.perks"
		>
			<h2
				id="plutonium-page-adds-heading"
				className={styles.sectionHeading}
				data-flx="premium.plutonium-page.perks.title"
			>
				{i18n._(ADDS_TITLE_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
			</h2>
			<PlutoniumPageShowcase
				uploadSize={resolveTierValue('max_attachment_file_size', 'premium', i18n.locale) ?? ''}
				streamResolution={formatVideoResolution(streamCaps.screenShareMaxHeight)}
				streamFps={formatNumber(streamCaps.screenShareMaxFrameRate, i18n.locale)}
				freeValues={freeValues}
				data-flx="premium.plutonium-page.perks.showcase"
			/>
			{numbers.length > 0 && (
				<ul className={styles.numbers} data-flx="premium.plutonium-page.perks.numbers">
					{numbers.map((row) => (
						<li key={row.id} className={styles.number} data-flx="premium.plutonium-page.perks.number">
							<PlutoniumPageIcon
								name={row.icon}
								className={styles.cardIcon}
								data-flx="premium.plutonium-page.perks.number.icon"
							/>
							<span className={styles.numberValue} data-flx="premium.plutonium-page.perks.number.value">
								{row.values?.premium}
							</span>
							<span className={styles.numberLabel} data-flx="premium.plutonium-page.perks.number.label">
								{i18n._(row.label)}
							</span>
							<span className={styles.numberFree} data-flx="premium.plutonium-page.perks.number.free">
								{`${freeLabel} ${row.values?.free}`}
							</span>
						</li>
					))}
				</ul>
			)}
			{extras.length > 0 && (
				<ul className={styles.extras} data-flx="premium.plutonium-page.perks.extras">
					{extras.map((row) => (
						<li key={row.id} className={styles.extra} data-flx="premium.plutonium-page.perks.extra">
							{row.icon === 'atom' && !showFluxerPremiumIcon ? (
								<CrownIcon
									weight="fill"
									className={styles.cardIcon}
									aria-hidden="true"
									data-flx="premium.plutonium-page.perks.extra.crown-icon"
								/>
							) : (
								<PlutoniumPageIcon
									name={row.icon}
									className={styles.cardIcon}
									data-flx="premium.plutonium-page.perks.extra.icon"
								/>
							)}
							<span className={styles.extraLabel} data-flx="premium.plutonium-page.perks.extra.label">
								{i18n._(row.label)}
								{row.id === 'custom_discriminator' && (
									<FocusRing offset={-2} data-flx="premium.plutonium-page.perks.extra.footnote-focus-ring">
										<a
											href={`#${footnoteId}`}
											className={styles.footnoteMarker}
											onClick={onFootnoteClick}
											data-flx="premium.plutonium-page.perks.footnote-marker"
										>
											<span aria-hidden="true" data-flx="premium.plutonium-page.perks.footnote-marker.star">
												*
											</span>
											<span className={styles.srOnly} data-flx="premium.plutonium-page.perks.footnote-marker.label">
												{i18n._(TAG_FOOTNOTE_MARKER_DESCRIPTOR)}
											</span>
										</a>
									</FocusRing>
								)}
							</span>
						</li>
					))}
				</ul>
			)}
			{footnote}
		</section>
	);
});

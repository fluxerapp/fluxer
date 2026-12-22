// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import styles from '@app/features/premium/components/plutonium_page/PlutoniumPage.module.css';
import {
	PlutoniumPageIcon,
	type PlutoniumPageIconName,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageIcons';
import {
	AVATAR_LSF,
	BANNER_LSF,
	EMOJI_CATVIBE,
	EMOJI_CATWAVE,
	EXPRESSIONS_SHOTS,
	PROFILE_SHOTS,
	type ShotFamily,
	STICKER_FEEL_THAT,
	STREAM_SHOTS,
	UPLOAD_SHOTS,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageMedia';
import {
	FREE_COLUMN_DESCRIPTOR,
	PERK_ANIMATED_PROFILE_DESCRIPTOR,
	PERK_GLOBAL_EXPRESSIONS_DESCRIPTOR,
	SHOWCASE_STREAM_DESCRIPTOR,
	SHOWCASE_UPLOAD_TITLE_DESCRIPTOR,
	STREAM_BADGE_DESCRIPTOR,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageMessages';
import type {MessageDescriptor} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useState} from 'react';

const PERK_SHOT_SIZES = '(min-width: 80rem) 30rem, (min-width: 48rem) calc(50vw - 6rem), calc(100vw - 4rem)';
const CHAT_SURFACE = 'rgb(30, 29, 35)';

interface PerkOverlay {
	src: string;
	left: number;
	top: number;
	width: number;
	height: number;
	backdrop?: string;
}

type PerkCardId = 'expressions' | 'profile' | 'stream' | 'upload';

interface PerkCard {
	id: PerkCardId;
	perkId: string;
	icon: PlutoniumPageIconName;
	caption: MessageDescriptor;
	shots: ShotFamily;
	width: number;
	height: number;
	overlays: ReadonlyArray<PerkOverlay>;
}

const SHOT_WIDTHS = [640, 1120, 1600] as const;
const CUSTOM_SHOT_SIZES = [640, 1024, 1536] as const;

const CUSTOM_SHOT_FIELDS = {
	expressions: 'premium_showcase_expressions_url',
	profile: 'premium_showcase_profile_url',
	stream: 'premium_showcase_stream_url',
	upload: 'premium_showcase_upload_url',
} as const satisfies Record<PerkCardId, string>;

type PerkArtSource = {kind: 'flagship'} | {kind: 'custom'; url: string};

function perkArtSource(card: PerkCard): PerkArtSource | null {
	if (!RuntimeConfig.isSelfHosted()) return {kind: 'flagship'};
	const url = RuntimeConfig.appPublic.branding[CUSTOM_SHOT_FIELDS[card.id]];
	return url ? {kind: 'custom', url} : null;
}

function customSrcSet(url: string): string {
	return CUSTOM_SHOT_SIZES.map((size) => `${url}?size=${size} ${size}w`).join(', ');
}

const EXPRESSIONS_OVERLAYS: ReadonlyArray<PerkOverlay> = [
	{src: EMOJI_CATVIBE, left: 65.22, top: 11.241, width: 4.372, height: 5.128, backdrop: CHAT_SURFACE},
	{src: EMOJI_CATWAVE, left: 14.936, top: 31.197, width: 8.743, height: 10.256, backdrop: CHAT_SURFACE},
	{src: STICKER_FEEL_THAT, left: 14.936, top: 52.35, width: 29.144, height: 34.188},
];

const PERK_CARDS: ReadonlyArray<PerkCard> = [
	{
		id: 'expressions',
		perkId: 'global_expressions',
		icon: 'smiley',
		caption: PERK_GLOBAL_EXPRESSIONS_DESCRIPTOR,
		shots: EXPRESSIONS_SHOTS,
		width: 549,
		height: 468,
		overlays: EXPRESSIONS_OVERLAYS,
	},
	{
		id: 'profile',
		perkId: 'animated_profile',
		icon: 'userCircle',
		caption: PERK_ANIMATED_PROFILE_DESCRIPTOR,
		shots: PROFILE_SHOTS,
		width: 662,
		height: 407,
		overlays: [],
	},
	{
		id: 'stream',
		perkId: 'screen_share',
		icon: 'monitor',
		caption: SHOWCASE_STREAM_DESCRIPTOR,
		shots: STREAM_SHOTS,
		width: 588,
		height: 343,
		overlays: [],
	},
	{
		id: 'upload',
		perkId: 'max_attachment_file_size',
		icon: 'paperclip',
		caption: SHOWCASE_UPLOAD_TITLE_DESCRIPTOR,
		shots: UPLOAD_SHOTS,
		width: 549,
		height: 362,
		overlays: [],
	},
];

function srcSet(urls: ReadonlyArray<string>): string {
	return urls.map((url, index) => `${url} ${SHOT_WIDTHS[index]}w`).join(', ');
}

function ProfileOverlay() {
	return (
		<svg
			className={styles.perkOverlaySvg}
			viewBox="0 0 662 407"
			aria-hidden="true"
			focusable="false"
			data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.perk-overlay-svg"
		>
			<defs data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.defs">
				<clipPath
					id="plutonium-perk-banner-clip"
					data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.plutonium-perk-banner-clip"
				>
					<path
						d="M345.333 121.448V19.833a3.5 3.5 0 0 1 3.5-3.5h293.333a3.5 3.5 0 0 1 3.5 3.5v101.615z"
						data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.path"
					/>
				</clipPath>
				<mask
					id="plutonium-perk-banner-bite"
					maskUnits="userSpaceOnUse"
					x="0"
					y="0"
					width="662"
					height="407"
					data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.plutonium-perk-banner-bite"
				>
					<rect
						width="662"
						height="407"
						fill="#fff"
						data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.rect"
					/>
					<circle
						cx="398.333"
						cy="114.333"
						r="43.2"
						fill="#000"
						data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.circle"
					/>
				</mask>
				<clipPath
					id="plutonium-perk-avatar-clip"
					data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.plutonium-perk-avatar-clip"
				>
					<circle
						cx="398.333"
						cy="114.333"
						r="40"
						data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.circle--2"
					/>
				</clipPath>
				<mask
					id="plutonium-perk-avatar-notch"
					maskUnits="userSpaceOnUse"
					x="0"
					y="0"
					width="662"
					height="407"
					data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.plutonium-perk-avatar-notch"
				>
					<rect
						width="662"
						height="407"
						fill="#fff"
						data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.rect--2"
					/>
					<circle
						cx="426.333"
						cy="142.333"
						r="11.2"
						fill="#000"
						data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.circle--3"
					/>
				</mask>
			</defs>
			<g
				clipPath="url(#plutonium-perk-banner-clip)"
				data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.g"
			>
				<g
					mask="url(#plutonium-perk-banner-bite)"
					data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.g--2"
				>
					<image
						href={BANNER_LSF}
						x="345.333"
						y="16.333"
						width="300.333"
						height="105.115"
						preserveAspectRatio="xMidYMid slice"
						data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.image"
					/>
				</g>
				<circle
					cx="398.333"
					cy="114.333"
					r="41.6"
					fill="none"
					stroke="#0c0b0e"
					strokeWidth="3.2"
					data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.circle--4"
				/>
			</g>
			<g
				clipPath="url(#plutonium-perk-avatar-clip)"
				mask="url(#plutonium-perk-avatar-notch)"
				data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.g--3"
			>
				<image
					href={AVATAR_LSF}
					x="358.333"
					y="74.333"
					width="80"
					height="80"
					preserveAspectRatio="xMidYMid slice"
					data-flx="premium.plutonium-page.plutonium-page-showcase.profile-overlay.image--2"
				/>
			</g>
		</svg>
	);
}

function PerkArt({card, source, badge}: {card: PerkCard; source: PerkArtSource; badge: string}) {
	const [status, setStatus] = useState<'pending' | 'loaded' | 'failed'>('pending');
	const imageRef = useCallback((image: HTMLImageElement | null) => {
		if (image?.complete) setStatus(image.naturalWidth > 0 ? 'loaded' : 'failed');
	}, []);
	return (
		<div
			className={clsx(
				styles.perkArt,
				source.kind === 'custom' && styles.perkArtCustom,
				status === 'pending' && styles.perkArtPending,
				status === 'failed' && styles.perkArtFailed,
			)}
			data-flx="premium.plutonium-page.perk-art"
		>
			{status !== 'loaded' && (
				<div className={styles.perkArtPlaceholder} data-flx="premium.plutonium-page.perk-art.placeholder">
					<PlutoniumPageIcon
						name={card.icon}
						className={styles.perkArtPlaceholderIcon}
						data-flx="premium.plutonium-page.perk-art.placeholder-icon"
					/>
				</div>
			)}
			{source.kind === 'custom' ? (
				<img
					ref={imageRef}
					draggable={false}
					className={styles.perkArtImage}
					src={`${source.url}?size=${CUSTOM_SHOT_SIZES[1]}`}
					srcSet={customSrcSet(source.url)}
					sizes={PERK_SHOT_SIZES}
					loading="lazy"
					decoding="async"
					alt=""
					onLoad={() => setStatus('loaded')}
					onError={() => setStatus('failed')}
					data-flx="premium.plutonium-page.perk-art.custom-image"
				/>
			) : (
				<FlagshipPerkArt
					card={card}
					badge={badge}
					imageRef={imageRef}
					onStatus={setStatus}
					data-flx="premium.plutonium-page.plutonium-page-showcase.perk-art.flagship-perk-art"
				/>
			)}
		</div>
	);
}

function FlagshipPerkArt({
	card,
	badge,
	imageRef,
	onStatus,
}: {
	card: PerkCard;
	badge: string;
	imageRef: (image: HTMLImageElement | null) => void;
	onStatus: (status: 'loaded' | 'failed') => void;
}) {
	return (
		<>
			{card.id === 'profile' && (
				<span
					className={styles.profileBackdrop}
					aria-hidden="true"
					data-flx="premium.plutonium-page.plutonium-page-showcase.perk-art.profile-backdrop"
				/>
			)}
			<picture data-flx="premium.plutonium-page.plutonium-page-showcase.perk-art.picture">
				<source
					type="image/avif"
					srcSet={srcSet(card.shots.avif)}
					sizes={PERK_SHOT_SIZES}
					data-flx="premium.plutonium-page.plutonium-page-showcase.perk-art.source.image-avif"
				/>
				<source
					type="image/webp"
					srcSet={srcSet(card.shots.webp)}
					sizes={PERK_SHOT_SIZES}
					data-flx="premium.plutonium-page.plutonium-page-showcase.perk-art.source.image-webp"
				/>
				<img
					ref={imageRef}
					draggable={false}
					className={styles.perkArtImage}
					src={card.shots.webp[1]}
					width={card.width}
					height={card.height}
					loading="lazy"
					decoding="async"
					alt=""
					onLoad={() => onStatus('loaded')}
					onError={() => onStatus('failed')}
					data-flx="premium.plutonium-page.perk-art.image"
				/>
			</picture>
			{card.overlays.map((overlay) => (
				<img
					key={overlay.src}
					draggable={false}
					className={styles.perkOverlay}
					src={overlay.src}
					alt=""
					aria-hidden="true"
					loading="lazy"
					decoding="async"
					fetchPriority="low"
					style={{
						left: `${overlay.left.toFixed(3)}%`,
						top: `${overlay.top.toFixed(3)}%`,
						width: `${overlay.width.toFixed(3)}%`,
						height: `${overlay.height.toFixed(3)}%`,
						borderRadius: 0,
						backgroundColor: overlay.backdrop,
					}}
					data-flx="premium.plutonium-page.perk-art.overlay"
				/>
			))}
			{card.id === 'profile' && (
				<ProfileOverlay data-flx="premium.plutonium-page.plutonium-page-showcase.perk-art.profile-overlay" />
			)}
			{card.id === 'stream' && (
				<span
					className={styles.streamBadge}
					aria-hidden="true"
					data-flx="premium.plutonium-page.plutonium-page-showcase.perk-art.stream-badge"
				>
					{badge}
				</span>
			)}
		</>
	);
}

export function showcasePerkIds(): Set<string> {
	return new Set(PERK_CARDS.filter((card) => perkArtSource(card) !== null).map((card) => card.perkId));
}

interface PlutoniumPageShowcaseProps {
	uploadSize: string;
	streamResolution: string;
	streamFps: string;
	freeValues: ReadonlyMap<string, string>;
}

export const PlutoniumPageShowcase = observer(function PlutoniumPageShowcase({
	uploadSize,
	streamResolution,
	streamFps,
	freeValues,
}: PlutoniumPageShowcaseProps) {
	const {i18n} = useLingui();
	const tiles = PERK_CARDS.flatMap((card) => {
		const source = perkArtSource(card);
		return source ? [{card, source}] : [];
	});
	if (tiles.length === 0) return null;
	const badge = i18n._(STREAM_BADGE_DESCRIPTOR, {resolution: streamResolution, fps: streamFps});
	return (
		<ul className={styles.gallery} data-flx="premium.plutonium-page.showcase">
			{tiles.map(({card, source}) => {
				const free = freeValues.get(card.perkId);
				return (
					<li key={card.id} className={styles.feature} data-flx={`premium.plutonium-page.showcase.${card.id}`}>
						<div
							className={styles.stage}
							style={{'--pl-ratio': card.width / card.height} as React.CSSProperties}
							data-flx="premium.plutonium-page.showcase.stage"
						>
							<PerkArt
								key={source.kind === 'custom' ? source.url : 'flagship'}
								card={card}
								source={source}
								badge={badge}
								data-flx="premium.plutonium-page.showcase.perk-art"
							/>
						</div>
						<div className={styles.featureText} data-flx="premium.plutonium-page.showcase.text">
							<PlutoniumPageIcon
								name={card.icon}
								className={styles.featureIcon}
								data-flx="premium.plutonium-page.showcase.icon"
							/>
							<div data-flx="premium.plutonium-page.showcase.text-body">
								<p className={styles.featureTitle} data-flx="premium.plutonium-page.showcase.caption">
									{i18n._(card.caption, {size: uploadSize, resolution: streamResolution, fps: streamFps})}
								</p>
								{free && (
									<p className={styles.featureFree} data-flx="premium.plutonium-page.showcase.free">
										{`${i18n._(FREE_COLUMN_DESCRIPTOR)} ${free}`}
									</p>
								)}
							</div>
						</div>
					</li>
				);
			})}
		</ul>
	);
});

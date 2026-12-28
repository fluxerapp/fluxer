// SPDX-License-Identifier: AGPL-3.0-or-later

import {pickBestPreviewFormat} from '@app/features/channel/components/pickers/gif/FavoriteGifTypes';
import {formatDuration} from '@app/features/channel/components/pickers/memes/MediaFormat';
import {PICKER_STILL_CSS_PX} from '@app/features/channel/components/pickers/shared/PickerConstants';
import {isProviderPageUrl} from '@app/features/expressions/utils/GifSlugUtils';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {
	COPY_EXPIRED_DESCRIPTOR,
	FAVORITE_META_DESCRIPTOR,
	FILE_MISSING_DESCRIPTOR,
	KEPT_UNTIL_DESCRIPTOR,
	KIND_SINGULAR,
	LOAD_STALE_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import styles from '@app/features/favorites/components/FavoritesPicker.module.css';
import settingsStyles from '@app/features/favorites/components/FavoritesSettings.module.css';
import {useLocalCopyPreview} from '@app/features/favorites/hooks/useLocalCopyPreview';
import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import FavoriteItems from '@app/features/favorites/state/FavoriteItems';
import FavoritesCopies from '@app/features/favorites/state/FavoritesCopies';
import {favoriteFileSize} from '@app/features/favorites/utils/FavoriteFileSize';
import {TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import Keybind from '@app/features/input/state/InputKeybind';
import {useVideoRecovery} from '@app/features/messaging/hooks/useVideoRecovery';
import AttachmentUrlRefresher, {isOwnAttachmentUrl} from '@app/features/messaging/state/AttachmentUrlRefresher';
import {
	buildAnimatedImageProxyURL,
	buildMediaProxyURL,
	buildStaticGifPreviewURL,
	snapMediaProxyImageSize,
} from '@app/features/messaging/utils/MediaProxyUtils';
import {Button} from '@app/features/ui/button/Button';
import {RecoveringImage} from '@app/features/ui/components/RecoveringImage';
import type {MediaViewerItem} from '@app/features/ui/state/MediaViewer';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import type {FavoriteKind} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {
	GifIcon,
	ImageBrokenIcon,
	ImageIcon,
	LinkIcon,
	MusicNoteIcon,
	PlayIcon,
	StickerIcon,
	VideoCameraIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {type ReactNode, useRef, useState} from 'react';

const VIDEO_FILE = /\.(mp4|webm)(\?|$)/i;

export type IconWeight = 'fill' | 'bold';

export const KIND_ICONS: Record<FavoriteKind, typeof ImageIcon> = {
	image: ImageIcon,
	gif: GifIcon,
	video: VideoCameraIcon,
	sticker: StickerIcon,
	link: LinkIcon,
	audio: MusicNoteIcon,
};

export function kindIconWeight(kind: FavoriteKind): IconWeight {
	return kind === 'link' ? 'bold' : 'fill';
}

export const KindGlyph = ({item, className}: {item: FavoriteItem; className?: string}) => {
	if (item.isUnavailable) {
		return (
			<ImageBrokenIcon weight="fill" className={className} data-flx="favorites.favorite-display.kind-glyph.missing" />
		);
	}
	const Icon = KIND_ICONS[item.kind];
	return (
		<Icon
			weight={kindIconWeight(item.kind)}
			className={className}
			data-flx="favorites.favorite-display.kind-glyph.kind"
		/>
	);
};

export const FavoriteBadge = ({item, showGif = true}: {item: FavoriteItem; showGif?: boolean}) => {
	const {i18n} = useLingui();
	if (item.isUnavailable) return null;
	if (item.kind === 'gif' && showGif) {
		return (
			<span className={styles.badge} aria-hidden="true" data-flx="favorites.favorite-display.badge.gif">
				{i18n._(KIND_SINGULAR.gif)}
			</span>
		);
	}
	if (item.kind === 'link' && item.proxyUrl) {
		return (
			<span className={styles.badge} aria-hidden="true" data-flx="favorites.favorite-display.badge.link">
				<LinkIcon weight="bold" className={styles.badgeIcon} data-flx="favorites.favorite-display.badge.link-icon" />
				{hostOf(item.source.url ?? item.url)}
			</span>
		);
	}
	if (item.kind === 'video') {
		return (
			<span className={styles.badge} aria-hidden="true" data-flx="favorites.favorite-display.badge.video">
				<PlayIcon weight="fill" className={styles.badgeIcon} data-flx="favorites.favorite-display.badge.play-icon" />
				{item.duration ? (
					<span data-flx="favorites.favorite-display.badge.duration">
						{formatDuration(item.duration, getFormattingLocale())}
					</span>
				) : null}
			</span>
		);
	}
	return null;
};

export function freshUrl(url: string): string {
	return AttachmentUrlRefresher.freshWhenReady(url, {refreshUnsigned: true}) ?? '';
}

interface FavoritePreviewSource {
	src: string;
	isVideo: boolean;
	proxied: boolean;
}

export function previewOf(item: FavoriteItem, cssWidth = PICKER_STILL_CSS_PX): FavoritePreviewSource {
	const best = pickBestPreviewFormat(item.media, 'any', {cssWidth});
	if (best) {
		return {
			src: best.format.proxy_src || best.format.src,
			isVideo: VIDEO_FILE.test(best.format.src),
			proxied: Boolean(best.format.proxy_src),
		};
	}
	const proxyUrl = item.proxyUrl && !isProviderPageUrl(item.proxyUrl) ? item.proxyUrl : null;
	const url = isProviderPageUrl(item.url) ? '' : item.url;
	return {
		src: proxyUrl ?? url,
		isVideo: item.contentType.startsWith('video/'),
		proxied: proxyUrl !== null || isOwnAttachmentUrl(url),
	};
}

export function isGifPreview(item: FavoriteItem, preview: FavoritePreviewSource): boolean {
	return !preview.isVideo && item.contentType.toLowerCase().includes('gif');
}

export function favoriteTileSrc(item: FavoriteItem, animate: boolean, cssPx = PICKER_STILL_CSS_PX): string {
	const preview = previewOf(item, cssPx);
	if (preview.isVideo && !preview.proxied) return '';
	const url = freshUrl(preview.src);
	if (!url || !preview.proxied) return url;
	const size = snapMediaProxyImageSize(cssPx);
	if (isGifPreview(item, preview)) {
		return animate ? buildAnimatedImageProxyURL(url, size) : buildStaticGifPreviewURL(url, size);
	}
	return buildMediaProxyURL(url, {format: 'webp', width: size});
}

export function favoriteThumbUrl(item: FavoriteItem): string | null {
	if (item.kind === 'audio' || item.isUnavailable) return null;
	if (item.kind === 'link' && !item.proxyUrl) return null;
	return favoriteTileSrc(item, false) || null;
}

export function favoriteViewerItem(item: FavoriteItem): MediaViewerItem | null {
	if (item.isUnavailable || item.kind === 'audio' || item.kind === 'link') return null;
	const preview = previewOf(item);
	const originalSrc = freshUrl(item.url);
	const src = freshUrl(item.kind === 'gif' ? preview.src : (item.proxyUrl ?? item.url));
	if (!src) return null;
	let type: MediaViewerItem['type'] = 'image';
	if (item.kind === 'video') type = 'video';
	else if (item.kind === 'gif') type = item.contentType.startsWith('video/') || preview.isVideo ? 'gifv' : 'gif';
	return {
		src,
		originalSrc: originalSrc || src,
		naturalWidth: item.width ?? 0,
		naturalHeight: item.height ?? 0,
		type,
		filename: item.name,
		contentType: item.contentType || undefined,
		duration: item.duration ?? undefined,
		animated: item.kind === 'gif',
	};
}

interface VideoFirstFrameProps {
	item: FavoriteItem;
	fallback: ReactNode;
	'data-flx': string;
}

export const VideoFirstFrame = ({item, fallback, 'data-flx': flx}: VideoFirstFrameProps) => {
	const preview = previewOf(item);
	const src = preview.isVideo && !item.isUnavailable ? freshUrl(preview.src) : '';
	const videoRef = useRef<HTMLVideoElement>(null);
	const {attempt, failed, onError, onLoaded} = useVideoRecovery(src, videoRef);
	if (!src) return fallback;
	return (
		<>
			<video
				key={attempt}
				ref={videoRef}
				src={`${src}#t=0.1`}
				preload="metadata"
				muted
				playsInline
				tabIndex={-1}
				onError={onError}
				onLoadedData={onLoaded}
				data-flx={flx}
			/>
			{failed && fallback}
		</>
	);
};

interface FavoriteThumbProps {
	item: FavoriteItem;
	className: string;
	previewLabel?: string;
	onPreview?: (event: React.SyntheticEvent) => void;
}

export const FavoriteThumb = observer(({item, className, previewLabel, onPreview}: FavoriteThumbProps) => {
	const local = useLocalCopyPreview(item);
	const src = local ?? favoriteThumbUrl(item);
	const content = (
		<>
			<KindGlyph item={item} className={settingsStyles.thumbGlyph} data-flx="favorites.settings.thumb.glyph" />
			{src ? (
				<RecoveringImage src={src} alt="" loading="lazy" data-flx="favorites.settings.thumb.image" />
			) : (
				<VideoFirstFrame
					item={item}
					fallback={null}
					data-flx="favorites.favorite-display.favorite-thumb.video-first-frame"
				/>
			)}
		</>
	);
	const thumbClassName = clsx(className, item.isUnavailable && settingsStyles.thumbMissing);
	if (onPreview) {
		return (
			<span
				role="button"
				tabIndex={0}
				className={clsx(thumbClassName, settingsStyles.previewThumb)}
				aria-label={previewLabel}
				onClick={onPreview}
				onKeyDown={(event) => {
					if (event.key === 'Enter' || event.key === ' ') onPreview(event);
				}}
				data-flx="favorites.settings.thumb.preview"
			>
				{content}
			</span>
		);
	}
	return (
		<span className={thumbClassName} data-flx="favorites.settings.thumb">
			{content}
		</span>
	);
});

export function hasFavoritesShortcut(): boolean {
	const combo = Keybind.getByAction('chat_toggle_saved_media').combo;
	return Boolean(combo.key || combo.code);
}

export type FavoriteItemKeyAction = 'rename' | 'remove' | 'activate';

export function favoriteItemKeyAction(event: React.KeyboardEvent): FavoriteItemKeyAction | null {
	if (event.key === 'F2') return 'rename';
	if (event.key === 'Delete' || (event.key === 'Backspace' && (event.metaKey || event.ctrlKey))) return 'remove';
	if (event.key === 'Enter' || event.key === ' ') return 'activate';
	return null;
}

export const FavoritesStaleNotice = observer(
	({className, 'data-flx': flx}: {className?: string; 'data-flx': string}) => {
		const {i18n} = useLingui();
		const [retrying, setRetrying] = useState(false);
		if (!FavoriteItems.loadFailed) return null;
		return (
			<div className={className} data-flx={flx}>
				<WarningAlert
					actions={
						<Button
							variant="secondary"
							small
							submitting={retrying}
							onClick={() => {
								setRetrying(true);
								void FavoriteItemCommands.retryLoad().finally(() => setRetrying(false));
							}}
							data-flx={`${flx}.retry`}
						>
							{i18n._(TRY_AGAIN_DESCRIPTOR)}
						</Button>
					}
					data-flx={`${flx}.alert`}
				>
					{i18n._(LOAD_STALE_DESCRIPTOR)}
				</WarningAlert>
			</div>
		);
	},
);

function hostOf(url: string | null): string | null {
	if (!url) return null;
	try {
		return new URL(url).hostname.replace(/^www\./, '');
	} catch {
		return null;
	}
}

function unavailableLine(i18n: I18n, item: FavoriteItem): string | null {
	if (!item.isUnavailable || FavoritesCopies.sendsFromLocalCopy(item)) return null;
	return i18n._(item.copyExpired ? COPY_EXPIRED_DESCRIPTOR : FILE_MISSING_DESCRIPTOR);
}

export function favoriteMetaLine(i18n: I18n, item: FavoriteItem): string {
	const unavailable = unavailableLine(i18n, item);
	if (unavailable) return unavailable;
	const kind = i18n._(KIND_SINGULAR[item.kind]);
	let detail: string | null = null;
	if (item.kind === 'link') detail = hostOf(item.source.url ?? item.url);
	else if (item.size && item.size > 0) detail = favoriteFileSize(item.size);
	return detail ? i18n._(FAVORITE_META_DESCRIPTOR, {kind, detail}) : kind;
}

export function favoritePickerMetaLine(i18n: I18n, item: FavoriteItem): string {
	const unavailable = unavailableLine(i18n, item);
	if (unavailable) return unavailable;
	const kind = i18n._(KIND_SINGULAR[item.kind]);
	const detail = item.kind === 'link' ? hostOf(item.source.url ?? item.url) : item.tags.slice(0, 3).join(', ');
	return detail ? i18n._(FAVORITE_META_DESCRIPTOR, {kind, detail}) : kind;
}

export function favoriteKeptLine(i18n: I18n, item: FavoriteItem): string | null {
	if (item.keptUntil === null) return null;
	const date = new Date(item.keptUntil).toLocaleDateString(getFormattingLocale(), {
		day: 'numeric',
		month: 'short',
		year: 'numeric',
	});
	return i18n._(KEPT_UNTIL_DESCRIPTOR, {date});
}

export function formatAddedDate(item: FavoriteItem): string {
	const addedAt = new Date(item.favoritedAt);
	return addedAt.toLocaleDateString(getFormattingLocale(), {
		month: 'short',
		day: 'numeric',
		year: addedAt.getFullYear() === new Date().getFullYear() ? undefined : 'numeric',
	});
}

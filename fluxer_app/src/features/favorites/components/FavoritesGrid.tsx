// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {useContextMenuHoverState} from '@app/features/app/hooks/useContextMenuHoverState';
import {isElementHoverable, subscribeHoverResync} from '@app/features/app/hooks/useHover';
import {useShouldAnimate} from '@app/features/app/hooks/useShouldAnimate';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {useGifVideoPool} from '@app/features/channel/components/GifVideoPool';
import {favoriteGifEntryToGif} from '@app/features/channel/components/pickers/gif/GifPickerGridData';
import {GifTileMedia} from '@app/features/channel/components/pickers/gif/GifPickerGridItem';
import {MasonryVirtualGrid} from '@app/features/channel/components/pickers/shared/MasonryVirtualGrid';
import {MASONRY_TILE_SPACING_PX} from '@app/features/channel/components/pickers/shared/PickerConstants';
import {PickerThumbnail} from '@app/features/channel/components/pickers/shared/PickerThumbnail';
import {usePooledVideo} from '@app/features/channel/components/pickers/shared/usePooledVideo';
import {useScrollerViewport} from '@app/features/channel/components/pickers/shared/useScrollerViewport';
import {
	FavoriteBadge,
	favoriteItemKeyAction,
	favoriteTileSrc,
	freshUrl,
	hasFavoritesShortcut,
	isGifPreview,
	KindGlyph,
	previewOf,
} from '@app/features/favorites/components/FavoriteDisplay';
import {
	COPY_EXPIRED_DESCRIPTOR,
	COPY_EXPIRED_HINT_DESCRIPTOR,
	FILE_MISSING_DESCRIPTOR,
	FIRST_FAVORITE_TEXT_DESCRIPTOR,
	FIRST_FAVORITE_TITLE_DESCRIPTOR,
	GOT_IT_DESCRIPTOR,
	NAMED_COPY_EXPIRED_DESCRIPTOR,
	NAMED_FILE_MISSING_DESCRIPTOR,
	OPEN_FAVORITES_DESCRIPTOR,
	RESTORE_ITEM_DESCRIPTOR,
	SEND_FAVORITE_DESCRIPTOR,
	SHOWING_NEWEST_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import styles from '@app/features/favorites/components/FavoritesPicker.module.css';
import {useEscapeLayer} from '@app/features/favorites/hooks/useEscapeLayer';
import {useLocalCopyPreview} from '@app/features/favorites/hooks/useLocalCopyPreview';
import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import FavoritesCopies from '@app/features/favorites/state/FavoritesCopies';
import {favoritesGifEntries} from '@app/features/favorites/utils/FavoriteTargets';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import {Scroller, type ScrollerHandle} from '@app/features/ui/components/Scroller';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {usePrefersReducedMotion} from '@app/features/ui/hooks/usePrefersReducedMotion';
import {KeybindHint} from '@app/features/ui/keybind_hint/KeybindHint';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {appZoomPx, getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {isInsideNonDismissingLayer} from '@app/lib/overlay/DismissGuard';
import {FAVORITE_NAME_MAX_LENGTH, type FavoriteKind} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import {useLingui} from '@lingui/react/macro';
import {ArrowCounterClockwiseIcon, ImageBrokenIcon, LinkIcon, MusicNoteIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useId, useLayoutEffect, useMemo, useRef, useState} from 'react';

export type PickerView = 'all' | 'recent' | FavoriteKind;

const POPOVER_WIDTH_PX = 272;
const POPOVER_INSET_PX = 8;
const POPOVER_ARROW_MIN_LEFT_PX = 10;
const POPOVER_ARROW_HALF_PX = 5;
const HINT_GAP_PX = 10;
const LOAD_MORE_THRESHOLD_PX = 800;
const TILE_MIN_PX = 160;
const LONG_PRESS_MS = 450;
const VIEW_FADE_MS = 120;
const MIN_TILE_ASPECT = 0.4;
const MAX_TILE_ASPECT = 2.5;

function tileAspect(item: FavoriteItem): number {
	if (!item.width || !item.height) return 1;
	return Math.min(MAX_TILE_ASPECT, Math.max(MIN_TILE_ASPECT, item.height / item.width));
}

export const favoriteOptionId = (listId: string, item: FavoriteItem) => `${listId}-${item.renderKey}`;

export interface PopoverPlacement {
	top: number;
	left: number;
	width: number;
	arrowLeft: number;
}

export function placeBelowTile(
	container: HTMLElement,
	tileId: string,
	gap: number,
	maxTop?: number,
): PopoverPlacement | null {
	const tile = container.querySelector<HTMLElement>(`[data-favorite-id="${tileId}"]`);
	if (!tile) return null;
	const remScale = getAppRemScale(container.ownerDocument);
	const inset = POPOVER_INSET_PX * remScale;
	const box = container.getBoundingClientRect();
	const rect = tile.getBoundingClientRect();
	const width = Math.min(POPOVER_WIDTH_PX * remScale, box.width - inset * 2);
	const left = Math.max(inset, Math.min(rect.left - box.left, box.width - width - inset));
	const below = rect.bottom - box.top + gap;
	const top = maxTop === undefined ? below : Math.max(inset, Math.min(below, maxTop));
	const arrowLeft = Math.max(
		POPOVER_ARROW_MIN_LEFT_PX * remScale,
		rect.left - box.left - left + rect.width / 2 - POPOVER_ARROW_HALF_PX * remScale,
	);
	return {top, left, width, arrowLeft};
}

export function popoverFallback(container: HTMLElement): PopoverPlacement {
	const remScale = getAppRemScale(container.ownerDocument);
	const inset = POPOVER_INSET_PX * remScale;
	const width = Math.min(POPOVER_WIDTH_PX * remScale, container.getBoundingClientRect().width - inset * 2);
	return {top: inset, left: inset, width, arrowLeft: POPOVER_ARROW_MIN_LEFT_PX * remScale};
}

const TileMedia = observer(
	({item, hovering, focused, width}: {item: FavoriteItem; hovering: boolean; focused: boolean; width: number}) => {
		const {i18n} = useLingui();
		const videoContainerRef = useRef<HTMLDivElement>(null);
		const videoPool = useGifVideoPool();
		const localPreview = useLocalCopyPreview(item);
		const [posterFailed, setPosterFailed] = useState<string | null>(null);
		const [frameFailed, setFrameFailed] = useState<string | null>(null);
		const [loadedAnimatedSrc, setLoadedAnimatedSrc] = useState<string | null>(null);
		const isAudio = item.kind === 'audio';
		const isGif = item.kind === 'gif';
		const preview = previewOf(item, width);
		const isGifImage = isGifPreview(item, preview);
		const shouldAnimate = useShouldAnimate({
			kind: 'gif',
			isAnimated: !isAudio && !isGif && (preview.isVideo || isGifImage),
			isHovering: hovering,
		});
		const playVideo = !item.isUnavailable && !isAudio && !isGif && preview.isVideo && shouldAnimate && hovering;
		const mediaUrl = freshUrl(preview.src);
		usePooledVideo({
			src: playVideo ? mediaUrl : null,
			containerRef: videoContainerRef,
			videoPool,
			autoPlay: playVideo,
			enabled: playVideo,
			preload: 'auto',
			playbackStartTime: item.kind === 'video' && item.duration ? item.duration / 2 : 0,
		});
		if (item.isUnavailable) {
			const expiredHere = item.copyExpired && !FavoritesCopies.sendsFromLocalCopy(item);
			if (localPreview && !expiredHere) {
				return (
					<div
						className={clsx(styles.tileMedia, !item.copyExpired && styles.missing)}
						data-flx="favorites.favorites-grid.tile-media.missing"
					>
						<img src={localPreview} alt="" data-flx="favorites.favorites-grid.tile-media.local-copy" />
					</div>
				);
			}
			return (
				<div className={styles.tileMedia} data-flx="favorites.favorites-grid.tile-media.unavailable">
					<div className={styles.placeholder} data-flx="favorites.favorites-grid.placeholder">
						<ImageBrokenIcon
							weight="fill"
							className={styles.placeholderIcon}
							data-flx="favorites.favorites-grid.broken-icon"
						/>
						{expiredHere ? (
							<Tooltip
								text={i18n._(COPY_EXPIRED_HINT_DESCRIPTOR)}
								data-flx="favorites.favorites-grid.copy-expired-tooltip"
							>
								<span className={styles.placeholderLabel} data-flx="favorites.favorites-grid.copy-expired">
									{i18n._(COPY_EXPIRED_DESCRIPTOR)}
								</span>
							</Tooltip>
						) : (
							!FavoritesCopies.canRestore(item) && (
								<span className={styles.placeholderLabel} data-flx="favorites.favorites-grid.file-missing">
									{i18n._(FILE_MISSING_DESCRIPTOR)}
								</span>
							)
						)}
					</div>
				</div>
			);
		}
		if (isGif) {
			const gif = favoriteGifEntryToGif(RuntimeConfig.gifProvider, favoritesGifEntries([item])[0]!);
			return (
				<div className={styles.tileMedia} data-flx="favorites.favorites-grid.tile-media.gif">
					<GifTileMedia
						proxySrc={gif.proxy_src}
						mediaSourceUrl={gif.src}
						contentType={gif.contentType ?? ''}
						placeholder={gif.placeholder ?? null}
						alt={item.altText ?? item.name}
						isHovering={hovering}
						isFocused={focused}
						isInViewport={true}
						className={styles.gifMedia}
						data-flx="favorites.favorites-grid.tile-media.gif-media"
					/>
				</div>
			);
		}
		if (item.kind === 'link') {
			return (
				<div className={styles.tileMedia} data-flx="favorites.favorites-grid.tile-media.link">
					{item.proxyUrl ? (
						<PickerThumbnail
							src={favoriteTileSrc(item, width, false)}
							alt=""
							placeholder={item.placeholder}
							data-flx="favorites.favorites-grid.tile-media.link-thumbnail"
						/>
					) : (
						<div className={styles.linkCard} data-flx="favorites.favorites-grid.tile-media.link-card">
							<LinkIcon weight="bold" className={styles.linkCardIcon} data-flx="favorites.favorites-grid.link-icon" />
							<span className={styles.linkCardTitle} data-flx="favorites.favorites-grid.link-title">
								{item.name}
							</span>
						</div>
					)}
				</div>
			);
		}
		if (isAudio) {
			return (
				<div className={styles.tileMedia} data-flx="favorites.favorites-grid.tile-media.audio">
					<div className={styles.glyphCard} data-flx="favorites.favorites-grid.tile-media.audio-card">
						<MusicNoteIcon
							weight="fill"
							className={styles.glyphCardIcon}
							data-flx="favorites.favorites-grid.audio-icon"
						/>
						<span className={styles.glyphCardName} data-flx="favorites.favorites-grid.audio-name">
							{item.name}
						</span>
					</div>
				</div>
			);
		}
		const stillSrc = favoriteTileSrc(item, width, false);
		let media: React.ReactNode;
		if (!preview.isVideo) {
			const animatedSrc = isGifImage && shouldAnimate ? favoriteTileSrc(item, width, true) : null;
			media = (
				<>
					<PickerThumbnail
						src={stillSrc}
						alt={item.altText ?? item.name}
						placeholder={item.placeholder}
						data-flx="favorites.favorites-grid.tile-media.thumbnail"
					/>
					{animatedSrc !== null && animatedSrc !== stillSrc && (
						<img
							src={animatedSrc}
							alt=""
							aria-hidden
							className={styles.animatedLayer}
							style={{visibility: loadedAnimatedSrc === animatedSrc ? 'visible' : 'hidden'}}
							onLoad={() => setLoadedAnimatedSrc(animatedSrc)}
							data-flx="favorites.favorites-grid.tile-media.animated"
						/>
					)}
				</>
			);
		} else {
			let base: React.ReactNode;
			if (posterFailed !== stillSrc) {
				base = (
					<PickerThumbnail
						src={stillSrc}
						alt=""
						placeholder={item.placeholder}
						onError={() => setPosterFailed(stillSrc)}
						data-flx="favorites.favorites-grid.tile-media.poster"
					/>
				);
			} else if (frameFailed !== mediaUrl) {
				base = (
					<video
						src={`${mediaUrl}#t=0.1`}
						preload="metadata"
						muted
						playsInline
						tabIndex={-1}
						onError={() => setFrameFailed(mediaUrl)}
						data-flx="favorites.favorites-grid.tile-media.first-frame"
					/>
				);
			} else {
				base = (
					<div className={styles.glyphCard} data-flx="favorites.favorites-grid.tile-media.video-card">
						<KindGlyph
							item={item}
							className={styles.glyphCardIcon}
							data-flx="favorites.favorites-grid.tile-media.video-glyph"
						/>
					</div>
				);
			}
			media = (
				<div ref={videoContainerRef} className={styles.videoLayer} data-flx="favorites.favorites-grid.video">
					{base}
				</div>
			);
		}
		return (
			<div
				className={clsx(styles.tileMedia, item.kind === 'sticker' && styles.tileMediaContain)}
				data-flx="favorites.favorites-grid.tile-media.media"
			>
				{media}
			</div>
		);
	},
);

const RenameInput = ({
	item,
	onDone,
}: {
	item: FavoriteItem;
	onDone: (item: FavoriteItem, name: string | null) => void;
}) => {
	const inputRef = useRef<HTMLInputElement>(null);
	const doneRef = useRef(false);
	useEffect(() => {
		inputRef.current?.focus();
		inputRef.current?.select();
	}, []);
	const finish = useCallback(
		(value: string | null) => {
			if (doneRef.current) return;
			doneRef.current = true;
			onDone(item, value);
		},
		[item, onDone],
	);
	useEscapeLayer(true, () => finish(null));
	return (
		<input
			ref={inputRef}
			className={styles.captionInput}
			defaultValue={item.name}
			maxLength={FAVORITE_NAME_MAX_LENGTH}
			onClick={(event) => event.stopPropagation()}
			onKeyDown={(event) => {
				event.stopPropagation();
				if (event.key === 'Enter') finish(event.currentTarget.value);
			}}
			onBlur={(event) => finish(event.currentTarget.value)}
			data-flx="favorites.favorites-grid.rename-input"
		/>
	);
};

interface TileProps {
	item: FavoriteItem;
	position: 'absolute' | 'sticky';
	top: number | undefined;
	left: number | undefined;
	right: number | undefined;
	width: number;
	height: number;
	itemKey: string;
	optionId: string;
	selected: boolean;
	reveal: boolean;
	describedBy: string | undefined;
	renaming: boolean;
	onActivate: (item: FavoriteItem, shiftKey: boolean) => void;
	onClickActivate: (item: FavoriteItem, shiftKey: boolean) => void;
	onHover: (item: FavoriteItem) => void;
	onMenu: (item: FavoriteItem, event: React.MouseEvent<HTMLElement>) => void;
	onRename: (item: FavoriteItem) => void;
	onRenameDone: (item: FavoriteItem, name: string | null) => void;
	onRemove: (item: FavoriteItem) => void;
}

const FavoriteTile = observer(
	({
		item,
		position,
		top,
		left,
		right,
		width,
		height,
		itemKey,
		optionId,
		selected,
		reveal,
		describedBy,
		renaming,
		onActivate,
		onClickActivate,
		onHover,
		onMenu,
		onRename,
		onRenameDone,
		onRemove,
	}: TileProps) => {
		const {i18n} = useLingui();
		const [hovering, setHovering] = useState(false);
		const tileRef = useRef<HTMLDivElement>(null);
		const contextMenuOpen = useContextMenuHoverState(tileRef);
		useEffect(
			() =>
				subscribeHoverResync(() => {
					if (!isElementHoverable(tileRef.current)) setHovering(false);
				}),
			[],
		);
		const pressTimer = useRef<number | null>(null);
		const pressedRef = useRef(false);
		const clearPress = useCallback(() => {
			if (pressTimer.current !== null) window.clearTimeout(pressTimer.current);
			pressTimer.current = null;
		}, []);
		useEffect(
			() => () => {
				if (pressTimer.current !== null) window.clearTimeout(pressTimer.current);
			},
			[],
		);
		useEffect(() => {
			if (reveal) tileRef.current?.scrollIntoView({block: 'nearest', inline: 'nearest'});
		}, [reveal]);
		useEffect(() => {
			if (!selected) return;
			const active = document.activeElement;
			if (active instanceof HTMLElement && active !== tileRef.current && active.dataset.gridItem !== undefined) {
				tileRef.current?.focus({preventScroll: true});
			}
		}, [selected]);
		const sendsFromLocalCopy = FavoritesCopies.sendsFromLocalCopy(item);
		const canRestore = FavoritesCopies.canRestore(item) && !item.copyExpired;
		const sending = FavoritesCopies.isSending(item.id);
		let label = i18n._(SEND_FAVORITE_DESCRIPTOR, {name: item.name});
		if (canRestore) label = i18n._(RESTORE_ITEM_DESCRIPTOR, {name: item.name});
		else if (item.copyExpired && !sendsFromLocalCopy) label = i18n._(NAMED_COPY_EXPIRED_DESCRIPTOR, {name: item.name});
		else if (item.isUnavailable && !sendsFromLocalCopy)
			label = i18n._(NAMED_FILE_MISSING_DESCRIPTOR, {name: item.name});
		const handleKeyDown = (event: React.KeyboardEvent<HTMLDivElement>) => {
			if (renaming || event.target !== event.currentTarget) return;
			const action = favoriteItemKeyAction(event);
			if (action === null) return;
			event.preventDefault();
			if (action === 'rename') onRename(item);
			else if (action === 'remove') onRemove(item);
			else onActivate(item, event.shiftKey);
		};
		return (
			<FocusRing offset={-2} data-flx="favorites.favorites-grid.tile.focus-ring">
				<div
					ref={tileRef}
					id={optionId}
					role="option"
					aria-selected={selected}
					tabIndex={-1}
					className={clsx(
						styles.tile,
						selected && styles.tileFocused,
						(item.optimistic || sending) && styles.tileOptimistic,
					)}
					aria-busy={sending || undefined}
					style={{position, top, left, right, width, height}}
					data-grid-item={itemKey}
					data-favorite-id={item.id}
					aria-label={label}
					aria-describedby={describedBy}
					onClick={(event) => {
						if (pressedRef.current) {
							pressedRef.current = false;
							return;
						}
						if (!renaming) onClickActivate(item, event.shiftKey);
					}}
					onKeyDown={handleKeyDown}
					onFocus={() => onHover(item)}
					onContextMenu={(event) => {
						clearPress();
						onMenu(item, event);
					}}
					onPointerDown={(event) => {
						if (event.pointerType !== 'touch') return;
						clearPress();
						pressedRef.current = false;
						const target = event.currentTarget;
						pressTimer.current = window.setTimeout(() => {
							pressTimer.current = null;
							pressedRef.current = true;
							target.dispatchEvent(new MouseEvent('contextmenu', {bubbles: true, cancelable: true}));
						}, LONG_PRESS_MS);
					}}
					onPointerUp={clearPress}
					onPointerCancel={clearPress}
					onPointerEnter={(event) => {
						onHover(item);
						if (event.pointerType !== 'mouse') return;
						setHovering(true);
					}}
					onPointerLeave={() => {
						clearPress();
						setHovering(false);
					}}
					data-flx="favorites.favorites-grid.tile"
				>
					<div className={styles.tileFrame} data-flx="favorites.favorites-grid.tile.frame">
						<TileMedia
							item={item}
							hovering={hovering || contextMenuOpen}
							focused={selected}
							width={width}
							data-flx="favorites.favorites-grid.tile.tile-media"
						/>
						<FavoriteBadge item={item} showGif={false} data-flx="favorites.favorites-grid.tile.badge" />
						{canRestore && (
							<span
								className={styles.restoreButton}
								aria-hidden="true"
								data-flx="favorites.favorites-grid.tile.restore"
							>
								<span className={styles.restoreLabel} data-flx="favorites.favorites-grid.tile.restore.label">
									<ArrowCounterClockwiseIcon
										weight="bold"
										size={remFromPx(16)}
										data-flx="favorites.favorites-grid.tile.restore.icon"
									/>
								</span>
							</span>
						)}
						{renaming && (
							<div className={styles.nameInputOverlay} data-flx="favorites.favorites-grid.tile.rename-overlay">
								<RenameInput item={item} onDone={onRenameDone} data-flx="favorites.favorites-grid.tile.rename-input" />
							</div>
						)}
					</div>
				</div>
			</FocusRing>
		);
	},
);

const FirstFavoriteHint = ({
	placement,
	titleId,
	textId,
	onDismiss,
}: {
	placement: PopoverPlacement;
	titleId: string;
	textId: string;
	onDismiss: () => void;
}) => {
	const {i18n} = useLingui();
	useEscapeLayer(true, onDismiss);
	useEffect(() => {
		const onPointer = (event: PointerEvent) => {
			if (isInsideNonDismissingLayer(event.target)) return;
			if (!(event.target as HTMLElement | null)?.closest?.('[data-favorites-hint]')) onDismiss();
		};
		window.addEventListener('pointerdown', onPointer, true);
		return () => window.removeEventListener('pointerdown', onPointer, true);
	}, [onDismiss]);
	return (
		<div
			className={styles.hint}
			style={{top: placement.top, left: placement.left, width: placement.width}}
			data-favorites-hint
			role="dialog"
			aria-labelledby={titleId}
			aria-describedby={textId}
			data-flx="favorites.favorites-grid.hint"
		>
			<span
				className={styles.hintArrow}
				style={{left: placement.arrowLeft}}
				data-flx="favorites.favorites-grid.hint.arrow"
			/>
			<p id={titleId} className={styles.hintTitle} data-flx="favorites.favorites-grid.hint.title">
				{i18n._(FIRST_FAVORITE_TITLE_DESCRIPTOR)}
			</p>
			<p id={textId} className={styles.hintText} data-flx="favorites.favorites-grid.hint.text">
				{i18n._(FIRST_FAVORITE_TEXT_DESCRIPTOR)}
			</p>
			<div className={styles.hintActions} data-flx="favorites.favorites-grid.hint.actions">
				{!MobileLayout.enabled && hasFavoritesShortcut() ? (
					<span className={styles.hintKeys} data-flx="favorites.favorites-grid.hint.keys">
						{i18n._(OPEN_FAVORITES_DESCRIPTOR)}
						<KeybindHint action="chat_toggle_saved_media" data-flx="favorites.favorites-grid.hint.keybind" />
					</span>
				) : (
					<span data-flx="favorites.favorites-grid.hint.spacer" />
				)}
				<Button small onClick={onDismiss} data-flx="favorites.favorites-grid.hint.got-it">
					{i18n._(GOT_IT_DESCRIPTOR)}
				</Button>
			</div>
		</div>
	);
};

interface GridEntry {
	id: string;
	item: FavoriteItem;
}

interface FavoritesGridProps {
	items: ReadonlyArray<FavoriteItem>;
	listId: string;
	listLabel: string;
	selectedKey: string | null;
	revealSelected: boolean;
	onNavRowSizesChange: (rowSizes: ReadonlyArray<number>) => void;
	view: PickerView;
	resetKey: string;
	touch: boolean;
	hintId: string | null;
	renamingKey: string | null;
	suspended: boolean;
	canLoadMore: boolean;
	partialCount: number | null;
	onLoadMore: () => void;
	onDismissHint: () => void;
	onActivate: (item: FavoriteItem, shiftKey: boolean) => void;
	onHover: (item: FavoriteItem) => void;
	onMenu: (item: FavoriteItem, event: React.MouseEvent<HTMLElement>) => void;
	onRename: (item: FavoriteItem) => void;
	onRenameDone: (item: FavoriteItem, name: string | null) => void;
	onRemove: (item: FavoriteItem) => void;
}

export const FavoritesGrid = observer(
	({
		items,
		listId,
		listLabel,
		selectedKey,
		revealSelected,
		onNavRowSizesChange,
		view,
		resetKey,
		touch,
		hintId,
		renamingKey,
		suspended,
		canLoadMore,
		partialCount,
		onLoadMore,
		onDismissHint,
		onActivate,
		onHover,
		onMenu,
		onRename,
		onRenameDone,
		onRemove,
	}: FavoritesGridProps) => {
		const {i18n} = useLingui();
		const areaRef = useRef<HTMLDivElement>(null);
		const scrollerRef = useRef<ScrollerHandle>(null);
		const [contentSize, setContentSize] = useState<number | null>(null);
		const [hintPlacement, setHintPlacement] = useState<PopoverPlacement | null>(null);
		const placedHintRef = useRef<string | null>(null);
		const hintTitleId = useId();
		const hintTextId = useId();
		const reducedMotion = usePrefersReducedMotion();
		const lastView = useRef(view);
		const {viewportSize, scrollTop, handleScroll, handleResize, jumpToStartEdge} = useScrollerViewport(scrollerRef);
		const zoomLevel = Accessibility.zoomLevel;
		const columns = useMemo(() => {
			const remScale = getAppRemScale(areaRef.current?.ownerDocument);
			const fit = Math.floor((viewportSize.width - MASONRY_TILE_SPACING_PX * remScale) / (TILE_MIN_PX * remScale));
			return Math.max(touch ? 3 : 2, fit);
		}, [viewportSize.width, touch, zoomLevel]);
		const data = useMemo<Array<GridEntry>>(() => items.map((item) => ({id: item.renderKey, item})), [items]);
		const itemKeys = useMemo(() => data.map((entry) => entry.id), [data]);
		const latest = useRef({onActivate, suspended});
		useLayoutEffect(() => {
			latest.current = {onActivate, suspended};
		}, [onActivate, suspended]);
		const pressStartedWhileEditing = useRef(false);
		useEffect(() => {
			const onPointerDown = () => {
				pressStartedWhileEditing.current = latest.current.suspended;
			};
			window.addEventListener('pointerdown', onPointerDown, true);
			return () => window.removeEventListener('pointerdown', onPointerDown, true);
		}, []);
		const activateFromClick = useCallback((item: FavoriteItem, shiftKey: boolean) => {
			if (pressStartedWhileEditing.current) {
				pressStartedWhileEditing.current = false;
				return;
			}
			latest.current.onActivate(item, shiftKey);
		}, []);
		useEffect(() => {
			jumpToStartEdge();
		}, [resetKey, jumpToStartEdge]);
		useLayoutEffect(() => {
			if (lastView.current === view) return;
			lastView.current = view;
			if (!reducedMotion) {
				areaRef.current?.animate([{opacity: 0}, {opacity: 1}], {duration: VIEW_FADE_MS, easing: 'ease-out'});
			}
		}, [view, reducedMotion]);
		useEffect(() => {
			if (!canLoadMore || contentSize === null || viewportSize.height === 0) return;
			if (scrollTop + viewportSize.height >= contentSize - LOAD_MORE_THRESHOLD_PX) onLoadMore();
		}, [scrollTop, viewportSize.height, contentSize, canLoadMore, onLoadMore]);
		useLayoutEffect(() => {
			if (hintId === null || !areaRef.current) {
				placedHintRef.current = null;
				setHintPlacement(null);
				return;
			}
			const placement = placeBelowTile(areaRef.current, hintId, appZoomPx(HINT_GAP_PX, areaRef.current.ownerDocument));
			if (placement === null) return;
			setHintPlacement((current) =>
				current && current.top === placement.top && current.left === placement.left ? current : placement,
			);
			if (placedHintRef.current === hintId) return;
			placedHintRef.current = hintId;
			areaRef.current.querySelector<HTMLElement>(`[data-favorite-id="${hintId}"]`)?.focus({preventScroll: true});
		}, [hintId, items, viewportSize.width, scrollTop, zoomLevel]);
		const tileKeyOf = useCallback((entry: GridEntry) => entry.id, []);
		const tileHeightOf = useCallback(
			(entry: GridEntry, _index: number, laneWidth: number) => Math.round(laneWidth * tileAspect(entry.item)),
			[],
		);
		const handleContentSize = useCallback((size: number) => setContentSize(size), []);
		return (
			<div ref={areaRef} className={styles.gridArea} data-flx="favorites.favorites-grid.area">
				<Scroller
					ref={scrollerRef}
					className={styles.scroller}
					onScroll={handleScroll}
					onResize={handleResize}
					estimatedContentSize={contentSize}
					fade={false}
					key="favorites-grid-scroller"
					data-flx="favorites.favorites-grid.scroller"
				>
					{viewportSize.width > 0 && viewportSize.height > 0 && (
						<div id={listId} role="listbox" aria-label={listLabel} data-flx="favorites.favorites-grid.listbox">
							<MasonryVirtualGrid
								data={data}
								itemKeys={itemKeys}
								columns={columns}
								viewportWidth={viewportSize.width}
								viewportHeight={viewportSize.height}
								scrollTop={scrollTop}
								onContentSizeChange={handleContentSize}
								onNavRowSizesChange={onNavRowSizesChange}
								tileKeyOf={tileKeyOf}
								tileHeightOf={tileHeightOf}
								renderItem={({item: entry, itemKey, coords}) => (
									<FavoriteTile
										key={itemKey}
										item={entry.item}
										position={coords.position}
										top={coords.top}
										left={coords.left}
										right={coords.right}
										width={coords.width}
										height={coords.height}
										itemKey={itemKey}
										optionId={favoriteOptionId(listId, entry.item)}
										selected={selectedKey === entry.id || hintId === entry.item.id}
										reveal={revealSelected && selectedKey === entry.id}
										describedBy={hintId === entry.item.id ? hintTextId : undefined}
										renaming={renamingKey === entry.id}
										onActivate={onActivate}
										onClickActivate={activateFromClick}
										onHover={onHover}
										onMenu={onMenu}
										onRename={onRename}
										onRenameDone={onRenameDone}
										onRemove={onRemove}
										data-flx="favorites.favorites-grid.favorite-tile"
									/>
								)}
								data-flx="favorites.favorites-grid.masonry-virtual-grid"
							/>
						</div>
					)}
					{partialCount !== null && (
						<div className={styles.footerNote} data-flx="favorites.favorites-grid.partial">
							{i18n._(SHOWING_NEWEST_DESCRIPTOR, {count: partialCount.toLocaleString(getFormattingLocale())})}
						</div>
					)}
				</Scroller>
				{hintPlacement && (
					<FirstFavoriteHint
						placement={hintPlacement}
						titleId={hintTitleId}
						textId={hintTextId}
						onDismiss={onDismissHint}
						data-flx="favorites.favorites-grid.first-favorite-hint"
					/>
				)}
			</div>
		);
	},
);

// SPDX-License-Identifier: AGPL-3.0-or-later

import {useSearchInputAutofocus} from '@app/features/app/hooks/useSearchInputAutofocus';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import sharedStyles from '@app/features/channel/components/ExpressionPickerShared.module.css';
import {GifVideoPoolProvider} from '@app/features/channel/components/GifVideoPool';
import {GifPickerLoadingSkeletonGrid} from '@app/features/channel/components/pickers/gif/GifPickerLoadingSkeletonGrid';
import {PickerThumbnail} from '@app/features/channel/components/pickers/shared/PickerThumbnail';
import {PickerSearchAddonButton, PickerSearchInput} from '@app/features/channel/components/shared/PickerSearchInput';
import {usePickerGridKeyboard} from '@app/features/channel/components/shared/usePickerGridKeyboard';
import {
	ExpressionPickerHeaderPortal,
	useExpressionPickerHeaderPortal,
} from '@app/features/expressions/components/popouts/ExpressionPickerPopout';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {exportFavorites, pickAndImportFavorites} from '@app/features/favorites/commands/FavoritesTransferCommands';
import {pickAndUploadFavorites} from '@app/features/favorites/commands/FavoritesUploadCommands';
import {openAddFavoriteLinks} from '@app/features/favorites/components/AddFavoriteLinksModal';
import {
	FavoritesStaleNotice,
	favoritePickerMetaLine,
	favoriteThumbUrl,
	type IconWeight,
	KIND_ICONS,
	KindGlyph,
	kindIconWeight,
} from '@app/features/favorites/components/FavoriteDisplay';
import {type EditorFocus, FavoriteEditorSheet} from '@app/features/favorites/components/FavoriteItemEditor';
import {
	type FavoriteItemActions,
	FavoriteItemMenuContent,
	favoriteItemSheetGroups,
} from '@app/features/favorites/components/FavoriteItemMenu';
import {copiesStatusIcon, copiesStatusText} from '@app/features/favorites/components/FavoritesCopiesStatus';
import {
	FavoritesGrid,
	favoriteOptionId,
	type PickerView,
	type PopoverPlacement,
	placeBelowTile,
	popoverFallback,
} from '@app/features/favorites/components/FavoritesGrid';
import {
	ADD_FROM_LINKS_DESCRIPTOR,
	CHECK_CONNECTION_DESCRIPTOR,
	DROP_LINKS_TO_ADD_DESCRIPTOR,
	DROP_TO_ADD_DESCRIPTOR,
	EDIT_TAGS_DESCRIPTOR,
	EMPTY_HINT_DESKTOP_DESCRIPTOR,
	EMPTY_HINT_TOUCH_DESCRIPTOR,
	EVERY_FAVORITE_IS_PROVIDER_GIF_DESCRIPTOR,
	EXPORT_FAVORITES_DESCRIPTOR,
	FAVORITES_OPTIONS_DESCRIPTOR,
	FAVORITES_SETTINGS_DESCRIPTOR,
	IMPORT_FAVORITES_DESCRIPTOR,
	KIND_LABELS,
	LOAD_FAILED_DESCRIPTOR,
	NO_FAVORITES_YET_DESCRIPTOR,
	NO_RESULTS_DESCRIPTOR,
	PROVIDER_GIFS_HIDDEN_DESCRIPTOR,
	RECENTLY_USED_DESCRIPTOR,
	RESULTS_FOR_DESCRIPTOR,
	SEARCH_FAVORITES_DESCRIPTOR,
	SHOW_PROVIDER_GIFS_DESCRIPTOR,
	SORT_BY_DESCRIPTOR,
	SORT_LABELS,
	TAGS_DESCRIPTOR,
	TAGS_PLACEHOLDER_DESCRIPTOR,
	TRY_ANOTHER_SEARCH_DESCRIPTOR,
	TRY_ANOTHER_WORD_DESCRIPTOR,
	TYPE_DESCRIPTOR,
	UPLOAD_FILES_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import styles from '@app/features/favorites/components/FavoritesPicker.module.css';
import {useEscapeLayer} from '@app/features/favorites/hooks/useEscapeLayer';
import {useFavoritesDrop} from '@app/features/favorites/hooks/useFavoritesDrop';
import {useFavoritesRemote} from '@app/features/favorites/hooks/useFavoritesRemote';
import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import FavoriteItems, {
	FAVORITE_SORTS,
	type FavoriteKindFilter,
	type FavoriteSort,
	filterFavoriteItems,
	mergeFavoritesResults,
	sortFavoriteItems,
} from '@app/features/favorites/state/FavoriteItems';
import FavoritesCopies from '@app/features/favorites/state/FavoritesCopies';
import FavoritesIntro from '@app/features/favorites/state/FavoritesIntro';
import FavoritesPickerSettings from '@app/features/favorites/state/FavoritesPickerSettings';
import {parseTags, sameTags} from '@app/features/favorites/utils/FavoriteTags';
import {
	DONE_DESCRIPTOR,
	FAVORITES_DESCRIPTOR,
	TRY_AGAIN_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {AppStorageKey} from '@app/features/platform/state/AppStorageKeys';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {CheckboxItem, SubMenu} from '@app/features/ui/action_menu/ContextMenu';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import {MenuItemRadio} from '@app/features/ui/action_menu/MenuItemRadio';
import {Button} from '@app/features/ui/button/Button';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {Input} from '@app/features/ui/components/form/FormInput';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {MenuBottomSheet, type MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';
import {openFavoritesSettings} from '@app/features/user/commands/UserSettingsModalCommands';
import {isInsideNonDismissingLayer} from '@app/lib/overlay/DismissGuard';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {
	ClockCounterClockwiseIcon,
	EyeSlashIcon,
	FileArrowUpIcon,
	GearSixIcon,
	type ImageIcon,
	LinkIcon,
	MagnifyingGlassIcon,
	SlidersHorizontalIcon,
	StarIcon,
	TrayArrowDownIcon,
	TrayArrowUpIcon,
	WarningCircleIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useId, useMemo, useRef, useState} from 'react';

const TAG_EDITOR_PX = 148;
const TAG_EDITOR_GAP_PX = 6;

interface GridSelection {
	key: string;
	reveal: boolean;
	scope: string;
}

const sameSizes = (a: ReadonlyArray<number>, b: ReadonlyArray<number>) =>
	a.length === b.length && a.every((size, index) => size === b[index]);

interface FavoritesCollectionProps {
	onClose?: () => void;
}

function readSort(): FavoriteSort {
	const value = AppStorage.getItem(AppStorageKey.FAVORITES_PICKER_SORT);
	return FAVORITE_SORTS.find((sort) => sort === value) ?? 'added';
}

function viewIcon(view: PickerView): typeof ImageIcon {
	if (view === 'all') return StarIcon;
	if (view === 'recent') return ClockCounterClockwiseIcon;
	return KIND_ICONS[view];
}

function viewIconWeight(view: PickerView): IconWeight {
	return view === 'all' || view === 'recent' ? 'fill' : kindIconWeight(view);
}

function viewLabel(i18n: I18n, view: PickerView): string {
	return i18n._(view === 'recent' ? RECENTLY_USED_DESCRIPTOR : KIND_LABELS[view]);
}

const TagsEditor = ({
	item,
	placement,
	onClose,
}: {
	item: FavoriteItem;
	placement: PopoverPlacement;
	onClose: () => void;
}) => {
	const {i18n} = useLingui();
	const [value, setValue] = useState(item.tags.join(', '));
	const valueRef = useRef(value);
	const doneRef = useRef(false);
	const rootRef = useRef<HTMLDivElement>(null);
	const inputRef = useRef<HTMLInputElement>(null);
	const finish = useCallback(
		(save: boolean) => {
			if (doneRef.current) return;
			doneRef.current = true;
			const tags = parseTags(valueRef.current);
			if (save && !sameTags(tags, item.tags)) void FavoriteItemCommands.edit(i18n, item, {tags});
			onClose();
		},
		[i18n, item, onClose],
	);
	useEscapeLayer(true, () => finish(false));
	useEffect(() => {
		inputRef.current?.focus();
		const onPointer = (event: PointerEvent) => {
			if (isInsideNonDismissingLayer(event.target)) return;
			if (!rootRef.current?.contains(event.target as Node | null)) finish(true);
		};
		window.addEventListener('pointerdown', onPointer, true);
		return () => window.removeEventListener('pointerdown', onPointer, true);
	}, [finish]);
	return (
		<div
			ref={rootRef}
			role="dialog"
			aria-label={i18n._(EDIT_TAGS_DESCRIPTOR)}
			className={styles.tagEditor}
			style={{top: placement.top, left: placement.left, width: placement.width}}
			data-flx="favorites.favorites-collection.tags-editor"
		>
			<Input
				ref={inputRef}
				label={i18n._(TAGS_DESCRIPTOR)}
				value={value}
				placeholder={i18n._(TAGS_PLACEHOLDER_DESCRIPTOR)}
				onChange={(event) => {
					valueRef.current = event.target.value;
					setValue(event.target.value);
				}}
				onKeyDown={(event) => {
					event.stopPropagation();
					if (event.key === 'Enter') finish(true);
				}}
				onBlur={(event) => {
					if (!rootRef.current?.contains(event.relatedTarget as Node | null)) finish(true);
				}}
				data-flx="favorites.favorites-collection.tags-editor.input"
			/>
			<div className={styles.tagEditorActions} data-flx="favorites.favorites-collection.tags-editor.actions">
				<Button
					variant="secondary"
					small
					onClick={() => finish(true)}
					data-flx="favorites.favorites-collection.tags-editor.done"
				>
					{i18n._(DONE_DESCRIPTOR)}
				</Button>
			</div>
		</div>
	);
};

const CopiesStatusRow = observer(() => {
	const {i18n} = useLingui();
	const status = FavoritesCopies.status;
	const text = copiesStatusText(i18n, status);
	const Icon = copiesStatusIcon(status.state);
	const busy = text.tone === 'busy';
	return (
		<div className={styles.menuStatus} data-flx="favorites.favorites-collection.copies-status">
			<span className={styles.menuStatusIcon} data-flx="favorites.favorites-collection.copies-status.icon">
				<Icon
					weight={busy ? 'bold' : 'fill'}
					size={remFromPx(18)}
					className={clsx(busy && styles.busyIcon)}
					data-flx="favorites.favorites-collection.copies-status.glyph"
				/>
			</span>
			<span className={styles.menuStatusText} data-flx="favorites.favorites-collection.copies-status.text">
				<span className={styles.menuStatusTitle} data-flx="favorites.favorites-collection.copies-status.title">
					{text.title}
				</span>
				<span className={styles.menuStatusDetail} data-flx="favorites.favorites-collection.copies-status.detail">
					{text.detail}
				</span>
			</span>
		</div>
	);
});

const DesktopPickerMenu = observer(
	({sort, onSort, onClose}: {sort: FavoriteSort; onSort: (sort: FavoriteSort) => void; onClose: () => void}) => {
		const {i18n} = useLingui();
		return (
			<>
				<MenuGroup data-flx="favorites.favorites-collection.menu.sort-group">
					<SubMenu
						label={i18n._(SORT_BY_DESCRIPTOR)}
						hint={i18n._(SORT_LABELS[sort])}
						render={() => (
							<MenuGroup data-flx="favorites.favorites-collection.menu.sort-options">
								{FAVORITE_SORTS.map((option) => (
									<MenuItemRadio
										key={option}
										selected={sort === option}
										onSelect={() => onSort(option)}
										closeOnSelect
										data-flx="favorites.favorites-collection.menu.sort-option"
									>
										{i18n._(SORT_LABELS[option])}
									</MenuItemRadio>
								))}
							</MenuGroup>
						)}
						data-flx="favorites.favorites-collection.menu.sort"
					/>
					{RuntimeConfig.gifEnabled && (
						<CheckboxItem
							checked={FavoritesPickerSettings.showProviderGifs}
							onCheckedChange={FavoritesPickerSettings.setShowProviderGifs}
							data-flx="favorites.favorites-collection.menu.show-provider-gifs"
						>
							{i18n._(SHOW_PROVIDER_GIFS_DESCRIPTOR, {gifProviderName: RuntimeConfig.gifProviderDisplayName})}
						</CheckboxItem>
					)}
				</MenuGroup>
				<MenuGroup data-flx="favorites.favorites-collection.menu.add-group">
					<MenuItem
						icon={
							<FileArrowUpIcon
								weight="fill"
								size={remFromPx(20)}
								data-flx="favorites.favorites-collection.menu.upload-icon"
							/>
						}
						onClick={() => {
							onClose();
							pickAndUploadFavorites(i18n);
						}}
						data-flx="favorites.favorites-collection.menu.upload"
					>
						{i18n._(UPLOAD_FILES_DESCRIPTOR)}
					</MenuItem>
					<MenuItem
						icon={
							<LinkIcon
								weight="bold"
								size={remFromPx(20)}
								data-flx="favorites.favorites-collection.menu.add-link-icon"
							/>
						}
						onClick={() => {
							onClose();
							openAddFavoriteLinks();
						}}
						data-flx="favorites.favorites-collection.menu.add-link"
					>
						{i18n._(ADD_FROM_LINKS_DESCRIPTOR)}
					</MenuItem>
				</MenuGroup>
				<MenuGroup data-flx="favorites.favorites-collection.menu.transfer-group">
					<MenuItem
						icon={
							<TrayArrowUpIcon
								weight="fill"
								size={remFromPx(20)}
								data-flx="favorites.favorites-collection.menu.export-icon"
							/>
						}
						disabled={FavoriteItems.total === 0}
						onClick={() => {
							onClose();
							void exportFavorites(i18n, undefined, {progressToast: true});
						}}
						data-flx="favorites.favorites-collection.menu.export"
					>
						{i18n._(EXPORT_FAVORITES_DESCRIPTOR)}
					</MenuItem>
					<MenuItem
						icon={
							<TrayArrowDownIcon
								weight="fill"
								size={remFromPx(20)}
								data-flx="favorites.favorites-collection.menu.import-icon"
							/>
						}
						onClick={() => {
							onClose();
							pickAndImportFavorites(i18n, {progressToast: true});
						}}
						data-flx="favorites.favorites-collection.menu.import"
					>
						{i18n._(IMPORT_FAVORITES_DESCRIPTOR)}
					</MenuItem>
				</MenuGroup>
				<MenuGroup data-flx="favorites.favorites-collection.menu.manage-group">
					<MenuItem
						icon={
							<GearSixIcon
								weight="fill"
								size={remFromPx(20)}
								data-flx="favorites.favorites-collection.menu.gear-icon"
							/>
						}
						onClick={() => {
							onClose();
							openFavoritesSettings();
						}}
						data-flx="favorites.favorites-collection.menu.manage"
					>
						{i18n._(FAVORITES_SETTINGS_DESCRIPTOR)}
					</MenuItem>
				</MenuGroup>
				{FavoritesCopies.available && (
					<MenuGroup data-flx="favorites.favorites-collection.menu.status-group">
						<MenuItem
							onClick={() => {
								onClose();
								openFavoritesSettings();
							}}
							data-flx="favorites.favorites-collection.menu.status"
						>
							<CopiesStatusRow data-flx="favorites.favorites-collection.menu.copies-status-row" />
						</MenuItem>
					</MenuGroup>
				)}
			</>
		);
	},
);

function touchMenuGroups(
	i18n: I18n,
	{
		sort,
		onSort,
		view,
		onView,
		views,
		onClose,
	}: {
		sort: FavoriteSort;
		onSort: (sort: FavoriteSort) => void;
		view: PickerView;
		onView: (view: PickerView) => void;
		views: ReadonlyArray<PickerView>;
		onClose: () => void;
	},
): Array<MenuGroupType> {
	const close = (run: () => void) => () => {
		onClose();
		run();
	};
	return [
		{
			items: [
				{
					label: i18n._(SORT_BY_DESCRIPTOR),
					items: FAVORITE_SORTS.map((option) => ({
						label: i18n._(SORT_LABELS[option]),
						selected: sort === option,
						onSelect: () => onSort(option),
					})),
				},
				{
					label: i18n._(TYPE_DESCRIPTOR),
					items: views.map((option) => ({
						label: viewLabel(i18n, option),
						selected: view === option,
						onSelect: () => onView(option),
					})),
				},
				...(RuntimeConfig.gifEnabled
					? [
							{
								label: i18n._(SHOW_PROVIDER_GIFS_DESCRIPTOR, {gifProviderName: RuntimeConfig.gifProviderDisplayName}),
								checked: FavoritesPickerSettings.showProviderGifs,
								onChange: FavoritesPickerSettings.setShowProviderGifs,
							},
						]
					: []),
			],
		},
		{
			items: [
				{
					icon: (
						<FileArrowUpIcon
							weight="fill"
							size={remFromPx(20)}
							data-flx="favorites.favorites-collection.sheet.upload-icon"
						/>
					),
					label: i18n._(UPLOAD_FILES_DESCRIPTOR),
					onClick: close(() => pickAndUploadFavorites(i18n)),
				},
				{
					icon: (
						<LinkIcon
							weight="bold"
							size={remFromPx(20)}
							data-flx="favorites.favorites-collection.sheet.add-link-icon"
						/>
					),
					label: i18n._(ADD_FROM_LINKS_DESCRIPTOR),
					onClick: close(openAddFavoriteLinks),
				},
			],
		},
		{
			items: [
				{
					icon: (
						<TrayArrowUpIcon
							weight="fill"
							size={remFromPx(20)}
							data-flx="favorites.favorites-collection.sheet.export-icon"
						/>
					),
					label: i18n._(EXPORT_FAVORITES_DESCRIPTOR),
					disabled: FavoriteItems.total === 0,
					onClick: close(() => void exportFavorites(i18n, undefined, {progressToast: true})),
				},
				{
					icon: (
						<TrayArrowDownIcon
							weight="fill"
							size={remFromPx(20)}
							data-flx="favorites.favorites-collection.sheet.import-icon"
						/>
					),
					label: i18n._(IMPORT_FAVORITES_DESCRIPTOR),
					onClick: close(() => pickAndImportFavorites(i18n, {progressToast: true})),
				},
			],
		},
		{
			items: [
				{
					icon: (
						<GearSixIcon weight="fill" size={remFromPx(20)} data-flx="favorites.favorites-collection.sheet.gear-icon" />
					),
					label: i18n._(FAVORITES_SETTINGS_DESCRIPTOR),
					onClick: close(openFavoritesSettings),
				},
			],
		},
	];
}

const INSPECTOR_THUMB_PX = 32;

const Inspector = observer(({item}: {item: FavoriteItem | null}) => {
	const {i18n} = useLingui();
	const [failedThumb, setFailedThumb] = useState<string | null>(null);
	if (!item) return <div className={styles.inspector} data-flx="favorites.favorites-collection.inspector.empty" />;
	const thumb = favoriteThumbUrl(item, INSPECTOR_THUMB_PX);
	return (
		<div className={styles.inspector} data-flx="favorites.favorites-collection.inspector">
			<span className={styles.inspectorThumb} data-flx="favorites.favorites-collection.inspector.thumb">
				{(!thumb || failedThumb === thumb) && (
					<KindGlyph
						item={item}
						className={styles.inspectorGlyph}
						data-flx="favorites.favorites-collection.inspector.glyph"
					/>
				)}
				{thumb && failedThumb !== thumb && (
					<PickerThumbnail
						key={thumb}
						src={thumb}
						alt=""
						placeholder={item.placeholder}
						onError={() => setFailedThumb(thumb)}
						data-flx="favorites.favorites-collection.inspector.thumb-image"
					/>
				)}
			</span>
			<span className={styles.inspectorText} data-flx="favorites.favorites-collection.inspector.text">
				<span className={styles.inspectorName} data-flx="favorites.favorites-collection.inspector.name">
					{item.name}
				</span>
				<span className={styles.inspectorMeta} data-flx="favorites.favorites-collection.inspector.meta">
					{favoritePickerMetaLine(i18n, item)}
				</span>
			</span>
		</div>
	);
});

const PickerEmptyState = ({
	icon,
	title,
	text,
	action,
	'data-flx': flx,
}: {
	icon: React.ReactNode;
	title: string;
	text?: string;
	action?: React.ReactNode;
	'data-flx': string;
}) => (
	<div className={sharedStyles.emptyState} data-flx={flx}>
		<div className={sharedStyles.emptyStateContent} data-flx={`${flx}.content`}>
			{icon}
			<div className={sharedStyles.emptyStateTextContainer} data-flx={`${flx}.text-box`}>
				<h3 className={sharedStyles.emptyStateTitle} data-flx={`${flx}.title`}>
					{title}
				</h3>
				{text && (
					<p className={clsx(sharedStyles.emptyStateDescription, styles.emptyDescription)} data-flx={`${flx}.text`}>
						{text}
					</p>
				)}
			</div>
			{action && (
				<div className={styles.emptyActions} data-flx={`${flx}.actions`}>
					{action}
				</div>
			)}
		</div>
	</div>
);

const LoadFailed = ({onRetry}: {onRetry: () => Promise<void>}) => {
	const {i18n} = useLingui();
	const [retrying, setRetrying] = useState(false);
	return (
		<PickerEmptyState
			icon={
				<WarningCircleIcon
					weight="fill"
					className={sharedStyles.emptyStateIcon}
					data-flx="favorites.favorites-collection.load-failed.icon"
				/>
			}
			title={i18n._(LOAD_FAILED_DESCRIPTOR)}
			text={i18n._(CHECK_CONNECTION_DESCRIPTOR)}
			action={
				<Button
					variant="secondary"
					small
					submitting={retrying}
					onClick={() => {
						setRetrying(true);
						void onRetry().finally(() => setRetrying(false));
					}}
					data-flx="favorites.favorites-collection.load-failed.retry"
				>
					{i18n._(TRY_AGAIN_DESCRIPTOR)}
				</Button>
			}
			data-flx="favorites.favorites-collection.load-failed"
		/>
	);
};

const FavoritesPicker = observer(({onClose}: FavoritesCollectionProps) => {
	const {i18n} = useLingui();
	const touch = MobileLayout.enabled;
	const headerPortal = useExpressionPickerHeaderPortal();
	const hasHeaderPortal = Boolean(headerPortal?.headerPortalElement);
	const [query, setQuery] = useState('');
	const [chosenView, setChosenView] = useState<PickerView>('all');
	const [sort, setSortState] = useState<FavoriteSort>(readSort);
	const [selection, setSelection] = useState<GridSelection | null>(null);
	const [navRowSizes, setNavRowSizes] = useState<ReadonlyArray<number>>([]);
	const listId = useId();
	const [renamingKey, setRenamingKey] = useState<string | null>(null);
	const [tagEditor, setTagEditor] = useState<{key: string; placement: PopoverPlacement} | null>(null);
	const [hintId, setHintId] = useState<string | null>(null);
	const [sheet, setSheet] = useState<'menu' | {key: string} | null>(null);
	const [editing, setEditing] = useState<{key: string; focus: EditorFocus} | null>(null);
	const [menuOpen, setMenuOpen] = useState(false);
	const showProviderGifs = FavoritesPickerSettings.showProviderGifs;
	const allItems = useMemo(
		() => FavoritesPickerSettings.collectionItems(FavoriteItems.items),
		[FavoriteItems.items, showProviderGifs],
	);
	const hasUsed = useMemo(() => allItems.some((item) => item.lastUsedAt !== null), [allItems]);
	const hasGifs = useMemo(() => allItems.some((item) => item.kind === 'gif'), [allItems]);
	const views: Array<PickerView> = [
		'all',
		...(hasUsed ? (['recent'] as const) : []),
		...FavoriteItems.presentKinds.filter((kind) => kind !== 'gif' || hasGifs),
	];
	const view: PickerView = views.includes(chosenView) ? chosenView : 'all';
	const inputRef = useRef<HTMLInputElement>(null);
	const rootRef = useRef<HTMLDivElement>(null);
	const mainRef = useRef<HTMLDivElement>(null);
	const dropping = useFavoritesDrop(rootRef);
	useSearchInputAutofocus(inputRef);
	useEffect(() => {
		void FavoriteItemCommands.ensureLoaded();
	}, []);
	const setSort = useCallback((next: FavoriteSort) => {
		setSortState(next);
		AppStorage.setItem(AppStorageKey.FAVORITES_PICKER_SORT, next);
	}, []);
	const kindFilter: FavoriteKindFilter = view === 'all' || view === 'recent' ? 'all' : view;
	const searching = query.trim().length > 0;
	const filterQuery = searching ? query : '';
	const remote = useFavoritesRemote({enabled: !FavoriteItems.isComplete, query, kind: kindFilter});
	const items = useMemo(() => {
		const pool = view === 'recent' ? allItems.filter((item) => item.lastUsedAt !== null) : allItems;
		const merged = mergeFavoritesResults(
			filterFavoriteItems(pool, {kind: kindFilter, query: filterQuery}),
			FavoritesPickerSettings.collectionItems(remote.items),
		);
		return filterQuery ? merged : sortFavoriteItems(merged, view === 'recent' ? 'used' : sort);
	}, [allItems, view, kindFilter, filterQuery, sort, remote.items, showProviderGifs]);
	const itemByKey = useMemo(() => new Map(items.map((item) => [item.renderKey, item])), [items]);
	const selectionScope = `${view}|${query}|${sort}`;
	const activeSelection = selection?.scope === selectionScope ? selection : null;
	const selectedItem = (activeSelection ? itemByKey.get(activeSelection.key) : undefined) ?? items[0] ?? null;
	const gridRows = useMemo(() => {
		const rows: Array<ReadonlyArray<FavoriteItem>> = [];
		let start = 0;
		for (const size of navRowSizes) {
			rows.push(items.slice(start, start + size));
			start += size;
		}
		return start === items.length ? rows : [];
	}, [items, navRowSizes]);
	const sections = useMemo(() => gridRows.map((row) => row.length), [gridRows]);
	const selectedRow = selectedItem ? gridRows.findIndex((row) => row.includes(selectedItem)) : -1;
	const selectedColumn = selectedRow >= 0 && selectedItem ? gridRows[selectedRow]!.indexOf(selectedItem) : -1;
	const handleNavRowSizes = useCallback(
		(next: ReadonlyArray<number>) => setNavRowSizes((current) => (sameSizes(current, next) ? current : next)),
		[],
	);

	const intro = FavoritesIntro.pendingItemId;
	useEffect(() => {
		if (intro === null || FavoriteItems.status !== 'loaded') return;
		const claimed = FavoritesIntro.claimForPicker();
		if (claimed === null) return;
		setQuery('');
		setChosenView('all');
		setSort('added');
		setHintId(claimed);
	}, [intro, FavoriteItems.status, setSort]);
	useEffect(() => {
		if (hintId !== null && FavoriteItems.get(hintId) === null) setHintId(null);
	}, [hintId, allItems]);
	const dismissHint = useCallback(() => {
		setHintId(null);
		FavoritesIntro.dismiss();
	}, []);
	const focusTile = useCallback((id: string) => {
		requestAnimationFrame(() => {
			const active = document.activeElement;
			if (active && active !== document.body) return;
			mainRef.current?.querySelector<HTMLElement>(`[data-favorite-id="${id}"]`)?.focus({preventScroll: true});
		});
	}, []);

	const startRename = useCallback(
		(item: FavoriteItem) => {
			setTagEditor(null);
			if (touch) setEditing({key: item.renderKey, focus: {field: 'name'}});
			else setRenamingKey(item.renderKey);
		},
		[touch],
	);
	const finishRename = useCallback(
		(item: FavoriteItem, name: string | null) => {
			setRenamingKey(null);
			const trimmed = name?.trim();
			if (trimmed && trimmed !== item.name) void FavoriteItemCommands.edit(i18n, item, {name: trimmed});
			focusTile(item.id);
		},
		[i18n, focusTile],
	);
	const startTags = useCallback(
		(item: FavoriteItem) => {
			setRenamingKey(null);
			if (touch) {
				setEditing({key: item.renderKey, focus: {field: 'tags'}});
				return;
			}
			const main = mainRef.current;
			if (!main) return;
			const remScale = getAppRemScale(main.ownerDocument);
			const maxTop = main.getBoundingClientRect().height - (TAG_EDITOR_PX + 8) * remScale;
			const placement = placeBelowTile(main, item.id, TAG_EDITOR_GAP_PX * remScale, maxTop) ?? popoverFallback(main);
			setTagEditor({key: item.renderKey, placement});
		},
		[touch],
	);
	const activate = useCallback(
		(item: FavoriteItem, shiftKey: boolean) => {
			if (hintId !== null) dismissHint();
			if (item.isUnavailable && !item.copyExpired) {
				if (FavoritesCopies.canUploadAgain(item)) void FavoritesCopies.uploadAgain(item);
				else if (FavoritesCopies.canRestore(item)) void FavoritesCopies.restore(i18n, item);
				return;
			}
			FavoritesCopies.sendItem(item, {shiftKey, onClose});
		},
		[hintId, dismissHint, i18n, onClose],
	);
	const remove = useCallback(
		(item: FavoriteItem) => {
			const index = items.findIndex((entry) => entry.renderKey === item.renderKey);
			const next = items[index + 1] ?? items[index - 1];
			void FavoriteItemCommands.unfavorite(i18n, item);
			if (next) focusTile(next.id);
		},
		[items, i18n, focusTile],
	);
	const handleHover = useCallback(
		(item: FavoriteItem) => setSelection({key: item.renderKey, reveal: false, scope: selectionScope}),
		[selectionScope],
	);
	const handleGridSelect = useCallback(
		(row: number | null, column: number | null, event?: React.KeyboardEvent) => {
			const item = row === null || column === null ? undefined : gridRows[row]?.[column];
			if (item) activate(item, event?.shiftKey ?? false);
		},
		[gridRows, activate],
	);
	const handleGridSelectionChange = useCallback(
		(row: number, column: number, reveal = false) => {
			const item = gridRows[row]?.[column];
			if (item) setSelection({key: item.renderKey, reveal, scope: selectionScope});
		},
		[gridRows, selectionScope],
	);
	const handleSearchKeyDown = usePickerGridKeyboard({
		selectedRow,
		selectedColumn,
		sections,
		onSelect: handleGridSelect,
		onSelectionChange: handleGridSelectionChange,
	});
	const actionsFor = useCallback(
		(item: FavoriteItem): FavoriteItemActions => ({
			onSend: () => FavoritesCopies.sendItem(item, {shiftKey: false, autoSend: true, onClose}),
			onRename: () => startRename(item),
			onEditTags: () => startTags(item),
		}),
		[onClose, startRename, startTags],
	);
	const openTileMenu = useCallback(
		(item: FavoriteItem, event: React.MouseEvent<HTMLElement>) => {
			if (touch) {
				event.preventDefault();
				setSheet({key: item.renderKey});
				return;
			}
			ContextMenuCommands.openFromEvent(event, ({onClose: closeMenu}) => (
				<FavoriteItemMenuContent
					i18n={i18n}
					item={item}
					actions={actionsFor(item)}
					onClose={closeMenu}
					data-flx="favorites.favorites-collection.tile-menu"
				/>
			));
		},
		[touch, i18n, actionsFor],
	);
	const openMenu = (event: React.MouseEvent<HTMLButtonElement>) => {
		if (touch) {
			setSheet('menu');
			return;
		}
		setMenuOpen(true);
		ContextMenuCommands.openFromElementBottomRight(
			event,
			({onClose: closeMenu}) => (
				<DesktopPickerMenu
					sort={sort}
					onSort={setSort}
					onClose={closeMenu}
					data-flx="favorites.favorites-collection.picker-menu"
				/>
			),
			{onClose: () => setMenuOpen(false)},
		);
	};
	const closeEditor = useCallback(() => setEditing(null), []);
	const closeTags = useCallback(() => {
		const item = tagEditor ? itemByKey.get(tagEditor.key) : undefined;
		if (item) focusTile(item.id);
		setTagEditor(null);
	}, [tagEditor, itemByKey, focusTile]);
	const editingItem = editing ? (itemByKey.get(editing.key) ?? null) : null;
	useEffect(() => {
		if (editing !== null && editingItem === null) setEditing(null);
	}, [editing, editingItem]);
	const sheetItem = sheet !== null && sheet !== 'menu' ? (itemByKey.get(sheet.key) ?? null) : null;
	const tagItem = tagEditor ? (itemByKey.get(tagEditor.key) ?? null) : null;
	const failed = FavoriteItems.loadFailed && FavoriteItems.status !== 'loaded';
	const loading = !failed && (FavoriteItems.status !== 'loaded' || FavoriteItems.state?.ready === false);
	const needsMorePages = !loading && !failed && items.length === 0 && !remote.exhausted;
	useEffect(() => {
		if (needsMorePages && !remote.failed) remote.loadMore();
	}, [needsMorePages, remote.failed, remote.loadMore]);
	const providerGifsHidden =
		!showProviderGifs &&
		allItems.length === 0 &&
		items.length === 0 &&
		remote.exhausted &&
		FavoriteItems.items.length > 0;
	const totalEmpty = !loading && FavoriteItems.items.length === 0 && remote.items.length === 0 && query.length === 0;
	const showRail = !touch;

	const headerRow = (
		<div className={styles.header} data-flx="favorites.favorites-collection.header">
			<PickerSearchInput
				value={query}
				onChange={setQuery}
				placeholder={i18n._(SEARCH_FAVORITES_DESCRIPTOR)}
				inputRef={inputRef}
				onKeyDown={handleSearchKeyDown}
				controlsId={listId}
				activeDescendantId={selectedItem ? favoriteOptionId(listId, selectedItem) : undefined}
				trailingAddon={
					<PickerSearchAddonButton
						icon={SlidersHorizontalIcon}
						label={i18n._(FAVORITES_OPTIONS_DESCRIPTOR)}
						active={menuOpen}
						hasPopup="menu"
						onClick={openMenu}
						data-flx="favorites.favorites-collection.header.menu-button"
					/>
				}
				data-flx="favorites.favorites-collection.header.search-input"
			/>
		</div>
	);
	const headerElement = hasHeaderPortal ? (
		<ExpressionPickerHeaderPortal data-flx="favorites.favorites-collection.header-portal">
			{headerRow}
		</ExpressionPickerHeaderPortal>
	) : (
		<div className={styles.headerInline} data-flx="favorites.favorites-collection.header-wrap">
			{headerRow}
		</div>
	);

	let sectionHead: React.ReactNode = null;
	if (!loading && !failed && !totalEmpty && items.length > 0 && searching) {
		sectionHead = (
			<div className={styles.sectionHead} data-flx="favorites.favorites-collection.section-head">
				<span className={styles.sectionHeadText} data-flx="favorites.favorites-collection.section-title">
					{i18n._(RESULTS_FOR_DESCRIPTOR, {count: items.length, query: query.trim()})}
				</span>
			</div>
		);
	}

	const skeleton = (
		<div className={styles.gridArea} data-flx="favorites.favorites-collection.loading">
			<GifPickerLoadingSkeletonGrid
				blobClassName={styles.skeletonBlob}
				data-flx="favorites.favorites-collection.skeleton"
			/>
		</div>
	);
	let body: React.ReactNode;
	if (failed) {
		body = (
			<LoadFailed
				onRetry={FavoriteItemCommands.retryLoad}
				data-flx="favorites.favorites-collection.load-failed-state"
			/>
		);
	} else if (loading) {
		body = skeleton;
	} else if (totalEmpty) {
		body = (
			<PickerEmptyState
				icon={
					<StarIcon
						weight="fill"
						className={sharedStyles.emptyStateIcon}
						data-flx="favorites.favorites-collection.empty.icon"
					/>
				}
				title={i18n._(NO_FAVORITES_YET_DESCRIPTOR)}
				text={i18n._(touch ? EMPTY_HINT_TOUCH_DESCRIPTOR : EMPTY_HINT_DESKTOP_DESCRIPTOR)}
				action={
					<Button
						variant="secondary"
						small
						onClick={() => pickAndImportFavorites(i18n, {progressToast: true})}
						data-flx="favorites.favorites-collection.empty.import-button"
					>
						{i18n._(IMPORT_FAVORITES_DESCRIPTOR)}
					</Button>
				}
				data-flx="favorites.favorites-collection.empty"
			/>
		);
	} else if (providerGifsHidden && query.length === 0) {
		body = (
			<PickerEmptyState
				icon={
					<EyeSlashIcon
						weight="fill"
						className={sharedStyles.emptyStateIcon}
						data-flx="favorites.favorites-collection.provider-gifs-hidden.icon"
					/>
				}
				title={i18n._(PROVIDER_GIFS_HIDDEN_DESCRIPTOR, {gifProviderName: RuntimeConfig.gifProviderDisplayName})}
				text={i18n._(EVERY_FAVORITE_IS_PROVIDER_GIF_DESCRIPTOR, {
					gifProviderName: RuntimeConfig.gifProviderDisplayName,
				})}
				action={
					<Button
						variant="secondary"
						small
						onClick={() => FavoritesPickerSettings.setShowProviderGifs(true)}
						data-flx="favorites.favorites-collection.provider-gifs-hidden.show-button"
					>
						{i18n._(SHOW_PROVIDER_GIFS_DESCRIPTOR, {gifProviderName: RuntimeConfig.gifProviderDisplayName})}
					</Button>
				}
				data-flx="favorites.favorites-collection.provider-gifs-hidden"
			/>
		);
	} else if (needsMorePages && remote.failed) {
		body = (
			<LoadFailed
				onRetry={async () => remote.loadMore()}
				data-flx="favorites.favorites-collection.load-more-failed-state"
			/>
		);
	} else if (needsMorePages || (items.length === 0 && remote.pending)) {
		body = skeleton;
	} else if (items.length === 0) {
		body = (
			<PickerEmptyState
				icon={
					<MagnifyingGlassIcon
						weight="fill"
						className={sharedStyles.emptyStateIcon}
						data-flx="favorites.favorites-collection.no-results.icon"
					/>
				}
				title={i18n._(NO_RESULTS_DESCRIPTOR)}
				text={i18n._(view !== 'all' ? TRY_ANOTHER_SEARCH_DESCRIPTOR : TRY_ANOTHER_WORD_DESCRIPTOR)}
				data-flx="favorites.favorites-collection.no-results"
			/>
		);
	} else {
		body = (
			<FavoritesGrid
				items={items}
				listId={listId}
				listLabel={i18n._(FAVORITES_DESCRIPTOR)}
				selectedKey={selectedItem?.renderKey ?? null}
				revealSelected={activeSelection?.reveal === true}
				onNavRowSizesChange={handleNavRowSizes}
				view={view}
				resetKey={selectionScope}
				touch={touch}
				hintId={hintId}
				renamingKey={renamingKey}
				suspended={renamingKey !== null || tagEditor !== null}
				canLoadMore={!remote.exhausted}
				partialCount={remote.partial ? remote.scanned : null}
				onLoadMore={remote.loadMore}
				onDismissHint={dismissHint}
				onActivate={activate}
				onHover={handleHover}
				onMenu={openTileMenu}
				onRename={startRename}
				onRenameDone={finishRename}
				onRemove={remove}
				data-flx="favorites.favorites-collection.grid"
			/>
		);
	}
	let sheetGroups: Array<MenuGroupType> = [];
	if (sheet === 'menu') {
		sheetGroups = touchMenuGroups(i18n, {
			sort,
			onSort: setSort,
			view,
			onView: setChosenView,
			views,
			onClose: () => setSheet(null),
		});
	} else if (sheetItem) {
		sheetGroups = favoriteItemSheetGroups(i18n, sheetItem, actionsFor(sheetItem), () => setSheet(null));
	}
	return (
		<div
			ref={rootRef}
			className={clsx(styles.root, touch && styles.rootTouch)}
			data-flx="favorites.favorites-collection.root"
		>
			{headerElement}
			<div className={styles.body} data-flx="favorites.favorites-collection.body">
				{showRail && (
					<nav
						className={styles.rail}
						aria-label={i18n._(FAVORITES_DESCRIPTOR)}
						data-flx="favorites.favorites-collection.rail"
					>
						{views.map((option) => {
							const Icon = viewIcon(option);
							const label = viewLabel(i18n, option);
							return (
								<Tooltip
									key={option}
									text={label}
									position="left"
									data-flx="favorites.favorites-collection.rail.tooltip"
								>
									<FocusRing offset={-2} data-flx="favorites.favorites-collection.rail.focus-ring">
										<button
											type="button"
											className={clsx(styles.railButton, view === option && styles.railButtonActive)}
											aria-label={label}
											aria-pressed={view === option}
											onClick={() => setChosenView(option)}
											data-flx="favorites.favorites-collection.rail.button"
										>
											<Icon
												weight={viewIconWeight(option)}
												className={styles.railIcon}
												data-flx="favorites.favorites-collection.rail.icon"
											/>
										</button>
									</FocusRing>
								</Tooltip>
							);
						})}
					</nav>
				)}
				<div ref={mainRef} className={styles.main} data-flx="favorites.favorites-collection.main">
					{!failed && (
						<FavoritesStaleNotice className={styles.staleNotice} data-flx="favorites.favorites-collection.stale" />
					)}
					{sectionHead}
					{body}
					{!touch && !loading && !failed && items.length > 0 && (
						<Inspector item={selectedItem} data-flx="favorites.favorites-collection.inspector-row" />
					)}
					{tagItem && tagEditor && (
						<TagsEditor
							item={tagItem}
							placement={tagEditor.placement}
							onClose={closeTags}
							data-flx="favorites.favorites-collection.tags-editor-overlay"
						/>
					)}
				</div>
			</div>
			{dropping !== null && (
				<div className={styles.dropOverlay} data-flx="favorites.favorites-collection.drop-overlay">
					{dropping === 'links' ? (
						<LinkIcon
							weight="bold"
							className={styles.dropOverlayIcon}
							data-flx="favorites.favorites-collection.drop-overlay.link-icon"
						/>
					) : (
						<FileArrowUpIcon
							weight="fill"
							className={styles.dropOverlayIcon}
							data-flx="favorites.favorites-collection.drop-overlay.icon"
						/>
					)}
					<span className={styles.dropOverlayText} data-flx="favorites.favorites-collection.drop-overlay.text">
						{i18n._(dropping === 'links' ? DROP_LINKS_TO_ADD_DESCRIPTOR : DROP_TO_ADD_DESCRIPTOR)}
					</span>
				</div>
			)}
			{touch && (
				<FavoriteEditorSheet
					item={editingItem}
					focus={editing?.focus ?? null}
					onClose={closeEditor}
					data-flx="favorites.favorites-collection.editor-sheet"
				/>
			)}
			{touch && (
				<MenuBottomSheet
					isOpen={sheet !== null}
					onClose={() => setSheet(null)}
					title={sheetItem ? sheetItem.name : i18n._(FAVORITES_DESCRIPTOR)}
					groups={sheetGroups}
					data-flx="favorites.favorites-collection.sheet"
				/>
			)}
		</div>
	);
});

export const FavoritesCollection = (props: FavoritesCollectionProps) => (
	<GifVideoPoolProvider data-flx="favorites.favorites-collection.gif-video-pool-provider">
		<FavoritesPicker data-flx="favorites.favorites-collection.favorites-picker" {...props} />
	</GifVideoPoolProvider>
);

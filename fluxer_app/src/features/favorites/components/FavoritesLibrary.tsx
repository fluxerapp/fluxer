// SPDX-License-Identifier: AGPL-3.0-or-later

import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {exportFavorites} from '@app/features/favorites/commands/FavoritesTransferCommands';
import {pickAndUploadFavorites} from '@app/features/favorites/commands/FavoritesUploadCommands';
import {openAddFavoriteLinks} from '@app/features/favorites/components/AddFavoriteLinksModal';
import {
	FavoriteBadge,
	FavoritesStaleNotice,
	FavoriteThumb,
	favoriteItemKeyAction,
	favoriteMetaLine,
	favoriteViewerItem,
	formatAddedDate,
} from '@app/features/favorites/components/FavoriteDisplay';
import {type EditorFocus, FavoriteItemEditor} from '@app/features/favorites/components/FavoriteItemEditor';
import {
	type FavoriteItemActions,
	FavoriteItemMenuContent,
	favoriteItemSheetGroups,
} from '@app/features/favorites/components/FavoriteItemMenu';
import {
	ADD_FROM_LINKS_DESCRIPTOR,
	DROP_LINKS_TO_ADD_DESCRIPTOR,
	DROP_TO_ADD_DESCRIPTOR,
	EMPTY_HINT_DESKTOP_DESCRIPTOR,
	EMPTY_HINT_TOUCH_DESCRIPTOR,
	KIND_LABELS,
	LOAD_FAILED_DESCRIPTOR,
	NO_FAVORITES_YET_DESCRIPTOR,
	NO_RESULTS_DESCRIPTOR,
	OPEN_FAVORITE_PREVIEW_DESCRIPTOR,
	REMOVE_FROM_FAVORITES_DESCRIPTOR,
	SEARCH_FAVORITES_DESCRIPTOR,
	SORT_BY_DESCRIPTOR,
	SORT_LABELS,
	TRY_ANOTHER_SEARCH_DESCRIPTOR,
	TRY_ANOTHER_WORD_DESCRIPTOR,
	TYPE_DESCRIPTOR,
	UPLOAD_FILES_DESCRIPTOR,
	YOUR_FAVORITES_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import styles from '@app/features/favorites/components/FavoritesSettings.module.css';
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
import {TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import {Checkbox} from '@app/features/ui/checkbox/Checkbox';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import * as MediaViewerCommands from '@app/features/ui/commands/MediaViewerCommands';
import {Combobox} from '@app/features/ui/components/form/FormCombobox';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Spinner} from '@app/features/ui/components/Spinner';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {MenuBottomSheet} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {
	DotsThreeIcon,
	FileArrowUpIcon,
	LinkIcon,
	MagnifyingGlassIcon,
	StarIcon,
	WarningCircleIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {forwardRef, useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState} from 'react';

const ALL_TYPES_DESCRIPTOR = msg({
	message: 'All types',
	comment: 'Type filter in Favorites settings that shows everything.',
});
const SELECT_DESCRIPTOR = msg({
	message: 'Select',
	comment: 'Button that turns on selecting several favorites at once.',
});
const DONE_DESCRIPTOR = msg({message: 'Done', comment: 'Button that turns off selecting several favorites.'});
const LIST_VIEW_DESCRIPTOR = msg({message: 'List', comment: 'Shows favorites as a list in settings.'});
const GRID_VIEW_DESCRIPTOR = msg({message: 'Grid', comment: 'Shows favorites as a grid in settings.'});
const LAYOUT_DESCRIPTOR = msg({
	message: 'Layout',
	comment: 'Label of the List and Grid switch above the favorites in settings.',
});
const SELECTED_DESCRIPTOR = msg({
	message: '{count, plural, one {# selected} other {# selected}}',
	comment: 'How many favorites are selected in settings.',
});
const EXPORT_DESCRIPTOR = msg({
	message: 'Export',
	comment: 'Button that exports the selected favorites to an archive.',
});
const MORE_DESCRIPTOR = msg({
	message: 'More',
	comment: 'Accessible label of the button that opens the menu of a favorite.',
});
const SELECT_ALL_DESCRIPTOR = msg({message: 'Select all', comment: 'Checkbox that selects every visible favorite.'});

const PAGE = 50;
const PAGES_PER_STEP = 4;
const SENTINEL_MARGIN = '600px';

type LibraryLayout = 'list' | 'grid';
const LAYOUTS: ReadonlyArray<LibraryLayout> = ['list', 'grid'];

const LibraryNotice = ({
	icon,
	title,
	text,
	action,
	'data-flx': flx,
}: {
	icon?: React.ReactNode;
	title?: string;
	text?: string;
	action?: React.ReactNode;
	'data-flx': string;
}) => (
	<div className={styles.empty} data-flx={flx}>
		{icon}
		{title && (
			<span className={styles.emptyTitle} data-flx={`${flx}.title`}>
				{title}
			</span>
		)}
		{text && (
			<span className={styles.emptyText} data-flx={`${flx}.text`}>
				{text}
			</span>
		)}
		{action}
	</div>
);

const LibraryLoadState = observer(() => {
	const {i18n} = useLingui();
	const [retrying, setRetrying] = useState(false);
	if (!FavoriteItems.loadFailed) {
		return (
			<LibraryNotice
				action={<Spinner data-flx="favorites.settings.load-state.spinner" />}
				data-flx="favorites.settings.load-state"
			/>
		);
	}
	return (
		<LibraryNotice
			icon={
				<WarningCircleIcon weight="fill" className={styles.emptyIcon} data-flx="favorites.settings.load-state.icon" />
			}
			title={i18n._(LOAD_FAILED_DESCRIPTOR)}
			action={
				<Button
					variant="secondary"
					small
					submitting={retrying}
					onClick={() => {
						setRetrying(true);
						void FavoriteItemCommands.retryLoad().finally(() => setRetrying(false));
					}}
					data-flx="favorites.settings.load-state.retry"
				>
					{i18n._(TRY_AGAIN_DESCRIPTOR)}
				</Button>
			}
			data-flx="favorites.settings.load-state"
		/>
	);
});

function useGridColumns(gridRef: React.RefObject<HTMLDivElement | null>, active: boolean): number {
	const [columns, setColumns] = useState(1);
	useLayoutEffect(() => {
		const grid = gridRef.current;
		if (!active || !grid) return;
		const measure = () => {
			const tracks = getComputedStyle(grid).gridTemplateColumns.split(' ').filter(Boolean).length;
			setColumns(Math.max(1, tracks));
		};
		measure();
		const observer = new ResizeObserver(measure);
		observer.observe(grid);
		return () => observer.disconnect();
	}, [gridRef, active]);
	return columns;
}

function useFavoriteSelection(all: ReadonlyArray<FavoriteItem>, visible: ReadonlyArray<FavoriteItem>) {
	const [selecting, setSelecting] = useState(false);
	const [selected, setSelected] = useState<ReadonlySet<string>>(new Set());
	const anchorRef = useRef<string | null>(null);
	const toggleSelect = useCallback(
		(item: FavoriteItem, shiftKey: boolean) => {
			const next = new Set(selected);
			const from = shiftKey && anchorRef.current ? visible.findIndex((entry) => entry.id === anchorRef.current) : -1;
			const to = from === -1 ? -1 : visible.findIndex((entry) => entry.id === item.id);
			if (from !== -1 && to !== -1) {
				for (const entry of visible.slice(Math.min(from, to), Math.max(from, to) + 1)) next.add(entry.id);
			} else {
				if (next.has(item.id)) next.delete(item.id);
				else next.add(item.id);
				anchorRef.current = item.id;
			}
			setSelected(next);
		},
		[selected, visible],
	);
	const stopSelecting = useCallback(() => {
		setSelecting(false);
		setSelected(new Set());
	}, []);
	useEscapeLayer(selecting, stopSelecting);
	useEffect(() => {
		if (!selecting) return;
		const onKey = (event: KeyboardEvent) => {
			if (!(event.metaKey || event.ctrlKey) || event.key.toLowerCase() !== 'a') return;
			const target = event.target as HTMLElement | null;
			if (target && (target.tagName === 'INPUT' || target.tagName === 'TEXTAREA')) return;
			event.preventDefault();
			setSelected(new Set(visible.map((item) => item.id)));
		};
		window.addEventListener('keydown', onKey);
		return () => window.removeEventListener('keydown', onKey);
	}, [selecting, visible]);
	useEffect(() => {
		setSelected((current) => {
			const ids = new Set(all.map((item) => item.id));
			const next = [...current].filter((id) => ids.has(id));
			return next.length === current.size ? current : new Set(next);
		});
	}, [all]);
	const summary = useMemo(() => {
		const selectedItems = all.filter((item) => selected.has(item.id));
		const allChecked = visible.length > 0 && visible.every((item) => selected.has(item.id));
		const someChecked = !allChecked && visible.some((item) => selected.has(item.id));
		return {selectedItems, allChecked, someChecked};
	}, [all, visible, selected]);
	return {
		selecting,
		setSelecting,
		stopSelecting,
		selected,
		setSelected,
		toggleSelect,
		...summary,
	};
}

interface ItemControlProps extends React.HTMLAttributes<HTMLDivElement> {
	selecting: boolean;
	checked: boolean;
	open: boolean;
}

const PreviewThumb = observer(
	({item, selecting, className}: {item: FavoriteItem; selecting: boolean; className: string}) => {
		const {i18n} = useLingui();
		const viewerItem = selecting ? null : favoriteViewerItem(item);
		const openViewer = (event: React.SyntheticEvent) => {
			if (viewerItem === null) return;
			event.preventDefault();
			event.stopPropagation();
			MediaViewerCommands.openMediaViewer([viewerItem], 0);
		};
		return (
			<FavoriteThumb
				item={item}
				className={className}
				previewLabel={i18n._(OPEN_FAVORITE_PREVIEW_DESCRIPTOR, {title: item.name})}
				onPreview={viewerItem === null ? undefined : openViewer}
				data-flx="favorites.settings.preview-thumb"
			/>
		);
	},
);

const ItemControl = forwardRef<HTMLDivElement, ItemControlProps>(({selecting, checked, open, ...rest}, ref) =>
	selecting ? (
		<div
			ref={ref}
			role="checkbox"
			tabIndex={0}
			aria-checked={checked}
			data-flx="favorites.settings.item-control"
			{...rest}
		/>
	) : (
		<div
			ref={ref}
			role="button"
			tabIndex={0}
			aria-expanded={open}
			data-flx="favorites.settings.item-control"
			{...rest}
		/>
	),
);

interface ItemRowProps {
	item: FavoriteItem;
	open: boolean;
	menuOpen: boolean;
	selecting: boolean;
	checked: boolean;
	focus: EditorFocus;
	onClick: (item: FavoriteItem, event: React.MouseEvent) => void;
	onKeyDown: (item: FavoriteItem, event: React.KeyboardEvent<HTMLDivElement>) => void;
	onMenu: (item: FavoriteItem, event: React.MouseEvent<HTMLElement>) => void;
}

const ItemRow = observer(
	({item, open, menuOpen, selecting, checked, focus, onClick, onKeyDown, onMenu}: ItemRowProps) => {
		const {i18n} = useLingui();
		return (
			<div
				className={clsx(
					styles.row,
					open && styles.rowOpen,
					menuOpen && styles.rowMenuOpen,
					checked && styles.rowSelected,
				)}
				data-flx="favorites.settings.row"
			>
				<div className={styles.rowLine} data-flx="favorites.settings.row.line">
					<FocusRing data-flx="favorites.settings.row.focus-ring">
						<ItemControl
							selecting={selecting}
							checked={checked}
							open={open}
							aria-label={item.name}
							className={styles.rowMain}
							onClick={(event) => onClick(item, event)}
							onContextMenu={(event) => onMenu(item, event)}
							onKeyDown={(event) => onKeyDown(item, event)}
							data-flx="favorites.settings.row.main"
						>
							{selecting && (
								<span className={styles.rowCheck} data-flx="favorites.settings.row.check">
									<Checkbox checked={checked} aria-hidden data-flx="favorites.settings.row.checkbox" />
								</span>
							)}
							<PreviewThumb
								item={item}
								selecting={selecting}
								className={styles.thumb}
								data-flx="favorites.settings.row.thumb"
							/>
							<span className={styles.rowText} data-flx="favorites.settings.row.text">
								<span className={styles.rowName} data-flx="favorites.settings.row.name">
									{item.name}
								</span>
								<span
									className={clsx(styles.rowMeta, item.isUnavailable && styles.rowMetaWarning)}
									data-flx="favorites.settings.row.meta"
								>
									{favoriteMetaLine(i18n, item)}
								</span>
							</span>
							{item.tags.length > 0 && (
								<span className={styles.rowTags} data-flx="favorites.settings.row.tags">
									{item.tags.slice(0, 2).join(', ')}
								</span>
							)}
							<span className={styles.rowDate} data-flx="favorites.settings.row.date">
								{formatAddedDate(item)}
							</span>
						</ItemControl>
					</FocusRing>
					{!selecting && (
						<FocusRing
							offset={-2}
							focusClassName={styles.moreButtonFocused}
							data-flx="favorites.settings.row.more-focus-ring"
						>
							<button
								type="button"
								className={styles.moreButton}
								aria-label={i18n._(MORE_DESCRIPTOR)}
								aria-haspopup="menu"
								onClick={(event) => onMenu(item, event)}
								data-flx="favorites.settings.row.more"
							>
								<DotsThreeIcon weight="bold" size={remFromPx(20)} data-flx="favorites.settings.row.more-icon" />
							</button>
						</FocusRing>
					)}
				</div>
				{open && !selecting && (
					<FavoriteItemEditor key={item.renderKey} item={item} focus={focus} data-flx="favorites.settings.row.editor" />
				)}
			</div>
		);
	},
);

interface GridTileProps {
	item: FavoriteItem;
	open: boolean;
	menuOpen: boolean;
	selecting: boolean;
	checked: boolean;
	editor: React.ReactNode;
	onClick: (item: FavoriteItem, event: React.MouseEvent) => void;
	onKeyDown: (item: FavoriteItem, event: React.KeyboardEvent<HTMLDivElement>) => void;
	onMenu: (item: FavoriteItem, event: React.MouseEvent<HTMLElement>) => void;
}

const GridTile = observer(
	({item, open, menuOpen, selecting, checked, editor, onClick, onKeyDown, onMenu}: GridTileProps) => (
		<>
			<FocusRing offset={-2} data-flx="favorites.settings.grid-tile.focus-ring">
				<ItemControl
					selecting={selecting}
					checked={checked}
					open={open}
					aria-label={item.name}
					className={clsx(
						styles.gridTile,
						(open || menuOpen) && styles.gridTileOpen,
						checked && styles.gridTileSelected,
					)}
					onClick={(event) => onClick(item, event)}
					onKeyDown={(event) => onKeyDown(item, event)}
					onContextMenu={(event) => onMenu(item, event)}
					data-flx="favorites.settings.grid-tile"
				>
					<span className={styles.gridMedia} data-flx="favorites.settings.grid-tile.media">
						{selecting && (
							<span className={styles.gridCheck} data-flx="favorites.settings.grid-tile.check">
								<Checkbox checked={checked} aria-hidden data-flx="favorites.settings.grid-tile.checkbox" />
							</span>
						)}
						<PreviewThumb
							item={item}
							selecting={selecting}
							className={styles.gridThumb}
							data-flx="favorites.settings.grid-tile.thumb"
						/>
						{!selecting && <FavoriteBadge item={item} data-flx="favorites.settings.grid-tile.badge" />}
					</span>
					<span className={styles.gridName} data-flx="favorites.settings.grid-tile.name">
						{item.name}
					</span>
				</ItemControl>
			</FocusRing>
			{editor}
		</>
	),
);

const LibraryToolbar = ({
	query,
	onQuery,
	kind,
	onKind,
	sort,
	onSort,
	layout,
	onLayout,
	selecting,
	onToggleSelecting,
}: {
	query: string;
	onQuery: (query: string) => void;
	kind: FavoriteKindFilter;
	onKind: (kind: FavoriteKindFilter) => void;
	sort: FavoriteSort;
	onSort: (sort: FavoriteSort) => void;
	layout: LibraryLayout;
	onLayout: (layout: LibraryLayout) => void;
	selecting: boolean;
	onToggleSelecting: () => void;
}) => {
	const {i18n} = useLingui();
	const kinds: Array<FavoriteKindFilter> = ['all', ...FavoriteItems.presentKinds];
	return (
		<div className={styles.toolbar} data-flx="favorites.settings.toolbar">
			<div className={styles.toolbarSearch} data-flx="favorites.settings.toolbar.search-box">
				<Input
					value={query}
					placeholder={i18n._(SEARCH_FAVORITES_DESCRIPTOR)}
					aria-label={i18n._(SEARCH_FAVORITES_DESCRIPTOR)}
					leftIcon={
						<MagnifyingGlassIcon size={remFromPx(16)} weight="bold" data-flx="favorites.settings.toolbar.search-icon" />
					}
					onChange={(event) => onQuery(event.target.value)}
					data-flx="favorites.settings.toolbar.search"
				/>
			</div>
			<div className={styles.toolbarSelect} data-flx="favorites.settings.toolbar.type-box">
				<Combobox<FavoriteKindFilter>
					density="compact"
					isSearchable={false}
					aria-label={i18n._(TYPE_DESCRIPTOR)}
					value={kind}
					options={kinds.map((value) => ({
						value,
						label: i18n._(value === 'all' ? ALL_TYPES_DESCRIPTOR : KIND_LABELS[value]),
					}))}
					onChange={onKind}
					data-flx="favorites.settings.toolbar.type"
				/>
			</div>
			<div className={styles.toolbarSelect} data-flx="favorites.settings.toolbar.sort-box">
				<Combobox<FavoriteSort>
					density="compact"
					isSearchable={false}
					aria-label={i18n._(SORT_BY_DESCRIPTOR)}
					value={sort}
					options={FAVORITE_SORTS.map((value) => ({value, label: i18n._(SORT_LABELS[value])}))}
					onChange={onSort}
					data-flx="favorites.settings.toolbar.sort"
				/>
			</div>
			<div className={styles.toolbarButtons} data-flx="favorites.settings.toolbar.buttons">
				<div
					className={styles.viewToggle}
					role="radiogroup"
					aria-label={i18n._(LAYOUT_DESCRIPTOR)}
					data-flx="favorites.settings.toolbar.layout"
				>
					{LAYOUTS.map((option) => (
						<button
							key={option}
							type="button"
							role="radio"
							aria-checked={layout === option}
							className={clsx(styles.viewToggleButton, layout === option && styles.viewToggleButtonActive)}
							onClick={() => onLayout(option)}
							data-flx={`favorites.settings.toolbar.layout.${option}`}
						>
							{i18n._(option === 'grid' ? GRID_VIEW_DESCRIPTOR : LIST_VIEW_DESCRIPTOR)}
						</button>
					))}
				</div>
				<Button
					variant="secondary"
					small
					onClick={() => pickAndUploadFavorites(i18n)}
					data-flx="favorites.settings.toolbar.upload"
				>
					{i18n._(UPLOAD_FILES_DESCRIPTOR)}
				</Button>
				<Button variant="secondary" small onClick={openAddFavoriteLinks} data-flx="favorites.settings.toolbar.add-link">
					{i18n._(ADD_FROM_LINKS_DESCRIPTOR)}
				</Button>
				<span className={styles.selectSlot} data-flx="favorites.settings.toolbar.select-slot">
					<Button variant="secondary" small onClick={onToggleSelecting} data-flx="favorites.settings.toolbar.select">
						{i18n._(selecting ? DONE_DESCRIPTOR : SELECT_DESCRIPTOR)}
					</Button>
				</span>
			</div>
		</div>
	);
};

const SelectBar = ({
	count,
	allChecked,
	someChecked,
	onToggleAll,
	onExport,
	onRemove,
}: {
	count: number;
	allChecked: boolean;
	someChecked: boolean;
	onToggleAll: () => void;
	onExport: () => void;
	onRemove: () => void;
}) => {
	const {i18n} = useLingui();
	return (
		<div className={styles.selectBar} data-flx="favorites.settings.select-bar">
			<span className={styles.selectSummary} data-flx="favorites.settings.select-bar.summary">
				<Checkbox
					checked={allChecked}
					indeterminate={someChecked}
					aria-label={i18n._(SELECT_ALL_DESCRIPTOR)}
					onChange={onToggleAll}
					data-flx="favorites.settings.select-bar.all"
				/>
				<span className={styles.selectCount} data-flx="favorites.settings.select-bar.count">
					{i18n._(SELECTED_DESCRIPTOR, {count})}
				</span>
			</span>
			<span className={styles.selectActions} data-flx="favorites.settings.select-bar.actions">
				<Button
					variant="secondary"
					small
					disabled={count === 0}
					onClick={onExport}
					data-flx="favorites.settings.select-bar.export"
				>
					{i18n._(EXPORT_DESCRIPTOR)}
				</Button>
				<Button
					variant="danger"
					small
					disabled={count === 0}
					onClick={onRemove}
					data-flx="favorites.settings.select-bar.remove"
				>
					{i18n._(REMOVE_FROM_FAVORITES_DESCRIPTOR)}
				</Button>
			</span>
		</div>
	);
};

const LoadMoreSentinel = ({onVisible}: {onVisible: () => void}) => {
	const ref = useRef<HTMLDivElement>(null);
	const onVisibleRef = useRef(onVisible);
	useLayoutEffect(() => {
		onVisibleRef.current = onVisible;
	}, [onVisible]);
	useEffect(() => {
		const node = ref.current;
		if (!node) return;
		const observer = new IntersectionObserver(
			(entries) => {
				if (entries.some((entry) => entry.isIntersecting)) onVisibleRef.current();
			},
			{rootMargin: SENTINEL_MARGIN},
		);
		observer.observe(node);
		return () => observer.disconnect();
	}, []);
	return <div ref={ref} aria-hidden="true" data-flx="favorites.settings.load-more" />;
};

export const FavoritesLibrary = observer(() => {
	const {i18n} = useLingui();
	const [query, setQuery] = useState('');
	const [chosenKind, setKind] = useState<FavoriteKindFilter>('all');
	const [sort, setSort] = useState<FavoriteSort>('added');
	const [layout, setLayout] = useState<LibraryLayout>('list');
	const [openKey, setOpenKey] = useState<string | null>(null);
	const [focus, setFocus] = useState<EditorFocus>(null);
	const [menuKey, setMenuKey] = useState<string | null>(null);
	const [limit, setLimit] = useState(PAGE);
	const gridRef = useRef<HTMLDivElement>(null);
	const dropRef = useRef<HTMLDivElement>(null);
	const loaded = FavoriteItems.status === 'loaded';
	const dropping = useFavoritesDrop(dropRef, loaded);
	useEffect(() => {
		void FavoriteItemCommands.ensureLoaded();
	}, []);
	const all = FavoriteItems.items;
	const kind: FavoriteKindFilter =
		chosenKind === 'all' || FavoriteItems.presentKinds.includes(chosenKind) ? chosenKind : 'all';
	const remote = useFavoritesRemote({enabled: !FavoriteItems.isComplete, query, kind});
	const known = useMemo(() => mergeFavoritesResults(all, remote.items), [all, remote.items]);
	const visible = useMemo(() => {
		const merged = mergeFavoritesResults(filterFavoriteItems(all, {kind, query}), remote.items);
		return query.trim() ? merged : sortFavoriteItems(merged, sort);
	}, [all, kind, query, sort, remote.items]);
	useEffect(() => {
		setLimit(PAGE);
	}, [query, kind, sort]);
	const shown = visible.slice(0, limit);
	const selection = useFavoriteSelection(known, visible);
	const {selecting, toggleSelect} = selection;
	const toggleOpen = useCallback((item: FavoriteItem) => {
		setFocus(null);
		setOpenKey((current) => (current === item.renderKey ? null : item.renderKey));
	}, []);
	const openWithFocus = useCallback((item: FavoriteItem, field: 'name' | 'tags') => {
		setOpenKey(item.renderKey);
		setFocus({field});
	}, []);
	const actionsFor = useCallback(
		(item: FavoriteItem): FavoriteItemActions => ({
			onRename: () => openWithFocus(item, 'name'),
			onEditTags: () => openWithFocus(item, 'tags'),
		}),
		[openWithFocus],
	);
	const openMenu = useCallback(
		(item: FavoriteItem, event: React.MouseEvent<HTMLElement>) => {
			event.stopPropagation();
			setMenuKey(item.renderKey);
			if (MobileLayout.enabled) {
				event.preventDefault();
				return;
			}
			ContextMenuCommands.openFromEvent(
				event,
				({onClose}) => (
					<FavoriteItemMenuContent
						i18n={i18n}
						item={item}
						onClose={onClose}
						actions={actionsFor(item)}
						data-flx="favorites.settings.item-menu"
					/>
				),
				{onClose: () => setMenuKey((current) => (current === item.renderKey ? null : current))},
			);
		},
		[i18n, actionsFor],
	);
	const handleClick = useCallback(
		(item: FavoriteItem, event: React.MouseEvent) => {
			if (selecting) toggleSelect(item, event.shiftKey);
			else toggleOpen(item);
		},
		[selecting, toggleSelect, toggleOpen],
	);
	const handleKeyDown = useCallback(
		(item: FavoriteItem, event: React.KeyboardEvent<HTMLDivElement>) => {
			if (event.target !== event.currentTarget) return;
			const action = favoriteItemKeyAction(event);
			if (action === null || (selecting && action !== 'activate')) return;
			event.preventDefault();
			if (action === 'activate') {
				if (selecting) toggleSelect(item, event.shiftKey);
				else toggleOpen(item);
			} else if (action === 'remove') {
				void FavoriteItemCommands.unfavorite(i18n, item);
			} else {
				openWithFocus(item, 'name');
			}
		},
		[selecting, toggleSelect, toggleOpen, openWithFocus, i18n],
	);
	const canLoadRemote = !remote.exhausted;
	const showMore = useCallback(() => {
		if (limit >= visible.length) remote.loadMore();
		setLimit((current) => current + PAGE * PAGES_PER_STEP);
	}, [limit, visible.length, remote.loadMore]);
	const itemByKey = useMemo(() => new Map(known.map((item) => [item.renderKey, item])), [known]);
	const menuItem = menuKey ? (itemByKey.get(menuKey) ?? null) : null;
	const openItem = openKey ? (itemByKey.get(openKey) ?? null) : null;
	const gridColumns = useGridColumns(gridRef, loaded && layout === 'grid' && visible.length > 0);
	const openIndex = openKey && !selecting ? shown.findIndex((item) => item.renderKey === openKey) : -1;
	const editorAfter =
		openIndex === -1
			? -1
			: Math.min(shown.length - 1, Math.floor(openIndex / gridColumns) * gridColumns + gridColumns - 1);
	const removeSelected = async () => {
		const failed = await FavoriteItemCommands.unfavoriteMany(i18n, selection.selectedItems);
		selection.setSelected(new Set(failed));
	};
	const sentinel =
		visible.length > limit || canLoadRemote ? (
			<LoadMoreSentinel key={shown.length} onVisible={showMore} data-flx="favorites.settings.load-more" />
		) : null;
	return (
		<SettingsSection
			id="favorites-library"
			tabType="favorites"
			title={
				<>
					{i18n._(YOUR_FAVORITES_DESCRIPTOR)}
					{all.length > 0 && (
						<span className={styles.headingCount} data-flx="favorites.settings.count">
							{FavoriteItems.total.toLocaleString(getFormattingLocale())}
						</span>
					)}
				</>
			}
			data-flx="favorites.settings.library"
		>
			<div ref={dropRef} className={styles.libraryBody} data-flx="favorites.settings.library-body">
				{dropping !== null && (
					<div className={styles.dropOverlay} data-flx="favorites.settings.drop-overlay">
						{dropping === 'links' ? (
							<LinkIcon
								weight="bold"
								className={styles.dropOverlayIcon}
								data-flx="favorites.settings.drop-overlay.link-icon"
							/>
						) : (
							<FileArrowUpIcon
								weight="fill"
								className={styles.dropOverlayIcon}
								data-flx="favorites.settings.drop-overlay.icon"
							/>
						)}
						<span className={styles.dropOverlayText} data-flx="favorites.settings.drop-overlay.text">
							{i18n._(dropping === 'links' ? DROP_LINKS_TO_ADD_DESCRIPTOR : DROP_TO_ADD_DESCRIPTOR)}
						</span>
					</div>
				)}
				{!loaded && <LibraryLoadState data-flx="favorites.settings.library-load-state" />}
				{loaded && all.length === 0 && (
					<LibraryNotice
						icon={<StarIcon weight="fill" className={styles.emptyIcon} data-flx="favorites.settings.empty.icon" />}
						title={i18n._(NO_FAVORITES_YET_DESCRIPTOR)}
						text={i18n._(MobileLayout.enabled ? EMPTY_HINT_TOUCH_DESCRIPTOR : EMPTY_HINT_DESKTOP_DESCRIPTOR)}
						action={
							<Button
								variant="secondary"
								small
								onClick={() => pickAndUploadFavorites(i18n)}
								data-flx="favorites.settings.empty.upload"
							>
								{i18n._(UPLOAD_FILES_DESCRIPTOR)}
							</Button>
						}
						data-flx="favorites.settings.empty"
					/>
				)}
				{loaded && all.length > 0 && (
					<>
						<FavoritesStaleNotice className={styles.staleNotice} data-flx="favorites.settings.stale" />
						<LibraryToolbar
							query={query}
							onQuery={setQuery}
							kind={kind}
							onKind={setKind}
							sort={sort}
							onSort={setSort}
							layout={layout}
							onLayout={setLayout}
							selecting={selecting}
							onToggleSelecting={() => {
								if (selecting) selection.stopSelecting();
								else selection.setSelecting(true);
								setOpenKey(null);
							}}
							data-flx="favorites.settings.library-toolbar"
						/>
						{visible.length === 0 && remote.pending && (
							<LibraryNotice
								action={<Spinner data-flx="favorites.settings.search-pending.spinner" />}
								data-flx="favorites.settings.search-pending"
							/>
						)}
						{visible.length === 0 && !remote.pending && (
							<LibraryNotice
								icon={
									<MagnifyingGlassIcon
										weight="bold"
										className={styles.emptyIcon}
										data-flx="favorites.settings.no-results.icon"
									/>
								}
								title={i18n._(NO_RESULTS_DESCRIPTOR)}
								text={i18n._(kind !== 'all' ? TRY_ANOTHER_SEARCH_DESCRIPTOR : TRY_ANOTHER_WORD_DESCRIPTOR)}
								data-flx="favorites.settings.no-results"
							/>
						)}
						{visible.length > 0 && layout === 'list' && (
							<div className={styles.list} data-flx="favorites.settings.list">
								{shown.map((item) => (
									<ItemRow
										key={item.renderKey}
										item={item}
										open={openKey === item.renderKey}
										menuOpen={menuKey === item.renderKey}
										selecting={selecting}
										checked={selection.selected.has(item.id)}
										focus={focus}
										onClick={handleClick}
										onKeyDown={handleKeyDown}
										onMenu={openMenu}
										data-flx="favorites.settings.item-row"
									/>
								))}
								{sentinel}
							</div>
						)}
						{visible.length > 0 && layout === 'grid' && (
							<>
								<div ref={gridRef} className={styles.grid} data-flx="favorites.settings.grid">
									{shown.map((item, index) => (
										<GridTile
											key={item.renderKey}
											item={item}
											open={openKey === item.renderKey}
											menuOpen={menuKey === item.renderKey}
											selecting={selecting}
											checked={selection.selected.has(item.id)}
											onClick={handleClick}
											onKeyDown={handleKeyDown}
											onMenu={openMenu}
											editor={
												index === editorAfter && openItem ? (
													<div
														className={clsx(styles.list, styles.gridEditor)}
														data-flx="favorites.settings.grid-editor"
													>
														<FavoriteItemEditor
															key={openItem.renderKey}
															item={openItem}
															focus={focus}
															data-flx="favorites.settings.grid-editor.editor"
														/>
													</div>
												) : null
											}
											data-flx="favorites.settings.grid-tile-wrap"
										/>
									))}
								</div>
								{sentinel}
							</>
						)}
						{selecting && (
							<SelectBar
								count={selection.selected.size}
								allChecked={selection.allChecked}
								someChecked={selection.someChecked}
								onToggleAll={() =>
									selection.setSelected(selection.allChecked ? new Set() : new Set(visible.map((item) => item.id)))
								}
								onExport={() => void exportFavorites(i18n, selection.selectedItems, {progressToast: true})}
								onRemove={() => void removeSelected()}
								data-flx="favorites.settings.library-select-bar"
							/>
						)}
					</>
				)}
			</div>
			{MobileLayout.enabled && (
				<MenuBottomSheet
					isOpen={menuItem !== null}
					onClose={() => setMenuKey(null)}
					title={menuItem?.name ?? ''}
					groups={menuItem ? favoriteItemSheetGroups(i18n, menuItem, actionsFor(menuItem), () => setMenuKey(null)) : []}
					data-flx="favorites.settings.item-sheet"
				/>
			)}
		</SettingsSection>
	);
});

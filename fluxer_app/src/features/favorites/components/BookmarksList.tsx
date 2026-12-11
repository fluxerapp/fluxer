// SPDX-License-Identifier: AGPL-3.0-or-later

import previewStyles from '@app/features/app/components/shared/MessagePreview.module.css';
import {SkeletonCircle} from '@app/features/app/components/skeleton/SkeletonCircle';
import {SkeletonLine} from '@app/features/app/components/skeleton/SkeletonLine';
import {PickerSearchInput} from '@app/features/channel/components/shared/PickerSearchInput';
import * as BookmarkCommands from '@app/features/favorites/commands/BookmarkCommands';
import {
	BOOKMARK_MENU_ICONS,
	type BookmarkAction,
	BookmarkCard,
	bookmarkActionLabel,
	bookmarkActions,
	bookmarkChannel,
	bookmarkGuild,
	runBookmarkAction,
} from '@app/features/favorites/components/BookmarkCard';
import {
	BOOKMARK_MESSAGES_TO_SAVE_THEM_DESCRIPTOR,
	COULD_NOT_LOAD_BOOKMARKS_DESCRIPTOR,
	END_OF_BOOKMARKS_TEXT_DESCRIPTOR,
	END_OF_BOOKMARKS_TITLE_DESCRIPTOR,
	NEWEST_BOOKMARKS_SEARCHED_DESCRIPTOR,
	NO_BOOKMARKS_YET_DESCRIPTOR,
	ONLY_WITH_FILES_DESCRIPTOR,
	SEARCH_BOOKMARKS_DESCRIPTOR,
} from '@app/features/favorites/components/BookmarkMessages';
import styles from '@app/features/favorites/components/Bookmarks.module.css';
import {
	CHECK_CONNECTION_DESCRIPTOR,
	NO_RESULTS_DESCRIPTOR,
	TRY_ANOTHER_WORD_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import Bookmarks, {type BookmarkItem} from '@app/features/favorites/state/Bookmarks';
import {TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {InboxMessageHeader} from '@app/features/messaging/components/popouts/InboxMessageHeader';
import {NearViewportSurfaceContext} from '@app/features/messaging/hooks/useNearViewport';
import {Button} from '@app/features/ui/button/Button';
import {Scroller, type ScrollerHandle} from '@app/features/ui/components/Scroller';
import {Spinner} from '@app/features/ui/components/Spinner';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {MenuBottomSheet, type MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {useLingui} from '@lingui/react/macro';
import {
	BookmarkSimpleIcon,
	FlagCheckeredIcon,
	MagnifyingGlassIcon,
	PaperclipIcon,
	WarningCircleIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useMemo, useRef, useState} from 'react';

const SKELETON_LINES: ReadonlyArray<ReadonlyArray<string>> = [['92%', '64%'], ['78%'], ['86%', '40%']];

const StateMessage = ({
	icon: Icon,
	title,
	description,
	action,
}: {
	icon: React.ComponentType<{className?: string; weight?: 'fill'}>;
	title: string;
	description?: string;
	action?: React.ReactNode;
}) => (
	<div className={previewStyles.emptyState} data-flx="favorites.bookmarks-list.state">
		<div className={previewStyles.emptyStateContent} data-flx="favorites.bookmarks-list.state-content">
			<Icon weight="fill" className={previewStyles.emptyStateIcon} data-flx="favorites.bookmarks-list.state-icon" />
			<div className={previewStyles.emptyStateTextContainer} data-flx="favorites.bookmarks-list.state-text">
				<h3 className={previewStyles.emptyStateTitle} data-flx="favorites.bookmarks-list.state-title">
					{title}
				</h3>
				{description && (
					<p className={previewStyles.emptyStateDescription} data-flx="favorites.bookmarks-list.state-description">
						{description}
					</p>
				)}
			</div>
			{action && (
				<div className={styles.stateAction} data-flx="favorites.bookmarks-list.state-action">
					{action}
				</div>
			)}
		</div>
	</div>
);

const LoadingCards = ({mobile}: {mobile: boolean}) => (
	<div
		className={clsx(styles.skeleton, mobile && styles.skeletonMobile)}
		aria-busy="true"
		data-flx="favorites.bookmarks-list.loading"
	>
		{SKELETON_LINES.map((lines, index) => (
			<div key={lines.join('-')} className={styles.group} data-flx="favorites.bookmarks-list.loading-item">
				<div
					className={clsx(styles.groupHeader, styles.skeletonHeader)}
					data-flx="favorites.bookmarks-list.loading-header"
				>
					<SkeletonCircle size="2rem" data-flx="favorites.bookmarks-list.loading-header-icon" />
					<SkeletonLine
						width={index === 1 ? '8rem' : '6rem'}
						height="0.75rem"
						data-flx="favorites.bookmarks-list.loading-header-line"
					/>
				</div>
				<div
					className={clsx(mobile ? previewStyles.previewCardMobile : previewStyles.previewCard, styles.skeletonCard)}
					data-flx="favorites.bookmarks-list.loading-card"
				>
					<SkeletonCircle size="2.5rem" data-flx="favorites.bookmarks-list.loading-avatar" />
					<div className={styles.skeletonLines} data-flx="favorites.bookmarks-list.loading-lines">
						<SkeletonLine width="7rem" height="0.75rem" data-flx="favorites.bookmarks-list.loading-author" />
						{lines.map((width) => (
							<SkeletonLine
								key={width}
								width={width}
								height="0.75rem"
								data-flx="favorites.bookmarks-list.loading-line"
							/>
						))}
					</div>
				</div>
			</div>
		))}
	</div>
);

interface BookmarkGroup {
	key: string;
	items: Array<BookmarkItem>;
}

function groupByChannel(items: ReadonlyArray<BookmarkItem>): Array<BookmarkGroup> {
	const groups: Array<BookmarkGroup> = [];
	for (const item of items) {
		const last = groups[groups.length - 1];
		if (last && last.items[0].source.channel_id === item.source.channel_id) last.items.push(item);
		else groups.push({key: item.id, items: [item]});
	}
	return groups;
}

interface BookmarksListProps {
	mobile: boolean;
	page?: boolean;
	onJump: (item: BookmarkItem) => void;
}

export const BookmarksList = observer(({mobile, page = false, onJump}: BookmarksListProps) => {
	const {i18n} = useLingui();
	const scrollerRef = useRef<ScrollerHandle | null>(null);
	const resolveScrollSurface = useMemo(() => () => scrollerRef.current?.getViewportElement() ?? null, []);
	const [menuItem, setMenuItem] = useState<BookmarkItem | null>(null);
	const [editingId, setEditingId] = useState<string | null>(null);
	const [scrolled, setScrolled] = useState(false);
	const {status, query, onlyWithFiles, searchActive, searching, partial, loadingMore, hasMore} = Bookmarks;
	const items = Bookmarks.visible;
	const groups = useMemo(() => groupByChannel(items), [items]);
	useEffect(() => {
		if (status === 'idle') void BookmarkCommands.load();
	}, [status]);
	useEffect(() => () => BookmarkCommands.closeView(), []);
	const handleScroll = (event: React.UIEvent<HTMLDivElement>) => {
		const target = event.currentTarget;
		setScrolled(target.scrollTop > 0);
		if ((target.scrollTop + target.offsetHeight) / target.scrollHeight > 0.8 && hasMore && !loadingMore) {
			void BookmarkCommands.loadMore();
		}
	};
	const runMenuAction = (action: BookmarkAction) => {
		const item = menuItem;
		setMenuItem(null);
		if (!item) return;
		if (action === 'jump') onJump(item);
		else if (action === 'label') setEditingId(item.id);
		else runBookmarkAction(i18n, item, action);
	};
	const pending = status === 'loading' || status === 'idle' || (searchActive && searching && items.length === 0);
	const filtered = searchActive || onlyWithFiles;
	const showToolbar = status !== 'failed' && !(status === 'loaded' && items.length === 0 && !filtered && !query);
	const filterLabel = i18n._(ONLY_WITH_FILES_DESCRIPTOR);
	const toolbar = showToolbar && (
		<div
			className={clsx(styles.toolbar, mobile && styles.toolbarMobile, scrolled && styles.toolbarScrolled)}
			data-flx="favorites.bookmarks-list.toolbar"
		>
			<div className={styles.toolbarInner} data-flx="favorites.bookmarks-list.toolbar-inner">
				<PickerSearchInput
					value={query}
					onChange={BookmarkCommands.setQuery}
					placeholder={i18n._(SEARCH_BOOKMARKS_DESCRIPTOR)}
					data-flx="favorites.bookmarks-list.search"
				/>
				<Tooltip text={filterLabel} position="bottom" data-flx="favorites.bookmarks-list.filter-tooltip">
					<FocusRing offset={-2} data-flx="favorites.bookmarks-list.filter-focus-ring">
						<button
							type="button"
							className={clsx(
								styles.filterButton,
								mobile && styles.filterButtonMobile,
								onlyWithFiles && styles.filterButtonActive,
							)}
							aria-label={filterLabel}
							aria-pressed={onlyWithFiles}
							onClick={() => BookmarkCommands.setOnlyWithFiles(!onlyWithFiles)}
							data-flx="favorites.bookmarks-list.filter"
						>
							<PaperclipIcon
								weight="bold"
								className={styles.filterIcon}
								data-flx="favorites.bookmarks-list.filter-icon"
							/>
						</button>
					</FocusRing>
				</Tooltip>
			</div>
		</div>
	);
	let content: React.ReactNode;
	if (pending) {
		content = <LoadingCards mobile={mobile} data-flx="favorites.bookmarks-list.loading-cards" />;
	} else if (status === 'failed') {
		content = (
			<StateMessage
				icon={WarningCircleIcon}
				title={i18n._(COULD_NOT_LOAD_BOOKMARKS_DESCRIPTOR)}
				description={i18n._(CHECK_CONNECTION_DESCRIPTOR)}
				action={
					<Button
						variant="secondary"
						small
						onClick={() => void BookmarkCommands.load()}
						data-flx="favorites.bookmarks-list.try-again"
					>
						{i18n._(TRY_AGAIN_DESCRIPTOR)}
					</Button>
				}
				data-flx="favorites.bookmarks-list.failed"
			/>
		);
	} else if (items.length === 0) {
		content = filtered ? (
			<StateMessage
				icon={MagnifyingGlassIcon}
				title={i18n._(NO_RESULTS_DESCRIPTOR)}
				description={i18n._(TRY_ANOTHER_WORD_DESCRIPTOR)}
				data-flx="favorites.bookmarks-list.no-results"
			/>
		) : (
			<StateMessage
				icon={BookmarkSimpleIcon}
				title={i18n._(NO_BOOKMARKS_YET_DESCRIPTOR)}
				description={i18n._(BOOKMARK_MESSAGES_TO_SAVE_THEM_DESCRIPTOR)}
				data-flx="favorites.bookmarks-list.empty"
			/>
		);
	} else {
		content = (
			<NearViewportSurfaceContext.Provider value={resolveScrollSurface}>
				<Scroller
					className={clsx(styles.scroller, mobile && styles.scrollerMobile)}
					onScroll={handleScroll}
					key="bookmarks-list-scroller"
					ref={scrollerRef}
					data-flx="favorites.bookmarks-list.scroller"
				>
					<div className={styles.list} data-flx="favorites.bookmarks-list.list">
						{groups.map((group) => {
							const first = group.items[0];
							return (
								<section key={group.key} className={styles.group} data-flx="favorites.bookmarks-list.group">
									<InboxMessageHeader
										channel={bookmarkChannel(first)}
										fallbackGuild={bookmarkGuild(first)}
										onClick={first.available ? () => onJump(first) : undefined}
										className={styles.groupHeader}
										data-flx="favorites.bookmarks-list.group-header"
									/>
									{group.items.map((item) => (
										<BookmarkCard
											key={item.id}
											item={item}
											mobile={mobile}
											page={page}
											onJump={onJump}
											onOpenMenu={setMenuItem}
											editingLabel={editingId === item.id}
											onEditLabel={setEditingId}
											data-flx="favorites.bookmarks-list.bookmark-card"
										/>
									))}
								</section>
							);
						})}
						{loadingMore && (
							<div className={previewStyles.loadingState} data-flx="favorites.bookmarks-list.loading-more">
								<Spinner data-flx="favorites.bookmarks-list.loading-more-spinner" />
							</div>
						)}
						{searchActive && partial && (
							<p className={styles.partial} data-flx="favorites.bookmarks-list.partial">
								{i18n._(NEWEST_BOOKMARKS_SEARCHED_DESCRIPTOR)}
							</p>
						)}
						{!hasMore && !loadingMore && !(searchActive && partial) && (
							<div className={clsx(previewStyles.endState, styles.end)} data-flx="favorites.bookmarks-list.end">
								<div className={previewStyles.endStateContent} data-flx="favorites.bookmarks-list.end-content">
									<FlagCheckeredIcon
										weight="fill"
										className={previewStyles.endStateIcon}
										data-flx="favorites.bookmarks-list.end-icon"
									/>
									<div className={previewStyles.endStateTextContainer} data-flx="favorites.bookmarks-list.end-text">
										<h3 className={previewStyles.endStateTitle} data-flx="favorites.bookmarks-list.end-title">
											{i18n._(END_OF_BOOKMARKS_TITLE_DESCRIPTOR)}
										</h3>
										<p
											className={previewStyles.endStateDescription}
											data-flx="favorites.bookmarks-list.end-description"
										>
											{i18n._(END_OF_BOOKMARKS_TEXT_DESCRIPTOR)}
										</p>
									</div>
								</div>
							</div>
						)}
					</div>
				</Scroller>
			</NearViewportSurfaceContext.Provider>
		);
	}
	const menuActions = menuItem ? bookmarkActions(menuItem) : [];
	const toSheetItem = (action: BookmarkAction) => ({
		icon: BOOKMARK_MENU_ICONS[action],
		label: i18n._(bookmarkActionLabel(action)),
		onClick: () => runMenuAction(action),
		danger: action === 'report',
	});
	const sheetGroups: Array<MenuGroupType> = menuItem
		? [
				{items: menuActions.filter((action) => action !== 'report').map(toSheetItem)},
				{items: menuActions.filter((action) => action === 'report').map(toSheetItem)},
			].filter((group) => group.items.length > 0)
		: [];
	return (
		<div className={clsx(styles.view, page && styles.page)} data-flx="favorites.bookmarks-list.view">
			{toolbar}
			{content}
			{mobile && (
				<MenuBottomSheet
					isOpen={menuItem !== null}
					onClose={() => setMenuItem(null)}
					groups={sheetGroups}
					data-flx="favorites.bookmarks-list.menu-bottom-sheet"
				/>
			)}
		</div>
	);
});

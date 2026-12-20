// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import styles from '@app/features/channel/components/GifPicker.module.css';
import type {GifPickerState} from '@app/features/channel/components/pickers/gif/GifPickerState';
import {PickerSearchInput} from '@app/features/channel/components/shared/PickerSearchInput';
import ExpressionPicker from '@app/features/emoji/state/ExpressionPicker';
import {OPEN_FAVORITES_DESCRIPTOR} from '@app/features/favorites/components/FavoritesMessages';
import FavoritesPickerSettings from '@app/features/favorites/state/FavoritesPickerSettings';
import {GIFS_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {isIMEComposing} from '@app/features/messaging/utils/IMECompositionUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {CheckboxItem} from '@app/features/ui/action_menu/ContextMenu';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {ArrowLeftIcon} from '@app/features/ui/icons/DirectionalIcons';
import {MenuBottomSheet, type MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {DotsThreeIcon, StarIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

const TRENDING_GIFS_DESCRIPTOR = msg({
	message: 'Trending GIFs',
	comment: 'Short label in the channel and chat gif picker header. Keep it concise.',
});
const FAVORITE_GIFS_DESCRIPTOR = msg({
	message: 'Favorite GIFs',
	comment: 'Short label in the channel and chat gif picker header. Keep it concise.',
});
const FAVORITE_PROVIDER_GIFS_DESCRIPTOR = msg({
	message: 'Favorite {gifProviderName} GIFs',
	comment:
		'Short label in the gif picker header when the favorite GIFs view shows only GIFs from the GIF provider. Keep it concise. Preserve {gifProviderName}; it is inserted by code.',
});
const BACK_TO_GIF_CATEGORIES_DESCRIPTOR = msg({
	message: 'Back to GIF categories',
	comment: 'Button or menu action label in the channel and chat gif picker header. Keep it concise.',
});
const SEARCH_DESCRIPTOR = msg({
	message: 'Search {gifProviderName}',
	comment:
		'Button or menu action label in the channel and chat gif picker header. Keep it concise. Preserve {gifProviderName}; it is inserted by code.',
});
const FAVORITE_GIF_OPTIONS_DESCRIPTOR = msg({
	message: 'Favorite GIF options',
	comment: 'Tooltip and label of the menu button in the favorite GIFs view of the gif picker.',
});
const PROVIDER_GIFS_ONLY_DESCRIPTOR = msg({
	message: '{gifProviderName} GIFs only',
	comment:
		'Checkbox menu item in the favorite GIFs view of the gif picker. When on, only favorite GIFs from the GIF provider show. Preserve {gifProviderName}; it is inserted by code.',
});

function openFavoritesTab(): void {
	ExpressionPicker.setTab('memes');
}

const FavoriteGifsDesktopMenu = observer(({i18n, onClose}: {i18n: I18n; onClose: () => void}) => (
	<>
		<MenuGroup data-flx="channel.pickers.gif.gif-picker-header.favorites-menu.open-group">
			<MenuItem
				icon={
					<StarIcon
						weight="fill"
						size={remFromPx(20)}
						data-flx="channel.pickers.gif.gif-picker-header.favorites-menu.open-icon"
					/>
				}
				onClick={() => {
					onClose();
					openFavoritesTab();
				}}
				data-flx="channel.pickers.gif.gif-picker-header.favorites-menu.open-favorites"
			>
				{i18n._(OPEN_FAVORITES_DESCRIPTOR)}
			</MenuItem>
		</MenuGroup>
		<MenuGroup data-flx="channel.pickers.gif.gif-picker-header.favorites-menu.filter-group">
			<CheckboxItem
				checked={FavoritesPickerSettings.gifsProviderOnly}
				onCheckedChange={FavoritesPickerSettings.setGifsProviderOnly}
				data-flx="channel.pickers.gif.gif-picker-header.favorites-menu.provider-only"
			>
				{i18n._(PROVIDER_GIFS_ONLY_DESCRIPTOR, {gifProviderName: RuntimeConfig.gifProviderDisplayName})}
			</CheckboxItem>
		</MenuGroup>
	</>
));

function favoriteGifsSheetGroups(i18n: I18n, onClose: () => void): Array<MenuGroupType> {
	return [
		{
			items: [
				{
					icon: (
						<StarIcon
							weight="fill"
							size={remFromPx(20)}
							data-flx="channel.pickers.gif.gif-picker-header.favorites-sheet.open-icon"
						/>
					),
					label: i18n._(OPEN_FAVORITES_DESCRIPTOR),
					onClick: () => {
						onClose();
						openFavoritesTab();
					},
				},
			],
		},
		{
			items: [
				{
					label: i18n._(PROVIDER_GIFS_ONLY_DESCRIPTOR, {gifProviderName: RuntimeConfig.gifProviderDisplayName}),
					checked: FavoritesPickerSettings.gifsProviderOnly,
					onChange: FavoritesPickerSettings.setGifsProviderOnly,
				},
			],
		},
	];
}

const FavoriteGifsMenuButton = observer(() => {
	const {i18n} = useLingui();
	const [menuOpen, setMenuOpen] = useState(false);
	const label = i18n._(FAVORITE_GIF_OPTIONS_DESCRIPTOR);
	const touch = MobileLayout.enabled;
	const openMenu = (event: React.MouseEvent<HTMLButtonElement>) => {
		setMenuOpen(true);
		if (touch) return;
		ContextMenuCommands.openFromElementBottomRight(
			event,
			({onClose}) => (
				<FavoriteGifsDesktopMenu
					i18n={i18n}
					onClose={onClose}
					data-flx="channel.pickers.gif.gif-picker-header.favorites-menu"
				/>
			),
			{onClose: () => setMenuOpen(false)},
		);
	};
	return (
		<>
			<Tooltip text={label} position="top" data-flx="channel.pickers.gif.gif-picker-header.menu-tooltip">
				<FocusRing offset={-2} data-flx="channel.pickers.gif.gif-picker-header.menu-focus-ring">
					<button
						type="button"
						className={clsx(styles.searchBarBackButton, menuOpen && styles.searchBarButtonActive)}
						aria-label={label}
						aria-haspopup="menu"
						aria-expanded={menuOpen}
						onClick={openMenu}
						data-flx="channel.pickers.gif.gif-picker-header.menu-button"
					>
						<DotsThreeIcon
							size={remFromPx(20)}
							weight="bold"
							data-flx="channel.pickers.gif.gif-picker-header.menu-icon"
						/>
					</button>
				</FocusRing>
			</Tooltip>
			{touch && (
				<MenuBottomSheet
					isOpen={menuOpen}
					onClose={() => setMenuOpen(false)}
					title={label}
					groups={favoriteGifsSheetGroups(i18n, () => setMenuOpen(false))}
					data-flx="channel.pickers.gif.gif-picker-header.favorites-sheet"
				/>
			)}
		</>
	);
});

export const GifPickerHeader = observer(
	({
		store,
		inputRef,
	}: {
		store: GifPickerState;
		inputRef: React.RefObject<HTMLInputElement | null> | React.RefObject<HTMLInputElement>;
	}) => {
		const {i18n} = useLingui();
		const gifProviderName = RuntimeConfig.gifProviderDisplayName;
		if (store.view !== 'default') {
			const title = (() => {
				if (store.view === 'trending') return i18n._(TRENDING_GIFS_DESCRIPTOR);
				if (store.view === 'favorites' && FavoritesPickerSettings.gifsProviderOnly) {
					return i18n._(FAVORITE_PROVIDER_GIFS_DESCRIPTOR, {gifProviderName});
				}
				if (store.view === 'favorites') return i18n._(FAVORITE_GIFS_DESCRIPTOR);
				return i18n._(GIFS_DESCRIPTOR);
			})();
			return (
				<div
					className={styles.searchBarContainer}
					data-flx="channel.pickers.gif.gif-picker-header.search-bar-container"
				>
					<div
						className={styles.searchBarTitleWrapper}
						data-flx="channel.pickers.gif.gif-picker-header.search-bar-title-wrapper"
					>
						<div
							className={styles.searchBarTitleLeft}
							data-flx="channel.pickers.gif.gif-picker-header.search-bar-title-left"
						>
							<FocusRing offset={-2} data-flx="channel.pickers.gif.gif-picker-header.focus-ring">
								<button
									type="button"
									className={styles.searchBarBackButton}
									onClick={store.goToDefaultView}
									aria-label={i18n._(BACK_TO_GIF_CATEGORIES_DESCRIPTOR)}
									data-flx="channel.pickers.gif.gif-picker-header.search-bar-back-button.go-to-default-view"
								>
									<ArrowLeftIcon
										size={remFromPx(20)}
										weight="regular"
										data-flx="channel.pickers.gif.gif-picker-header.arrow-left-icon"
									/>
								</button>
							</FocusRing>
							<div className={styles.searchBarTitle} data-flx="channel.pickers.gif.gif-picker-header.search-bar-title">
								{title}
							</div>
						</div>
						{store.view === 'favorites' && (
							<FavoriteGifsMenuButton data-flx="channel.pickers.gif.gif-picker-header.favorite-gifs-menu-button" />
						)}
					</div>
				</div>
			);
		}
		const handleKeyDown = (event: React.KeyboardEvent<HTMLInputElement>) => {
			if (isIMEComposing(event)) {
				return;
			}
			if (event.key === 'Enter') {
				event.preventDefault();
				store.flushSearch();
			}
		};
		return (
			<PickerSearchInput
				value={store.searchTerm}
				onChange={store.setSearchTerm}
				placeholder={i18n._(SEARCH_DESCRIPTOR, {gifProviderName})}
				inputRef={inputRef}
				showBackButton={!!store.searchTerm.trim()}
				onBackButtonClick={() => store.setSearchTerm('')}
				onKeyDown={handleKeyDown}
				data-flx="channel.pickers.gif.gif-picker-header.picker-search-input.set-search-term"
			/>
		);
	},
);

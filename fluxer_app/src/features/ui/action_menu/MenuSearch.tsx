// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/ui/action_menu/ContextMenu.module.css';
import {Scroller} from '@app/features/ui/components/Scroller';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Menu} from '@base-ui/react/menu';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {MagnifyingGlassIcon} from '@phosphor-icons/react';
import type React from 'react';
import {createContext, useCallback, useContext, useRef} from 'react';

export const MENU_SEARCH_MIN_ITEMS = 9;

export const MENU_SEARCH_NO_RESULTS_DESCRIPTOR = msg({
	message: 'No results',
	comment: 'Shown in a searchable menu or menu sheet when nothing matches what the person typed.',
});
export const MENU_SEARCH_ROLES_DESCRIPTOR = msg({
	message: 'Search roles',
	comment: 'Placeholder and accessible label of the search field at the top of a long list of roles in a menu.',
});

export interface MenuSearchOptions {
	readonly placeholder: string;
	readonly itemCount: number;
}

export function isMenuSearchEnabled(search: MenuSearchOptions | undefined): search is MenuSearchOptions {
	return search != null && search.itemCount >= MENU_SEARCH_MIN_ITEMS;
}

export function menuSearch(
	i18n: {_: (descriptor: MessageDescriptor) => string},
	descriptor: MessageDescriptor,
	itemCount: number,
): MenuSearchOptions {
	return {placeholder: i18n._(descriptor), itemCount};
}

const MenuSearchClearContext = createContext<() => void>(() => {});
const MenuSearchQueryContext = createContext('');

export function useMenuSearchQuery(): string {
	return useContext(MenuSearchQueryContext);
}

interface MenuSearchRootProps {
	readonly query: string;
	readonly onQueryChange: (query: string) => void;
	readonly children: React.ReactNode;
}

export function MenuSearchRoot({query, onQueryChange, children}: MenuSearchRootProps): React.ReactElement {
	const {i18n} = useLingui();
	const clear = useCallback(() => onQueryChange(''), [onQueryChange]);
	return (
		<MenuSearchClearContext.Provider value={clear}>
			<MenuSearchQueryContext.Provider value={query}>
				<Menu.FilterProvider
					autoHighlight={true}
					locale={i18n.locale}
					value={query}
					onValueChange={onQueryChange}
					data-flx="ui.action-menu.menu-search.filter-provider"
				>
					{children}
				</Menu.FilterProvider>
			</MenuSearchQueryContext.Provider>
		</MenuSearchClearContext.Provider>
	);
}

export function MenuSearchField({placeholder}: {readonly placeholder: string}): React.ReactElement {
	const clear = useContext(MenuSearchClearContext);
	const inputRef = useRef<HTMLInputElement>(null);
	const fieldRef = useRef<HTMLDivElement>(null);
	const handleKeyDown = useCallback(
		(event: React.KeyboardEvent<HTMLInputElement> & {preventBaseUIHandler?: () => void}) => {
			if (event.key !== 'Escape' || event.currentTarget.value === '') return;
			event.preventDefault();
			event.stopPropagation();
			event.preventBaseUIHandler?.();
			clear();
		},
		[clear],
	);
	return (
		<FocusRing
			focusTarget={inputRef}
			ringTarget={fieldRef}
			offset={-2}
			data-flx="ui.action-menu.menu-search.focus-ring"
		>
			<div ref={fieldRef} className={styles.searchField} data-flx="ui.action-menu.menu-search.search-field">
				<MagnifyingGlassIcon
					className={styles.searchIcon}
					weight="bold"
					aria-hidden={true}
					data-flx="ui.action-menu.menu-search.search-icon"
				/>
				<Menu.Input
					ref={inputRef}
					className={styles.searchInput}
					placeholder={placeholder}
					aria-label={placeholder}
					autoComplete="off"
					spellCheck={false}
					onKeyDown={handleKeyDown}
					data-menu-search="true"
					data-flx="ui.action-menu.menu-search.input"
				/>
			</div>
		</FocusRing>
	);
}

export function MenuSearchList({children}: {readonly children: React.ReactNode}): React.ReactElement {
	const {i18n} = useLingui();
	return (
		<>
			<Menu.Empty className={styles.searchEmpty} data-flx="ui.action-menu.menu-search.empty">
				{i18n._(MENU_SEARCH_NO_RESULTS_DESCRIPTOR)}
			</Menu.Empty>
			<Scroller
				className={styles.searchScroller}
				overflow="auto"
				fade={false}
				data-flx="ui.action-menu.menu-search.scroller"
			>
				<Menu.List className={styles.searchList} data-flx="ui.action-menu.menu-search.list">
					{children}
				</Menu.List>
			</Scroller>
		</>
	);
}

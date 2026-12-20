// SPDX-License-Identifier: AGPL-3.0-or-later

import menuStyles from '@app/shell_overlay/ShellMenu.module.css';
import {clampMenuStart, fitsMenuEnd, fitsMenuStart, moveMenuFocus} from '@app/shell_overlay/ShellMenuFocus';
import styles from '@app/tabstrip/StripPopovers.module.css';
import {CaretRightIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';
import {useEffect, useLayoutEffect, useRef, useState} from 'react';

const SUBMENU_INSET_PX = 7;
const SUBMENU_OFFSET_PX = 10;

export interface StripMenuItem {
	readonly id: string;
	readonly label: string;
	readonly icon: React.ReactNode;
	readonly disabled?: boolean;
	readonly submenu?: ReadonlyArray<StripMenuEntry>;
	readonly onSelect?: () => void;
}

export type StripMenuEntry = StripMenuItem | 'separator';

export interface StripViewport {
	readonly width: number;
	readonly height: number;
}

export interface StripMenuPlacement {
	readonly x: number;
	readonly y: number;
	readonly side: {readonly start: number; readonly end: number} | null;
}

interface StripMenuProps {
	readonly entries: ReadonlyArray<StripMenuEntry>;
	readonly label: string;
	readonly placement: StripMenuPlacement;
	readonly rtl: boolean;
	readonly viewport: StripViewport | null;
	readonly focusFirst: boolean;
	readonly onSelect: (item: StripMenuItem) => void;
	readonly onDismiss: () => void;
	readonly onBack?: () => void;
}

interface MenuPosition {
	readonly left: number;
	readonly top: number;
}

function placeMenu(
	placement: StripMenuPlacement,
	rtl: boolean,
	width: number,
	height: number,
	viewport: StripViewport,
): MenuPosition {
	const top = clampMenuStart(
		placement.side === null ? placement.y : placement.y - SUBMENU_INSET_PX,
		height,
		viewport.height,
	);
	if (placement.side !== null) {
		const {start, end} = placement.side;
		let left = rtl ? start - width : end;
		if (!rtl && !fitsMenuEnd(left + width, viewport.width)) left = start - width;
		if (rtl && !fitsMenuStart(left)) left = end;
		return {left: clampMenuStart(left, width, viewport.width), top};
	}
	let left = rtl ? placement.x - width : placement.x;
	if (!rtl && !fitsMenuEnd(left + width, viewport.width)) left = placement.x - width;
	if (rtl && !fitsMenuStart(left)) left = placement.x;
	const flipped = fitsMenuEnd(placement.y + height, viewport.height) ? placement.y : placement.y - height;
	return {left: clampMenuStart(left, width, viewport.width), top: clampMenuStart(flipped, height, viewport.height)};
}

function isItem(entry: StripMenuEntry): entry is StripMenuItem {
	return entry !== 'separator';
}

export function StripMenu({
	entries,
	label,
	placement,
	rtl,
	viewport,
	focusFirst,
	onSelect,
	onDismiss,
	onBack,
}: StripMenuProps) {
	const menuRef = useRef<HTMLDivElement>(null);
	const [position, setPosition] = useState<MenuPosition | null>(null);
	const [submenu, setSubmenu] = useState<{readonly id: string; readonly placement: StripMenuPlacement} | null>(null);
	const [submenuByKey, setSubmenuByKey] = useState(false);
	const [highlightedId, setHighlightedId] = useState<string | null>(null);
	useLayoutEffect(() => {
		const element = menuRef.current;
		if (element === null || viewport === null) return;
		const rect = element.getBoundingClientRect();
		setPosition(placeMenu(placement, rtl, rect.width, rect.height, viewport));
	}, [placement, rtl, viewport, entries]);
	const shown = position !== null;
	const nested = onBack !== undefined;
	useEffect(() => {
		if (!shown) return;
		if (focusFirst) moveMenuFocus(menuRef.current, 'first');
		else if (!nested) menuRef.current?.focus();
	}, [shown, focusFirst, nested]);
	const openSubmenu = (item: StripMenuItem, element: HTMLElement, byKey: boolean) => {
		const rect = element.getBoundingClientRect();
		setSubmenuByKey(byKey);
		setSubmenu({
			id: item.id,
			placement: {
				x: rect.left,
				y: rect.top,
				side: {start: rect.left - SUBMENU_OFFSET_PX, end: rect.right + SUBMENU_OFFSET_PX},
			},
		});
	};
	const activate = (item: StripMenuItem, element: HTMLElement, byKey: boolean) => {
		if (item.disabled === true) return;
		if (item.submenu !== undefined) openSubmenu(item, element, byKey);
		else onSelect(item);
	};
	const onKeyDown = (event: React.KeyboardEvent<HTMLDivElement>) => {
		const forward = rtl ? 'ArrowLeft' : 'ArrowRight';
		const backward = rtl ? 'ArrowRight' : 'ArrowLeft';
		const focused = document.activeElement as HTMLElement | null;
		const item = entries.filter(isItem).find((candidate) => focused?.dataset.menuItemId === candidate.id);
		if (event.key === 'ArrowDown') moveMenuFocus(menuRef.current, 1);
		else if (event.key === 'ArrowUp') moveMenuFocus(menuRef.current, -1);
		else if (event.key === 'Home') moveMenuFocus(menuRef.current, 'first');
		else if (event.key === 'End') moveMenuFocus(menuRef.current, 'last');
		else if (event.key === forward && item?.submenu !== undefined && focused !== null) activate(item, focused, true);
		else if ((event.key === 'Enter' || event.key === ' ') && item !== undefined && focused !== null)
			activate(item, focused, true);
		else if ((event.key === backward || event.key === 'Escape') && onBack !== undefined) onBack();
		else if (event.key === 'Escape' || event.key === 'Tab') onDismiss();
		else return;
		event.preventDefault();
		event.stopPropagation();
	};
	const openItem = entries.filter(isItem).find((item) => item.id === submenu?.id);
	return (
		<>
			<div
				ref={menuRef}
				role="menu"
				tabIndex={-1}
				aria-label={label}
				dir={rtl ? 'rtl' : 'ltr'}
				className={clsx(menuStyles.menu, styles.menu)}
				style={position === null ? {visibility: 'hidden'} : {left: position.left, top: position.top}}
				onKeyDown={onKeyDown}
				onMouseLeave={() => {
					if (submenu === null) menuRef.current?.focus();
				}}
				data-flx="tabstrip.strip-menu.menu"
			>
				{entries.map((entry, index) =>
					isItem(entry) ? (
						<button
							key={entry.id}
							type="button"
							role="menuitem"
							tabIndex={-1}
							aria-disabled={entry.disabled === true}
							aria-haspopup={entry.submenu === undefined ? undefined : 'menu'}
							aria-expanded={entry.submenu === undefined ? undefined : submenu?.id === entry.id}
							className={clsx(menuStyles.item, entry.disabled === true && menuStyles.disabled)}
							onFocus={() => setHighlightedId(entry.id)}
							onBlur={() => setHighlightedId(null)}
							onMouseEnter={(event) => {
								if (entry.disabled === true) {
									menuRef.current?.focus();
									setSubmenu(null);
									return;
								}
								event.currentTarget.focus();
								if (entry.submenu !== undefined) openSubmenu(entry, event.currentTarget, false);
								else setSubmenu(null);
							}}
							onClick={(event) => activate(entry, event.currentTarget, false)}
							data-menu-item-id={entry.id}
							data-highlighted={highlightedId === entry.id ? '' : undefined}
							data-flx="tabstrip.strip-menu.item"
						>
							<span className={menuStyles.label} data-flx="tabstrip.strip-menu.label">
								{entry.label}
							</span>
							<span className={menuStyles.icon} aria-hidden data-flx="tabstrip.strip-menu.icon">
								{entry.submenu === undefined ? (
									entry.icon
								) : (
									<CaretRightIcon
										size={14}
										weight="bold"
										className={styles.submenuCaret}
										data-flx="tabstrip.strip-menu.submenu-caret"
									/>
								)}
							</span>
						</button>
					) : (
						<div
							key={`separator-${index.toString()}`}
							role="separator"
							className={menuStyles.separator}
							data-flx="tabstrip.strip-menu.separator"
						/>
					),
				)}
			</div>
			{submenu !== null && openItem?.submenu !== undefined && (
				<StripMenu
					key={submenu.id}
					entries={openItem.submenu}
					label={openItem.label}
					placement={submenu.placement}
					rtl={rtl}
					viewport={viewport}
					focusFirst={submenuByKey}
					onSelect={onSelect}
					onDismiss={onDismiss}
					onBack={() => {
						setSubmenu(null);
						menuRef.current?.querySelector<HTMLElement>(`[data-menu-item-id="${CSS.escape(submenu.id)}"]`)?.focus();
					}}
					data-flx="tabstrip.strip-menu.submenu"
				/>
			)}
		</>
	);
}

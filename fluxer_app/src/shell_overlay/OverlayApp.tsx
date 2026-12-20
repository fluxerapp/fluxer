// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/shell_overlay/OverlayApp.module.css';
import type {
	DesktopOverlayAPI,
	DesktopOverlayMenu,
	DesktopOverlayMenuEntry,
	DesktopOverlayMenuItem,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {
	ArrowDownIcon,
	ArrowUpIcon,
	MoonIcon,
	SidebarSimpleIcon,
	SignOutIcon,
	UserSwitchIcon,
	XIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';
import {useEffect, useLayoutEffect, useRef, useState} from 'react';

const VIEWPORT_MARGIN_PX = 8;
const SIDE_GAP_PX = 4;
const ICON_SIZE_PX = 18;

interface MenuPosition {
	readonly left: number;
	readonly top: number;
}

function MenuIcon({name}: {readonly name: string | null}) {
	switch (name) {
		case 'open':
			return (
				<UserSwitchIcon
					size={ICON_SIZE_PX}
					weight="fill"
					data-flx="shell-overlay.overlay-app.menu-icon.user-switch-icon"
				/>
			);
		case 'moveUp':
			return (
				<ArrowUpIcon size={ICON_SIZE_PX} weight="bold" data-flx="shell-overlay.overlay-app.menu-icon.arrow-up-icon" />
			);
		case 'moveDown':
			return (
				<ArrowDownIcon
					size={ICON_SIZE_PX}
					weight="bold"
					data-flx="shell-overlay.overlay-app.menu-icon.arrow-down-icon"
				/>
			);
		case 'unload':
			return <MoonIcon size={ICON_SIZE_PX} weight="fill" data-flx="shell-overlay.overlay-app.menu-icon.moon-icon" />;
		case 'signOut':
			return (
				<SignOutIcon size={ICON_SIZE_PX} weight="fill" data-flx="shell-overlay.overlay-app.menu-icon.sign-out-icon" />
			);
		case 'hideRail':
			return (
				<SidebarSimpleIcon
					size={ICON_SIZE_PX}
					weight="fill"
					data-flx="shell-overlay.overlay-app.menu-icon.sidebar-simple-icon"
				/>
			);
		case 'cancelSignIn':
			return <XIcon size={ICON_SIZE_PX} weight="bold" data-flx="shell-overlay.overlay-app.menu-icon.x-icon" />;
		default:
			return null;
	}
}

function isItem(entry: DesktopOverlayMenuEntry): entry is DesktopOverlayMenuItem {
	return !('separator' in entry);
}

function clampStart(start: number, size: number, viewport: number): number {
	return Math.max(VIEWPORT_MARGIN_PX, Math.min(start, viewport - size - VIEWPORT_MARGIN_PX));
}

function placeMenu(menu: DesktopOverlayMenu, width: number, height: number): MenuPosition {
	const viewportWidth = window.innerWidth;
	const viewportHeight = window.innerHeight;
	if (menu.align === 'side') {
		return {
			left: clampStart(menu.x + SIDE_GAP_PX, width, viewportWidth),
			top: clampStart(menu.y, height, viewportHeight),
		};
	}
	const opensBackwards = menu.direction === 'rtl';
	let left = opensBackwards ? menu.x - width : menu.x;
	if (!opensBackwards && left + width > viewportWidth - VIEWPORT_MARGIN_PX) left = menu.x - width;
	if (opensBackwards && left < VIEWPORT_MARGIN_PX) left = menu.x;
	const top = menu.y + height > viewportHeight - VIEWPORT_MARGIN_PX ? menu.y - height : menu.y;
	return {left: clampStart(left, width, viewportWidth), top: clampStart(top, height, viewportHeight)};
}

function enabledItems(container: HTMLElement | null): Array<HTMLElement> {
	if (container === null) return [];
	return Array.from(container.querySelectorAll<HTMLElement>('[role="menuitem"]:not([aria-disabled="true"])'));
}

function moveFocus(container: HTMLElement | null, step: 1 | -1 | 'first' | 'last'): void {
	const items = enabledItems(container);
	if (items.length === 0) return;
	if (step === 'first' || step === 'last') {
		items[step === 'first' ? 0 : items.length - 1]?.focus();
		return;
	}
	const index = items.indexOf(document.activeElement as HTMLElement);
	if (index === -1) {
		items[step === 1 ? 0 : items.length - 1]?.focus();
		return;
	}
	items[(index + step + items.length) % items.length]?.focus();
}

function OverlayMenu({menu, api}: {readonly menu: DesktopOverlayMenu; readonly api: DesktopOverlayAPI}) {
	const menuRef = useRef<HTMLDivElement>(null);
	const [position, setPosition] = useState<MenuPosition | null>(null);
	const dismiss = () => api.dismiss(menu.menuId);
	useLayoutEffect(() => {
		const element = menuRef.current;
		if (element === null) return;
		const rect = element.getBoundingClientRect();
		setPosition(placeMenu(menu, rect.width, rect.height));
	}, [menu]);
	useEffect(() => {
		if (position === null) return;
		if (menu.keyboard) moveFocus(menuRef.current, 'first');
		else menuRef.current?.focus();
		const frame = window.requestAnimationFrame(() => api.shown(menu.menuId));
		return () => window.cancelAnimationFrame(frame);
	}, [api, menu, position]);
	useEffect(() => {
		const dismissOutside = (event: Event) => {
			if (event.type === 'contextmenu') event.preventDefault();
			if (!(event.target instanceof Node && menuRef.current?.contains(event.target))) api.dismiss(menu.menuId);
		};
		const onBlur = () => api.dismiss(menu.menuId);
		document.addEventListener('pointerdown', dismissOutside);
		document.addEventListener('contextmenu', dismissOutside);
		window.addEventListener('blur', onBlur);
		return () => {
			document.removeEventListener('pointerdown', dismissOutside);
			document.removeEventListener('contextmenu', dismissOutside);
			window.removeEventListener('blur', onBlur);
		};
	}, [api, menu.menuId]);
	const onKeyDown = (event: React.KeyboardEvent) => {
		if (event.key === 'ArrowDown') moveFocus(menuRef.current, 1);
		else if (event.key === 'ArrowUp') moveFocus(menuRef.current, -1);
		else if (event.key === 'Home') moveFocus(menuRef.current, 'first');
		else if (event.key === 'End') moveFocus(menuRef.current, 'last');
		else if (event.key === 'Escape' || event.key === 'Tab') dismiss();
		else return;
		event.preventDefault();
	};
	return (
		<div
			ref={menuRef}
			role="menu"
			tabIndex={-1}
			aria-label={menu.label}
			dir={menu.direction}
			className={styles.menu}
			style={position === null ? {visibility: 'hidden'} : {left: position.left, top: position.top}}
			onKeyDown={onKeyDown}
			onMouseLeave={() => menuRef.current?.focus()}
			data-flx="shell-overlay.overlay-app.overlay-menu.menu.key-down"
		>
			{menu.entries.map((entry, index) =>
				isItem(entry) ? (
					<button
						key={entry.id}
						type="button"
						role="menuitem"
						tabIndex={-1}
						aria-disabled={!entry.enabled}
						className={clsx(styles.item, !entry.enabled && styles.disabled, entry.danger && styles.danger)}
						onMouseEnter={(event) => {
							if (entry.enabled) event.currentTarget.focus();
							else menuRef.current?.focus();
						}}
						onClick={() => {
							if (entry.enabled) api.select(menu.menuId, entry.id);
						}}
						data-flx="shell-overlay.overlay-app.overlay-menu.item.button"
					>
						<span className={styles.label} data-flx="shell-overlay.overlay-app.overlay-menu.label">
							{entry.label}
						</span>
						<span className={styles.icon} aria-hidden data-flx="shell-overlay.overlay-app.overlay-menu.icon">
							<MenuIcon name={entry.icon} data-flx="shell-overlay.overlay-app.overlay-menu.menu-icon" />
						</span>
					</button>
				) : (
					<div
						key={`separator-${index.toString()}`}
						role="separator"
						className={styles.separator}
						data-flx="shell-overlay.overlay-app.overlay-menu.separator"
					/>
				),
			)}
		</div>
	);
}

export function OverlayApp({api}: {readonly api: DesktopOverlayAPI}) {
	const [menu, setMenu] = useState<DesktopOverlayMenu | null>(null);
	useEffect(() => api.onMenu(setMenu), [api]);
	useLayoutEffect(() => {
		if (menu !== null) document.documentElement.dataset.theme = menu.theme;
	}, [menu]);
	useEffect(() => {
		if (menu !== null) return;
		let frame = window.requestAnimationFrame(() => {
			frame = window.requestAnimationFrame(() => api.cleared());
		});
		return () => window.cancelAnimationFrame(frame);
	}, [api, menu]);
	if (menu === null) return null;
	return <OverlayMenu key={menu.menuId} menu={menu} api={api} data-flx="shell-overlay.overlay-app.overlay-menu" />;
}

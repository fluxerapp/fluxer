// SPDX-License-Identifier: AGPL-3.0-or-later

import {describeDownload} from '@app/features/app/components/layout/DownloadStatus';
import {
	CANCEL_DOWNLOAD_DESCRIPTOR,
	CLEAR_LIST_DESCRIPTOR,
	DOWNLOADS_TITLE_DESCRIPTOR,
	REMOVE_DOWNLOAD_DESCRIPTOR,
	SHOW_IN_FOLDER_DESCRIPTOR,
} from '@app/features/app/components/layout/DownloadsMessages';
import colorStyles from '@app/features/desktop_tabs/components/TabGroupColors.module.css';
import {
	CLOSE_GROUP_DESCRIPTOR,
	COLLAPSE_GROUP_DESCRIPTOR,
	COLOR_DESCRIPTOR,
	EDIT_GROUP_DESCRIPTOR,
	EXPAND_GROUP_DESCRIPTOR,
	GROUP_NAME_DESCRIPTOR,
	TAB_GROUP_COLOR_DESCRIPTORS,
	UNGROUP_DESCRIPTOR,
	UNNAMED_GROUP_DESCRIPTOR,
} from '@app/features/desktop_tabs/components/TabGroupMessages';
import {
	ADD_TO_GROUP_DESCRIPTOR,
	ADD_TO_NEW_GROUP_DESCRIPTOR,
	CLOSE_OTHER_TABS_DESCRIPTOR,
	CLOSE_TAB_DESCRIPTOR,
	CLOSE_TABS_TO_THE_RIGHT_DESCRIPTOR,
	EXIT_SPLIT_VIEW_DESCRIPTOR,
	OPEN_IN_SPLIT_VIEW_DESCRIPTOR,
	PIN_TAB_DESCRIPTOR,
	REMOVE_FROM_GROUP_DESCRIPTOR,
	REVERSE_VIEWS_DESCRIPTOR,
	UNPIN_TAB_DESCRIPTOR,
} from '@app/features/desktop_tabs/components/TabStripMessages';
import {
	type LocationTab,
	TAB_GROUP_COLORS,
	type TabGroup,
	type TabGroupColor,
} from '@app/features/desktop_tabs/model/TabStripModel';
import {FluxerIconMark} from '@app/features/ui/components/icons/FluxerIconMark';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import FocusRingScope from '@app/features/ui/focus_ring/FocusRingScope';
import '@app/shell_overlay/ShellMenu.module.css';
import {
	StripMenu,
	type StripMenuEntry,
	type StripMenuItem,
	type StripMenuPlacement,
	type StripViewport,
} from '@app/tabstrip/StripMenu';
import {NEW_TAB_ACCOUNTS_DESCRIPTOR, NEW_TAB_IN_ACCOUNT_DESCRIPTOR} from '@app/tabstrip/StripMessages';
import styles from '@app/tabstrip/StripPopovers.module.css';
import type {PopoverAnchor, StripPopover, StripStore, StripTooltip} from '@app/tabstrip/StripStore';
import {splitGraphemes} from '@fluxer/constants/src/GraphemeUtils';
import type {
	DesktopStripAccount,
	DesktopStripAPI,
	DesktopStripState,
	DesktopTabsSplitArea,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {i18n} from '@lingui/core';
import {
	ArrowsLeftRightIcon,
	CaretDownIcon,
	CaretUpIcon,
	CheckIcon,
	FolderOpenIcon,
	FolderSimpleMinusIcon,
	FolderSimplePlusIcon,
	PencilSimpleIcon,
	PushPinIcon,
	PushPinSlashIcon,
	SquareSplitHorizontalIcon,
	UserPlusIcon,
	XIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useLayoutEffect, useRef, useState} from 'react';

const STRIP_HEIGHT_PX = 32;
const POPOVER_GAP_PX = 4;
const TOOLTIP_DELAY_MS = 500;
const TOOLTIP_WARM_MS = 300;
const TOOLTIP_MARGIN_PX = 8;
const TOOLTIP_SHADOW_PX = 24;
const ICON_SIZE_PX = 18;

let tooltipTimer: number | null = null;
let tooltipWarmUntil = 0;

function clearTooltipTimer(): void {
	if (tooltipTimer !== null) window.clearTimeout(tooltipTimer);
	tooltipTimer = null;
}

export interface TooltipHandlers {
	readonly onPointerEnter: (event: React.PointerEvent<HTMLElement>) => void;
	readonly onPointerLeave: () => void;
	readonly onPointerDown: () => void;
}

export function tooltipHandlers(store: StripStore, lines: () => ReadonlyArray<string>): TooltipHandlers {
	return {
		onPointerEnter: (event) => {
			if (event.buttons !== 0) return;
			const element = event.currentTarget;
			clearTooltipTimer();
			const show = () => {
				tooltipTimer = null;
				if (!element.isConnected) return;
				const rect = element.getBoundingClientRect();
				store.showTooltip({lines: lines(), x: rect.left, width: rect.width});
			};
			if (Date.now() < tooltipWarmUntil) show();
			else tooltipTimer = window.setTimeout(show, TOOLTIP_DELAY_MS);
		},
		onPointerLeave: () => {
			clearTooltipTimer();
			if (store.tooltip !== null) tooltipWarmUntil = Date.now() + TOOLTIP_WARM_MS;
			store.showTooltip(null);
		},
		onPointerDown: () => {
			clearTooltipTimer();
			tooltipWarmUntil = 0;
			store.showTooltip(null);
		},
	};
}

export function anchorFromEvent(event: React.MouseEvent<HTMLElement>): PopoverAnchor {
	return {x: event.clientX, y: event.clientY + POPOVER_GAP_PX, keyboard: false, opener: event.currentTarget};
}

export function anchorBelow(element: HTMLElement, keyboard: boolean, end = false): PopoverAnchor {
	const rect = element.getBoundingClientRect();
	const rtl = getComputedStyle(element).direction === 'rtl';
	const x = end !== rtl ? rect.right : rect.left;
	return {x, y: rect.bottom + POPOVER_GAP_PX, keyboard, opener: element};
}

function initialOf(text: string): string {
	return (splitGraphemes(text.trim())[0] ?? '').toUpperCase();
}

export function fillLabel(template: string, values: Readonly<Record<string, string>>): string {
	return template.replace(/\{(\w+)\}/gu, (match, name: string) => values[name] ?? match);
}

function AccountIcon({
	account,
	instanceIcons,
}: {
	readonly account: DesktopStripAccount;
	readonly instanceIcons: boolean;
}) {
	const image = instanceIcons ? account.instanceIconDataUrl : account.avatarDataUrl;
	let content: React.ReactNode = initialOf(instanceIcons ? account.host : account.displayName || account.username);
	if (image !== null) {
		content = <img src={image} alt="" draggable={false} data-flx="tabstrip.strip-popovers.account-icon.image" />;
	} else if (instanceIcons && !account.selfHosted) {
		content = <FluxerIconMark aria-hidden data-flx="tabstrip.strip-popovers.account-icon.mark" />;
	}
	return (
		<span className={styles.accountIcon} data-flx="tabstrip.strip-popovers.account-icon">
			{content}
		</span>
	);
}

function GroupDot({color}: {readonly color: TabGroupColor}) {
	return (
		<span
			className={clsx(styles.groupDot, colorStyles.color)}
			data-group-color={color}
			data-flx="tabstrip.strip-popovers.group-dot"
		/>
	);
}

function groupName(group: TabGroup): string {
	return group.name === '' ? i18n._(UNNAMED_GROUP_DESCRIPTOR) : group.name;
}

function splitEntries(store: StripStore, tab: LocationTab): Array<StripMenuEntry> {
	const model = store.model;
	const activeId = model.activeId;
	const split = model.pairedSplit;
	const entries: Array<StripMenuEntry> = [];
	if (activeId !== null && model.shownSplit?.rightId !== tab.id && model.canPair(activeId, tab.id)) {
		entries.push({
			id: 'openSplit',
			label: i18n._(OPEN_IN_SPLIT_VIEW_DESCRIPTOR),
			icon: (
				<SquareSplitHorizontalIcon size={ICON_SIZE_PX} weight="fill" data-flx="tabstrip.strip-popovers.split-icon" />
			),
			onSelect: () => model.openSplit(activeId, tab.id),
		});
	}
	if (split !== null && (split.leftId === tab.id || split.rightId === tab.id)) {
		if (entries.length > 0) entries.push('separator');
		if (model.canReverseSplit()) {
			entries.push({
				id: 'reverseSplit',
				label: i18n._(REVERSE_VIEWS_DESCRIPTOR),
				icon: <ArrowsLeftRightIcon size={ICON_SIZE_PX} weight="bold" data-flx="tabstrip.strip-popovers.reverse-icon" />,
				onSelect: model.reverseSplit,
			});
		}
		entries.push({
			id: 'exitSplit',
			label: i18n._(EXIT_SPLIT_VIEW_DESCRIPTOR),
			icon: (
				<SquareSplitHorizontalIcon
					size={ICON_SIZE_PX}
					weight="fill"
					data-flx="tabstrip.strip-popovers.exit-split-icon"
				/>
			),
			onSelect: model.exitSplit,
		});
	}
	if (entries.length > 0) entries.push('separator');
	return entries;
}

function tabMenu(store: StripStore, tab: LocationTab): ReadonlyArray<StripMenuEntry> {
	const model = store.model;
	const index = model.tabs.indexOf(tab);
	const otherGroups = model.groups.filter((group) => group.id !== tab.groupId);
	const entries: Array<StripMenuEntry> = [
		...splitEntries(store, tab),
		{
			id: 'newGroup',
			label: i18n._(ADD_TO_NEW_GROUP_DESCRIPTOR),
			icon: (
				<FolderSimplePlusIcon size={ICON_SIZE_PX} weight="fill" data-flx="tabstrip.strip-popovers.new-group-icon" />
			),
			onSelect: () => {
				const groupId = model.createGroup(tab.id);
				if (groupId !== null) store.openPopover({kind: 'groupEdit', groupId, anchor: null});
			},
		},
	];
	if (otherGroups.length > 0) {
		entries.push({
			id: 'addToGroup',
			label: i18n._(ADD_TO_GROUP_DESCRIPTOR),
			icon: null,
			submenu: otherGroups.map((group) => ({
				id: `group:${group.id}`,
				label: groupName(group),
				icon: <GroupDot color={group.color} data-flx="tabstrip.strip-popovers.add-to-group-dot" />,
				onSelect: () => model.addToGroup(tab.id, group.id),
			})),
		});
	}
	if (tab.groupId !== null) {
		entries.push({
			id: 'removeFromGroup',
			label: i18n._(REMOVE_FROM_GROUP_DESCRIPTOR),
			icon: (
				<FolderSimpleMinusIcon size={ICON_SIZE_PX} weight="fill" data-flx="tabstrip.strip-popovers.remove-group-icon" />
			),
			onSelect: () => model.removeFromGroup(tab.id),
		});
	}
	entries.push(
		'separator',
		{
			id: 'pin',
			label: i18n._(tab.pinned ? UNPIN_TAB_DESCRIPTOR : PIN_TAB_DESCRIPTOR),
			icon: tab.pinned ? (
				<PushPinSlashIcon size={ICON_SIZE_PX} weight="fill" data-flx="tabstrip.strip-popovers.unpin-icon" />
			) : (
				<PushPinIcon size={ICON_SIZE_PX} weight="fill" data-flx="tabstrip.strip-popovers.pin-icon" />
			),
			onSelect: () => model.togglePin(tab.id),
		},
		{
			id: 'close',
			label: i18n._(CLOSE_TAB_DESCRIPTOR),
			icon: <XIcon size={ICON_SIZE_PX} weight="bold" data-flx="tabstrip.strip-popovers.close-icon" />,
			disabled: !model.canClose(tab.id, {evenIfPinned: true}),
			onSelect: () => model.close(tab.id, {evenIfPinned: true}),
		},
		{
			id: 'closeOthers',
			label: i18n._(CLOSE_OTHER_TABS_DESCRIPTOR),
			icon: null,
			disabled: !model.tabs.some((candidate) => candidate.id !== tab.id && !candidate.pinned),
			onSelect: () => model.closeOthers(tab.id),
		},
		{
			id: 'closeRight',
			label: i18n._(CLOSE_TABS_TO_THE_RIGHT_DESCRIPTOR),
			icon: null,
			disabled: !model.tabs.some((candidate, candidateIndex) => candidateIndex > index && !candidate.pinned),
			onSelect: () => model.closeToRight(tab.id),
		},
	);
	return entries;
}

function groupMenu(store: StripStore, group: TabGroup): ReadonlyArray<StripMenuEntry> {
	const model = store.model;
	return [
		{
			id: 'edit',
			label: i18n._(EDIT_GROUP_DESCRIPTOR),
			icon: <PencilSimpleIcon size={ICON_SIZE_PX} weight="fill" data-flx="tabstrip.strip-popovers.edit-icon" />,
			onSelect: () => store.openPopover({kind: 'groupEdit', groupId: group.id, anchor: null}),
		},
		{
			id: 'collapse',
			label: i18n._(group.collapsed ? EXPAND_GROUP_DESCRIPTOR : COLLAPSE_GROUP_DESCRIPTOR),
			icon: group.collapsed ? (
				<CaretDownIcon size={ICON_SIZE_PX} weight="bold" data-flx="tabstrip.strip-popovers.expand-icon" />
			) : (
				<CaretUpIcon size={ICON_SIZE_PX} weight="bold" data-flx="tabstrip.strip-popovers.collapse-icon" />
			),
			onSelect: () => model.toggleGroupCollapsed(group.id),
		},
		'separator',
		{id: 'ungroup', label: i18n._(UNGROUP_DESCRIPTOR), icon: null, onSelect: () => model.ungroup(group.id)},
		{
			id: 'closeGroup',
			label: i18n._(CLOSE_GROUP_DESCRIPTOR),
			icon: <XIcon size={ICON_SIZE_PX} weight="bold" data-flx="tabstrip.strip-popovers.close-group-icon" />,
			disabled: !model.canCloseGroup(group.id),
			onSelect: () => model.closeGroup(group.id),
		},
	];
}

function newTabMenu(store: StripStore, api: DesktopStripAPI, state: DesktopStripState): ReadonlyArray<StripMenuEntry> {
	const atCap = store.model.atCap;
	const accounts: Array<StripMenuEntry> = store.signedInAccounts.map((account) => ({
		id: `account:${account.railId}`,
		label: i18n._(NEW_TAB_IN_ACCOUNT_DESCRIPTOR, {
			account: fillLabel(state.labels.usernameOnHost, {username: account.username, host: account.host}),
		}),
		icon: (
			<AccountIcon
				account={account}
				instanceIcons={state.instanceIcons}
				data-flx="tabstrip.strip-popovers.new-tab-account-icon"
			/>
		),
		disabled: atCap,
		onSelect: () => store.newTabFor(account.accountRef as string),
	}));
	return [
		...accounts,
		'separator',
		{
			id: 'addAccount',
			label: state.labels.addAccount,
			icon: <UserPlusIcon size={ICON_SIZE_PX} weight="fill" data-flx="tabstrip.strip-popovers.add-account-icon" />,
			onSelect: api.addAccount,
		},
	];
}

function readViewport(): StripViewport {
	return {width: window.innerWidth, height: window.innerHeight};
}

function placeBelow(anchor: PopoverAnchor | null, element: HTMLElement | null, rtl: boolean): StripMenuPlacement {
	if (anchor !== null) return {x: anchor.x, y: anchor.y, side: null};
	if (element === null) return {x: 0, y: STRIP_HEIGHT_PX + POPOVER_GAP_PX, side: null};
	const rect = element.getBoundingClientRect();
	return {x: rtl ? rect.right : rect.left, y: rect.bottom + POPOVER_GAP_PX, side: null};
}

function panelPosition(
	placement: StripMenuPlacement,
	width: number,
	viewport: StripViewport,
	rtl: boolean,
	end: boolean,
): React.CSSProperties {
	const opensBackwards = end !== rtl;
	const start = opensBackwards ? placement.x - width : placement.x;
	const left = Math.max(8, Math.min(start, viewport.width - width - 8));
	return {left, top: placement.y};
}

interface PanelProps {
	readonly store: StripStore;
	readonly anchor: PopoverAnchor | null;
	readonly viewport: StripViewport | null;
	readonly rtl: boolean;
	readonly onDone: (restoreFocus: boolean) => void;
}

const GroupEditor = observer(function GroupEditor({
	store,
	group,
	anchor,
	viewport,
	rtl,
	onDone,
}: PanelProps & {readonly group: TabGroup}) {
	const panelRef = useRef<HTMLDivElement>(null);
	const inputRef = useRef<HTMLInputElement>(null);
	const swatchRefs = useRef<Array<HTMLButtonElement | null>>([]);
	const [name, setName] = useState(group.name);
	const [style, setStyle] = useState<React.CSSProperties | null>(null);
	useLayoutEffect(() => {
		const panel = panelRef.current;
		if (panel === null || viewport === null) return;
		const chip = document.querySelector<HTMLElement>(`[data-group-chip-id="${CSS.escape(group.id)}"]`);
		const place = () => setStyle(panelPosition(placeBelow(anchor, chip, rtl), panel.offsetWidth, viewport, rtl, false));
		place();
		if (chip === null) return;
		const observer = new ResizeObserver(place);
		observer.observe(chip);
		return () => observer.disconnect();
	}, [anchor, viewport, rtl, group.id]);
	const shown = style !== null;
	useEffect(() => {
		if (shown) inputRef.current?.select();
	}, [shown]);
	const pick = (color: TabGroupColor) => store.model.editGroup(group.id, {name, color});
	const onSwatchKey = (event: React.KeyboardEvent<HTMLButtonElement>, index: number) => {
		const forward = rtl ? 'ArrowLeft' : 'ArrowRight';
		const backward = rtl ? 'ArrowRight' : 'ArrowLeft';
		let next = index;
		if (event.key === forward || event.key === 'ArrowDown') next = (index + 1) % TAB_GROUP_COLORS.length;
		else if (event.key === backward || event.key === 'ArrowUp')
			next = (index - 1 + TAB_GROUP_COLORS.length) % TAB_GROUP_COLORS.length;
		else return;
		event.preventDefault();
		swatchRefs.current[next]?.focus();
		pick(TAB_GROUP_COLORS[next]);
	};
	return (
		<div
			ref={panelRef}
			role="dialog"
			aria-label={i18n._(EDIT_GROUP_DESCRIPTOR)}
			dir={rtl ? 'rtl' : 'ltr'}
			className={clsx(styles.panel, styles.editor)}
			style={style ?? {visibility: 'hidden'}}
			onKeyDown={(event) => {
				if (event.key !== 'Escape' && !(event.key === 'Enter' && event.target === inputRef.current)) return;
				event.preventDefault();
				onDone(true);
			}}
			data-flx="tabstrip.strip-popovers.group-editor"
		>
			<FocusRingScope containerRef={panelRef} data-flx="tabstrip.strip-popovers.group-editor.focus-ring-scope">
				<label className={styles.fieldLabel} data-flx="tabstrip.strip-popovers.group-editor.name-label">
					{i18n._(GROUP_NAME_DESCRIPTOR)}
					<FocusRing data-flx="tabstrip.strip-popovers.group-editor.name.focus-ring">
						<input
							ref={inputRef}
							className={styles.input}
							value={name}
							maxLength={50}
							autoComplete="off"
							spellCheck={false}
							dir="auto"
							onChange={(event) => {
								setName(event.target.value);
								store.model.editGroup(group.id, {name: event.target.value, color: group.color});
							}}
							data-flx="tabstrip.strip-popovers.group-editor.name"
						/>
					</FocusRing>
				</label>
				<span
					className={styles.fieldLabel}
					id={`group-color-${group.id}`}
					data-flx="tabstrip.strip-popovers.group-editor.color-label"
				>
					{i18n._(COLOR_DESCRIPTOR)}
				</span>
				<div
					role="radiogroup"
					aria-labelledby={`group-color-${group.id}`}
					className={styles.swatches}
					data-flx="tabstrip.strip-popovers.group-editor.swatches"
				>
					{TAB_GROUP_COLORS.map((color, index) => (
						<FocusRing key={color} data-flx="tabstrip.strip-popovers.group-editor.swatch.focus-ring">
							<button
								ref={(node) => {
									swatchRefs.current[index] = node;
								}}
								type="button"
								role="radio"
								aria-checked={group.color === color}
								aria-label={i18n._(TAB_GROUP_COLOR_DESCRIPTORS[color])}
								tabIndex={group.color === color ? 0 : -1}
								className={clsx(styles.swatch, colorStyles.color)}
								onClick={() => pick(color)}
								onKeyDown={(event) => onSwatchKey(event, index)}
								data-group-color={color}
								data-flx="tabstrip.strip-popovers.group-editor.swatch"
							>
								{group.color === color && (
									<CheckIcon
										size={12}
										weight="bold"
										aria-hidden
										data-flx="tabstrip.strip-popovers.group-editor.check"
									/>
								)}
							</button>
						</FocusRing>
					))}
				</div>
			</FocusRingScope>
		</div>
	);
});

const DownloadsPanel = observer(function DownloadsPanel({
	store,
	api,
	anchor,
	viewport,
	rtl,
	onDone,
}: PanelProps & {readonly api: DesktopStripAPI}) {
	const panelRef = useRef<HTMLDivElement>(null);
	const listRef = useRef<HTMLUListElement>(null);
	const [style, setStyle] = useState<React.CSSProperties | null>(null);
	useLayoutEffect(() => {
		const panel = panelRef.current;
		if (panel === null || viewport === null) return;
		setStyle(panelPosition(placeBelow(anchor, null, rtl), panel.offsetWidth, viewport, rtl, true));
	}, [anchor, viewport, rtl]);
	const shown = style !== null;
	useEffect(() => {
		if (shown) panelRef.current?.focus();
	}, [shown]);
	return (
		<div
			ref={panelRef}
			role="dialog"
			tabIndex={-1}
			aria-label={i18n._(DOWNLOADS_TITLE_DESCRIPTOR)}
			dir={rtl ? 'rtl' : 'ltr'}
			className={clsx(styles.panel, styles.downloads)}
			style={style ?? {visibility: 'hidden'}}
			onKeyDown={(event) => {
				if (event.key !== 'Escape') return;
				event.preventDefault();
				onDone(true);
			}}
			data-flx="tabstrip.strip-popovers.downloads"
		>
			<FocusRingScope containerRef={panelRef} data-flx="tabstrip.strip-popovers.downloads.focus-ring-scope">
				<div className={styles.panelHeader} data-flx="tabstrip.strip-popovers.downloads.header">
					<span className={styles.panelTitle} data-flx="tabstrip.strip-popovers.downloads.title">
						{i18n._(DOWNLOADS_TITLE_DESCRIPTOR)}
					</span>
					<FocusRing offset={-2} data-flx="tabstrip.strip-popovers.downloads.clear.focus-ring">
						<button
							type="button"
							className={styles.textButton}
							onClick={() => api.downloadAction('clear', null)}
							data-flx="tabstrip.strip-popovers.downloads.clear"
						>
							{i18n._(CLEAR_LIST_DESCRIPTOR)}
						</button>
					</FocusRing>
				</div>
				<ul ref={listRef} className={styles.downloadList} data-flx="tabstrip.strip-popovers.downloads.list">
					<FocusRingScope containerRef={listRef} data-flx="tabstrip.strip-popovers.downloads.list.focus-ring-scope">
						{store.downloads.map((entry) => {
							const running = entry.state === 'started' || entry.state === 'progressing';
							const canOpen = entry.state === 'completed' && entry.fileExists;
							return (
								<li key={entry.id} className={styles.download} data-flx="tabstrip.strip-popovers.downloads.item">
									<FocusRing offset={4} data-flx="tabstrip.strip-popovers.downloads.open.focus-ring">
										<button
											type="button"
											className={styles.downloadOpen}
											disabled={!canOpen}
											onClick={() => api.downloadAction('open', entry.id)}
											data-flx="tabstrip.strip-popovers.downloads.open"
										>
											<span
												className={styles.downloadName}
												dir="auto"
												data-flx="tabstrip.strip-popovers.downloads.name"
											>
												{entry.fileName}
											</span>
											<span className={styles.downloadMeta} data-flx="tabstrip.strip-popovers.downloads.meta">
												{describeDownload(i18n, entry)}
											</span>
										</button>
									</FocusRing>
									{canOpen && (
										<FocusRing offset={2} data-flx="tabstrip.strip-popovers.downloads.reveal.focus-ring">
											<button
												type="button"
												className={styles.downloadAction}
												aria-label={i18n._(SHOW_IN_FOLDER_DESCRIPTOR)}
												onClick={() => api.downloadAction('reveal', entry.id)}
												data-flx="tabstrip.strip-popovers.downloads.reveal"
											>
												<FolderOpenIcon
													size={16}
													weight="fill"
													data-flx="tabstrip.strip-popovers.downloads.reveal-icon"
												/>
											</button>
										</FocusRing>
									)}
									<FocusRing offset={2} data-flx="tabstrip.strip-popovers.downloads.remove.focus-ring">
										<button
											type="button"
											className={clsx(styles.downloadAction, running && styles.downloadActionDanger)}
											aria-label={i18n._(running ? CANCEL_DOWNLOAD_DESCRIPTOR : REMOVE_DOWNLOAD_DESCRIPTOR)}
											onClick={() => api.downloadAction(running ? 'cancel' : 'dismiss', entry.id)}
											data-flx="tabstrip.strip-popovers.downloads.remove"
										>
											<XIcon size={16} weight="bold" data-flx="tabstrip.strip-popovers.downloads.remove-icon" />
										</button>
									</FocusRing>
								</li>
							);
						})}
					</FocusRingScope>
				</ul>
			</FocusRingScope>
		</div>
	);
});

function SplitDropZones({area}: {readonly area: DesktopTabsSplitArea}) {
	return (
		<div className={styles.splitDropArea} data-flx="tabstrip.strip-popovers.split-drop-area">
			<div
				className={styles.splitDropRoot}
				style={{
					left: `${area.left * 100}%`,
					top: `${area.top * 100}%`,
					width: `${(area.right - area.left) * 100}%`,
					height: `${(area.bottom - area.top) * 100}%`,
				}}
				data-split-drop-root=""
				data-flx="tabstrip.strip-popovers.split-drop-root"
			/>
		</div>
	);
}

function TooltipView({
	tooltip,
	viewport,
	onHeight,
}: {
	readonly tooltip: StripTooltip;
	readonly viewport: StripViewport;
	readonly onHeight: (height: number) => void;
}) {
	const ref = useRef<HTMLDivElement>(null);
	const [left, setLeft] = useState<number | null>(null);
	useLayoutEffect(() => {
		const element = ref.current;
		if (element === null) return;
		const width = element.offsetWidth;
		const centre = tooltip.x + tooltip.width / 2;
		setLeft(Math.max(TOOLTIP_MARGIN_PX, Math.min(centre - width / 2, viewport.width - width - TOOLTIP_MARGIN_PX)));
		onHeight(element.offsetHeight);
	}, [tooltip, viewport.width, onHeight]);
	const visible = left !== null && viewport.height > STRIP_HEIGHT_PX;
	return (
		<div
			ref={ref}
			role="tooltip"
			className={styles.tooltip}
			style={visible ? {left} : {visibility: 'hidden', left: 0}}
			data-flx="tabstrip.strip-popovers.tooltip"
		>
			{tooltip.lines.map((line, index) => (
				<div
					key={`${index.toString()}-${line}`}
					className={index > 0 ? styles.tooltipSecondary : undefined}
					dir="auto"
					data-flx="tabstrip.strip-popovers.tooltip.line"
				>
					{line}
				</div>
			))}
		</div>
	);
}

function menuFor(
	popover: StripPopover,
	store: StripStore,
	api: DesktopStripAPI,
	state: DesktopStripState,
): {readonly entries: ReadonlyArray<StripMenuEntry>; readonly label: string} | null {
	switch (popover.kind) {
		case 'tab': {
			const tab = store.model.tabs.find((candidate) => candidate.id === popover.tabId);
			return tab === undefined ? null : {entries: tabMenu(store, tab), label: store.look(tab).label};
		}
		case 'group': {
			const group = store.model.group(popover.groupId);
			return group === undefined ? null : {entries: groupMenu(store, group), label: groupName(group)};
		}
		case 'newTab':
			return {entries: newTabMenu(store, api, state), label: i18n._(NEW_TAB_ACCOUNTS_DESCRIPTOR)};
		default:
			return null;
	}
}

export const StripOverlayLayer = observer(function StripOverlayLayer({
	store,
	api,
}: {
	readonly store: StripStore;
	readonly api: DesktopStripAPI;
}) {
	const state = store.state as DesktopStripState;
	const popover = store.popover;
	const tooltip = store.tooltip;
	const rtl = state.direction === 'rtl';
	const [viewport, setViewport] = useState(readViewport);
	const [tooltipHeight, setTooltipHeight] = useState(0);
	const grown = viewport.height > STRIP_HEIGHT_PX;
	let wanted = 0;
	if (popover !== null || store.splitDrag) wanted = Math.max(window.screen.height, window.innerHeight);
	else if (tooltip !== null && tooltipHeight > 0) wanted = POPOVER_GAP_PX + tooltipHeight + TOOLTIP_SHADOW_PX;
	useEffect(() => {
		const onResize = () => setViewport(readViewport());
		window.addEventListener('resize', onResize);
		return () => window.removeEventListener('resize', onResize);
	}, []);
	useEffect(() => {
		if (tooltip === null) setTooltipHeight(0);
	}, [tooltip]);
	useEffect(() => {
		api.setOverlayHeight(wanted);
	}, [api, wanted]);
	useEffect(() => {
		if (wanted === 0 || !grown) return;
		let frame = window.requestAnimationFrame(() => {
			frame = window.requestAnimationFrame(() => api.confirmOverlayHeight(wanted));
		});
		return () => window.cancelAnimationFrame(frame);
	}, [api, wanted, grown]);
	const finish = (restoreFocus: boolean) => {
		const current = store.popover;
		store.closePopover();
		const opener = current?.anchor?.opener ?? null;
		if (current?.anchor?.keyboard === true && opener?.isConnected === true) opener.focus();
		else if (restoreFocus) api.returnFocus();
	};
	useEffect(() => {
		if (popover === null) return;
		const onPointerDown = (event: PointerEvent) => {
			const target = event.target;
			if (target instanceof Element && target.closest('[role="menu"], [role="dialog"]') !== null) return;
			const opener = popover.anchor?.opener;
			if (target instanceof Node && opener?.dataset.popoverToggle !== undefined && opener.contains(target)) return;
			const belowStrip = event.clientY > STRIP_HEIGHT_PX;
			store.closePopover();
			if (belowStrip) {
				event.preventDefault();
				api.returnFocus();
			}
		};
		const onContextMenu = (event: MouseEvent) => {
			if (event.clientY > STRIP_HEIGHT_PX) event.preventDefault();
		};
		const onBlur = () => store.closePopover();
		document.addEventListener('pointerdown', onPointerDown, true);
		document.addEventListener('contextmenu', onContextMenu, true);
		window.addEventListener('blur', onBlur);
		return () => {
			document.removeEventListener('pointerdown', onPointerDown, true);
			document.removeEventListener('contextmenu', onContextMenu, true);
			window.removeEventListener('blur', onBlur);
		};
	}, [api, store, popover]);
	const shownViewport = grown ? viewport : null;
	const splitArea = store.shownSplitArea;
	if (store.splitDrag && splitArea !== null) {
		return <SplitDropZones area={splitArea} data-flx="tabstrip.strip-popovers.split-drop-zones" />;
	}
	if (popover === null) {
		if (tooltip === null) return null;
		return (
			<TooltipView
				tooltip={tooltip}
				viewport={viewport}
				onHeight={setTooltipHeight}
				data-flx="tabstrip.strip-popovers.tooltip-view"
			/>
		);
	}
	if (popover.kind === 'groupEdit') {
		const group = store.model.group(popover.groupId);
		if (group === undefined) return null;
		return (
			<GroupEditor
				key={group.id}
				store={store}
				group={group}
				anchor={popover.anchor}
				viewport={shownViewport}
				rtl={rtl}
				onDone={finish}
				data-flx="tabstrip.strip-popovers.group-editor-view"
			/>
		);
	}
	if (popover.kind === 'downloads') {
		return (
			<DownloadsPanel
				store={store}
				api={api}
				anchor={popover.anchor}
				viewport={shownViewport}
				rtl={rtl}
				onDone={finish}
				data-flx="tabstrip.strip-popovers.downloads-view"
			/>
		);
	}
	const menu = menuFor(popover, store, api, state);
	if (menu === null) return null;
	const select = (item: StripMenuItem) => {
		item.onSelect?.();
		if (store.popover === popover) finish(true);
	};
	return (
		<StripMenu
			entries={menu.entries}
			label={menu.label}
			placement={{x: popover.anchor.x, y: popover.anchor.y, side: null}}
			rtl={rtl}
			viewport={shownViewport}
			focusFirst={popover.anchor.keyboard}
			onSelect={select}
			onDismiss={() => finish(true)}
			data-flx="tabstrip.strip-popovers.menu"
		/>
	);
});

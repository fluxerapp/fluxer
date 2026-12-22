// SPDX-License-Identifier: AGPL-3.0-or-later

import {isolateBidi} from '@app/features/i18n/utils/BidiIsolate';
import {FluxerIconMark} from '@app/features/ui/components/icons/FluxerIconMark';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import FocusRingManager from '@app/features/ui/focus_ring/FocusRingManager';
import FocusRingScope from '@app/features/ui/focus_ring/FocusRingScope';
import {installFocusRingKeyboardMode} from '@app/features/ui/focus_ring/KeyboardModeInput';
import styles from '@app/rail/RailApp.module.css';
import {splitGraphemes} from '@fluxer/constants/src/GraphemeUtils';
import type {DesktopRailAPI, DesktopRailEntry, DesktopRailState} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {PlusIcon, SignInIcon, SpeakerHighIcon, WarningCircleIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';
import {useEffect, useLayoutEffect, useRef, useState} from 'react';

const MAX_BADGE_COUNT = 9;
const ADD_HINT_ID = 'add';
const HINT_GAP_PX = 8;
const SECONDS_PER_MINUTE = 60;
const MINUTES_PER_HOUR = 60;

interface ScrollEdges {
	readonly above: boolean;
	readonly below: boolean;
}

const NO_SCROLL_EDGES: ScrollEdges = {above: false, below: false};

function readScrollEdges(list: HTMLElement): ScrollEdges {
	const above = list.scrollTop > 0;
	const below = list.scrollTop + list.clientHeight < list.scrollHeight - 1;
	return above || below ? {above, below} : NO_SCROLL_EDGES;
}

function fill(template: string, values: Readonly<Record<string, string>>): string {
	return template.replace(/\{(\w+)\}/gu, (match, name: string) => values[name] ?? match);
}

function formatDuration(ms: number): string {
	const totalMinutes = Math.max(0, Math.floor(ms / 60000));
	const hours = Math.floor(totalMinutes / MINUTES_PER_HOUR);
	const minutes = totalMinutes % MINUTES_PER_HOUR;
	const seconds = Math.max(0, Math.floor(ms / 1000)) % SECONDS_PER_MINUTE;
	const pad = (value: number) => value.toString().padStart(2, '0');
	return hours > 0 ? `${hours}:${pad(minutes)}:${pad(seconds)}` : `${minutes}:${pad(seconds)}`;
}

function groupEntries(entries: ReadonlyArray<DesktopRailEntry>): Array<Array<DesktopRailEntry>> {
	const groups: Array<Array<DesktopRailEntry>> = [];
	for (const entry of entries) {
		const last = groups.at(-1);
		if (last !== undefined && last[0]?.groupKey === entry.groupKey) last.push(entry);
		else groups.push([entry]);
	}
	return groups;
}

const SHORT_SECOND_LEVEL_LABEL_LENGTH = 3;

const IP_HOST_PATTERN = /^(\[.*\]|\d{1,3}(\.\d{1,3}){3})(:\d+)?$/u;

function instanceShortName(host: string): string {
	if (IP_HOST_PATTERN.test(host)) return host;
	const labels = host
		.replace(/:\d+$/u, '')
		.split('.')
		.filter((label) => label.length > 0);
	if (labels.length < 2) return host;
	const secondLevel = labels[labels.length - 2] ?? host;
	if (labels.length >= 3 && secondLevel.length <= SHORT_SECOND_LEVEL_LABEL_LENGTH) {
		return labels[labels.length - 3] ?? secondLevel;
	}
	return secondLevel;
}

function instanceGroupLabels(entries: ReadonlyArray<DesktopRailEntry>): ReadonlyMap<string, string> {
	const hosts = [...new Set(entries.filter((entry) => entry.selfHosted).map((entry) => entry.host))];
	const counts = new Map<string, number>();
	for (const host of hosts) {
		const name = instanceShortName(host);
		counts.set(name, (counts.get(name) ?? 0) + 1);
	}
	return new Map(
		hosts.map((host) => {
			const name = instanceShortName(host);
			return [host, (counts.get(name) ?? 0) > 1 ? host : name];
		}),
	);
}

function accessibleNameFor(entry: DesktopRailEntry, state: DesktopRailState): string {
	if (entry.state === 'pending') return state.labels.signIn;
	const parts = [
		fill(state.labels.accessibleName, {displayName: isolateBidi(entry.displayName), host: isolateBidi(entry.host)}),
	];
	if (entry.mentions > 0) parts.push(fill(state.labels.mentions, {count: entry.mentions.toString()}));
	else if (entry.unread) parts.push(state.labels.unread);
	if (entry.voiceSince !== null) parts.push(state.labels.inCall);
	if (entry.state === 'crashed') parts.push(state.labels.crashed);
	else if (entry.state === 'unloaded') parts.push(state.labels.notLoaded);
	return parts.join(', ');
}

function tooltipFor(entry: DesktopRailEntry, state: DesktopRailState, now: number): string {
	if (entry.state === 'pending') return state.labels.signIn;
	const lines = [
		entry.displayName,
		fill(state.labels.usernameOnHost, {username: isolateBidi(entry.username), host: isolateBidi(entry.host)}),
	];
	if (entry.voiceSince !== null) {
		lines.push(fill(state.labels.inCallFor, {duration: formatDuration(now - entry.voiceSince)}));
	} else if (entry.state === 'unloaded') {
		lines.push(state.labels.notLoaded);
	} else if (entry.state === 'crashed') {
		lines.push(state.labels.crashed);
	}
	return lines.join('\n');
}

interface RailEntryProps {
	readonly entry: DesktopRailEntry;
	readonly state: DesktopRailState;
	readonly api: DesktopRailAPI;
	readonly tabIndex: number;
	readonly onKeyDown: (event: React.KeyboardEvent) => void;
	readonly onHint: (hint: RailHint | null) => void;
	readonly keyboardFocus: () => boolean;
	readonly instanceIcon: boolean;
	readonly sharedInstance: boolean;
}

interface RailHint {
	readonly id: string;
	readonly top: number;
}

function hintFrom(id: string, target: HTMLElement): RailHint {
	const rect = target.getBoundingClientRect();
	return {id, top: rect.top + rect.height / 2};
}

function hintLines(hint: RailHint, state: DesktopRailState, now: number): ReadonlyArray<string> | null {
	if (hint.id === ADD_HINT_ID) return [state.labels.addAccount];
	const entry = state.entries.find((candidate) => candidate.railId === hint.id);
	return entry === undefined ? null : tooltipFor(entry, state, now).split('\n');
}

function initialOf(text: string): string {
	return (splitGraphemes(text.trim())[0] ?? '').toUpperCase();
}

function RailAvatarContent({entry}: {readonly entry: DesktopRailEntry}) {
	if (entry.state === 'pending') {
		return <SignInIcon size={18} weight="fill" data-flx="rail.rail-app.rail-entry.sign-in-icon" />;
	}
	if (entry.avatarDataUrl === null) {
		return <span data-flx="rail.rail-app.rail-entry.span">{initialOf(entry.displayName || entry.username)}</span>;
	}
	return (
		<img
			className={styles.avatarImage}
			src={entry.avatarDataUrl}
			alt=""
			draggable={false}
			data-flx="rail.rail-app.rail-entry.avatar-image"
		/>
	);
}

function RailInstanceContent({entry}: {readonly entry: DesktopRailEntry}) {
	if (entry.instanceIconDataUrl != null) {
		return (
			<img
				className={styles.avatarImage}
				src={entry.instanceIconDataUrl}
				alt=""
				draggable={false}
				data-flx="rail.rail-app.rail-entry.instance-image"
			/>
		);
	}
	if (!entry.selfHosted) {
		return (
			<FluxerIconMark className={styles.avatarImage} aria-hidden data-flx="rail.rail-app.rail-entry.fluxer-mark" />
		);
	}
	return <span data-flx="rail.rail-app.rail-entry.instance-initial">{initialOf(instanceShortName(entry.host))}</span>;
}

function RailEntry({
	entry,
	state,
	api,
	tabIndex,
	onKeyDown,
	onHint,
	keyboardFocus,
	instanceIcon,
	sharedInstance,
}: RailEntryProps) {
	const avatarRef = useRef<HTMLSpanElement>(null);
	const pending = entry.state === 'pending';
	return (
		<FocusRing ringTarget={avatarRef} offset={-2} data-flx="rail.rail-app.rail-entry.focus-ring">
			<button
				type="button"
				role="tab"
				tabIndex={tabIndex}
				aria-selected={entry.selected}
				aria-label={accessibleNameFor(entry, state)}
				data-rail-id={entry.railId}
				className={clsx(
					styles.entry,
					(entry.state === 'unloaded' || entry.state === 'crashed' || pending) && styles.unloaded,
				)}
				onClick={() => api.focus(entry.railId)}
				onKeyDown={onKeyDown}
				onMouseEnter={(event) => onHint(hintFrom(entry.railId, event.currentTarget))}
				onFocus={(event) => {
					if (keyboardFocus()) onHint(hintFrom(entry.railId, event.currentTarget));
				}}
				onMouseLeave={() => onHint(null)}
				onBlur={() => onHint(null)}
				onContextMenu={(event) => {
					event.preventDefault();
					api.menu(entry.railId, null);
				}}
				data-flx="rail.rail-app.rail-entry.entry.focus.button"
			>
				{entry.selected && <span className={styles.selectedBar} data-flx="rail.rail-app.rail-entry.selected-bar" />}
				{!entry.selected && entry.unread && entry.mentions === 0 && (
					<span className={styles.unreadDot} data-flx="rail.rail-app.rail-entry.unread-dot" />
				)}
				{entry.state === 'crashed' && (
					<span className={styles.crashed} aria-hidden data-flx="rail.rail-app.rail-entry.crashed">
						<WarningCircleIcon size={12} weight="fill" data-flx="rail.rail-app.rail-entry.warning-circle-icon" />
					</span>
				)}
				<span ref={avatarRef} className={styles.avatar} aria-hidden data-flx="rail.rail-app.rail-entry.avatar">
					{instanceIcon ? (
						<RailInstanceContent entry={entry} data-flx="rail.rail-app.rail-entry.instance-content" />
					) : (
						<RailAvatarContent entry={entry} data-flx="rail.rail-app.rail-entry.avatar-content" />
					)}
					{instanceIcon && sharedInstance && (
						<span className={styles.accountBadge} data-flx="rail.rail-app.rail-entry.account-badge">
							<RailAvatarContent entry={entry} data-flx="rail.rail-app.rail-entry.account-badge-content" />
						</span>
					)}
					{entry.voiceSince !== null && (
						<span className={styles.voice} data-flx="rail.rail-app.rail-entry.voice">
							<SpeakerHighIcon size={10} weight="fill" data-flx="rail.rail-app.rail-entry.speaker-high-icon" />
						</span>
					)}
					{entry.mentions > 0 && (
						<span className={styles.badge} dir="ltr" data-flx="rail.rail-app.rail-entry.badge">
							{entry.mentions > MAX_BADGE_COUNT ? `${MAX_BADGE_COUNT}+` : entry.mentions}
						</span>
					)}
				</span>
			</button>
		</FocusRing>
	);
}

type FocusMove = {readonly step: 1 | -1} | {readonly edge: 'first' | 'last'};

function moveFocus(container: HTMLElement | null, move: FocusMove): void {
	if (container === null) return;
	const items = Array.from(container.querySelectorAll<HTMLElement>('[data-rail-id], [data-rail-add]'));
	if (items.length === 0) return;
	if ('edge' in move) {
		items[move.edge === 'first' ? 0 : items.length - 1]?.focus();
		return;
	}
	const index = items.indexOf(document.activeElement as HTMLElement);
	items[(index + move.step + items.length) % items.length]?.focus();
}

function returnToAccount(state: DesktopRailState, api: DesktopRailAPI): void {
	const selected = state.entries.find((entry) => entry.selected) ?? state.entries[0];
	if (selected !== undefined) api.focus(selected.railId);
}

function handleRailKey(
	event: React.KeyboardEvent,
	container: HTMLElement | null,
	state: DesktopRailState,
	api: DesktopRailAPI,
): void {
	const railId = (event.currentTarget as HTMLElement).dataset.railId;
	if (event.key === 'ArrowDown') moveFocus(container, {step: 1});
	else if (event.key === 'ArrowUp') moveFocus(container, {step: -1});
	else if (event.key === 'Home') moveFocus(container, {edge: 'first'});
	else if (event.key === 'End') moveFocus(container, {edge: 'last'});
	else if (event.key === 'Escape' || event.key === 'Tab') returnToAccount(state, api);
	else if ((event.key === 'F10' && event.shiftKey) || event.key === 'ContextMenu') {
		if (railId !== undefined) {
			const rect = (event.currentTarget as HTMLElement).getBoundingClientRect();
			api.menu(railId, rect.top + rect.height / 2);
		}
	} else return;
	event.preventDefault();
}

export function RailApp({api}: {readonly api: DesktopRailAPI}) {
	const [state, setState] = useState<DesktopRailState | null>(null);
	const [now, setNow] = useState(() => Date.now());
	const [hint, setHint] = useState<RailHint | null>(null);
	const containerRef = useRef<HTMLDivElement>(null);
	const hintRef = useRef<HTMLDivElement>(null);
	const listRef = useRef<HTMLDivElement>(null);
	const [scrollEdges, setScrollEdges] = useState<ScrollEdges>(NO_SCROLL_EDGES);
	const keyboardNavigatingRef = useRef(false);
	useEffect(() => installFocusRingKeyboardMode(window), []);
	useEffect(() => {
		const onKeyDown = () => {
			keyboardNavigatingRef.current = true;
		};
		const onPointerOrBlur = () => {
			keyboardNavigatingRef.current = false;
		};
		const onPointerMove = (event: PointerEvent) => {
			const railEdge = containerRef.current?.getBoundingClientRect().right ?? 0;
			if (event.clientX > railEdge) setHint(null);
		};
		document.addEventListener('keydown', onKeyDown, true);
		document.addEventListener('pointerdown', onPointerOrBlur, true);
		document.addEventListener('pointermove', onPointerMove, true);
		document.addEventListener('pointerdown', onPointerMove, true);
		window.addEventListener('blur', onPointerOrBlur);
		return () => {
			document.removeEventListener('keydown', onKeyDown, true);
			document.removeEventListener('pointerdown', onPointerOrBlur, true);
			document.removeEventListener('pointermove', onPointerMove, true);
			document.removeEventListener('pointerdown', onPointerMove, true);
			window.removeEventListener('blur', onPointerOrBlur);
		};
	}, []);
	const keyboardFocus = () => keyboardNavigatingRef.current;
	const shownHintLines = hint === null || state === null ? null : hintLines(hint, state, now);
	const shownHintText = shownHintLines?.join('\n') ?? null;
	useLayoutEffect(() => {
		const width = shownHintText === null ? 0 : Math.ceil(hintRef.current?.getBoundingClientRect().width ?? 0);
		api.setOverlayWidth(width === 0 ? 0 : width + HINT_GAP_PX * 2);
	}, [api, hint?.top, shownHintText]);
	useEffect(() => api.onState(setState), [api]);
	useLayoutEffect(() => {
		const list = listRef.current;
		if (list === null) return;
		const update = () => setScrollEdges(readScrollEdges(list));
		update();
		const observer = new ResizeObserver(update);
		observer.observe(list);
		for (const child of Array.from(list.children)) observer.observe(child);
		return () => observer.disconnect();
	}, [state]);
	useEffect(
		() =>
			api.onKeyboardFocus(() => {
				keyboardNavigatingRef.current = true;
				FocusRingManager.setRingsEnabled(true);
				const target = containerRef.current?.querySelector<HTMLElement>('[data-rail-id][tabindex="0"]');
				if (target == null) return;
				if (document.activeElement === target) target.blur();
				target.focus();
			}),
		[api],
	);
	useEffect(() => {
		const timer = window.setInterval(() => setNow(Date.now()), 1000);
		return () => window.clearInterval(timer);
	}, []);
	useEffect(() => {
		if (state === null) return;
		document.documentElement.dataset.theme = state.theme;
	}, [state]);
	if (state === null) return null;
	const onKeyDown = (event: React.KeyboardEvent) => handleRailKey(event, containerRef.current, state, api);
	const selectedId = state.entries.find((entry) => entry.selected)?.railId ?? state.entries[0]?.railId;
	const groupLabels = instanceGroupLabels(state.entries);
	const hasPending = state.entries.some((entry) => entry.state === 'pending');
	const instanceIcons = state.instanceIcons === true;
	return (
		<div ref={containerRef} className={styles.rail} data-flx="rail.rail-app.rail">
			<FocusRingScope containerRef={containerRef} data-flx="rail.rail-app.focus-ring-scope">
				<div className={styles.drag} data-flx="rail.rail-app.drag" />
				<div
					role="tablist"
					aria-orientation="vertical"
					aria-label={state.labels.accounts}
					ref={listRef}
					className={clsx(styles.list, scrollEdges.above && styles.moreAbove, scrollEdges.below && styles.moreBelow)}
					onScroll={(event) => {
						setHint(null);
						setScrollEdges(readScrollEdges(event.currentTarget));
					}}
					data-flx="rail.rail-app.list"
				>
					{groupEntries(state.entries).map((group) => {
						const first = group[0];
						const groupLabel = first?.selfHosted === true ? (groupLabels.get(first.host) ?? null) : null;
						return (
							<div key={first?.groupKey ?? 'empty'} className={styles.group} data-flx="rail.rail-app.group">
								{groupLabel !== null && (
									<span className={styles.groupLabel} aria-hidden data-flx="rail.rail-app.group-label">
										{groupLabel}
									</span>
								)}
								{group.map((entry) => (
									<RailEntry
										key={entry.railId}
										entry={entry}
										state={state}
										api={api}
										tabIndex={entry.railId === selectedId ? 0 : -1}
										onKeyDown={onKeyDown}
										onHint={setHint}
										keyboardFocus={keyboardFocus}
										instanceIcon={instanceIcons && entry.state !== 'pending'}
										sharedInstance={group.length > 1}
										data-flx="rail.rail-app.rail-entry.key-down"
									/>
								))}
							</div>
						);
					})}
				</div>
				{!hasPending && (
					<FocusRing offset={-2} data-flx="rail.rail-app.focus-ring">
						<button
							type="button"
							data-rail-add=""
							tabIndex={-1}
							className={styles.add}
							aria-label={state.labels.addAccount}
							onClick={() => api.add()}
							onKeyDown={onKeyDown}
							onMouseEnter={(event) => setHint(hintFrom(ADD_HINT_ID, event.currentTarget))}
							onFocus={(event) => {
								if (keyboardFocus()) setHint(hintFrom(ADD_HINT_ID, event.currentTarget));
							}}
							onMouseLeave={() => setHint(null)}
							onBlur={() => setHint(null)}
							data-flx="rail.rail-app.add.button"
						>
							<PlusIcon size={18} weight="bold" data-flx="rail.rail-app.plus-icon" />
						</button>
					</FocusRing>
				)}
			</FocusRingScope>
			{hint !== null && shownHintLines !== null && (
				<div
					ref={hintRef}
					className={styles.hint}
					dir="ltr"
					style={{top: hint.top}}
					role="presentation"
					data-flx="rail.rail-app.hint"
				>
					<div className={styles.hintBody} dir={state.direction} data-flx="rail.rail-app.hint-body">
						{shownHintLines.map((line, index) => (
							<span
								key={`${hint.id}-${index.toString()}`}
								className={index === 0 ? styles.hintTitle : styles.hintLine}
								dir="auto"
								data-flx="rail.rail-app.hint-title"
							>
								{line}
							</span>
						))}
					</div>
				</div>
			)}
		</div>
	);
}

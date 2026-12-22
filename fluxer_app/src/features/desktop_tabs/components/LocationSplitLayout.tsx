// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/desktop_tabs/components/LocationSplitLayout.module.css';
import {channelTitle, SplitConversationPane} from '@app/features/desktop_tabs/components/SplitConversationPane';
import {type SplitPane, SplitPaneContext} from '@app/features/desktop_tabs/components/SplitPaneContext';
import {DROP_TO_SPLIT_DESCRIPTOR} from '@app/features/desktop_tabs/components/TabStripMessages';
import type {SplitSide} from '@app/features/desktop_tabs/model/TabStripModel';
import {focusLocationSplitSide, resizeLocationSplit} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import LocationTabs, {splitConversationChannel} from '@app/features/desktop_tabs/state/LocationTabs';
import {isolateBidi} from '@app/features/i18n/utils/BidiIsolate';
import LocationSplit from '@app/features/navigation/state/LocationSplit';
import SelectedChannel from '@app/features/navigation/state/SelectedChannel';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {useAppRemScale} from '@app/features/ui/hooks/useAppRemScale';
import {SidePanelResizeHandle} from '@app/features/ui/resizable_pane/SidePanelResizeHandle';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import SidebarWidth, {SIDEBAR_WIDTH_DEFAULT} from '@app/features/ui/state/SidebarWidth';
import VoiceCallFullscreen from '@app/features/voice/state/VoiceCallFullscreen';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {SquareSplitHorizontalIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useLayoutEffect, useMemo, useRef, useState} from 'react';

const PANE_MIN_PX = 360;
const AREA_PRECISION = 10000;

const MAIN_VIEW_DESCRIPTOR = msg({
	message: 'Main view',
	comment: 'Desktop tabs. Accessible name of the left-hand pane of split view, which shows the current page.',
});
const SPLIT_PANE_DESCRIPTOR = msg({
	message: '{name}, in split view',
	comment:
		'Desktop tabs. Accessible name of the right-hand pane of split view. {name} is the name of the conversation shown in it.',
});
const RESIZE_SPLIT_VIEW_DESCRIPTOR = msg({
	message: 'Resize split view',
	comment: 'Desktop tabs. Accessible name of the divider between the two panes of split view. The arrow keys move it.',
});

interface SplitBounds {
	readonly available: number;
	readonly paneMin: number;
}

function rightWidthPx(ratio: number, {available, paneMin}: SplitBounds): number {
	return Math.min(available - paneMin, Math.max(paneMin, ratio * available));
}

function fraction(value: number, size: number): number {
	return size > 0 ? Math.round(Math.min(1, Math.max(0, value / size)) * AREA_PRECISION) / AREA_PRECISION : 0;
}

function measureArea(container: HTMLElement): void {
	const rect = container.getBoundingClientRect();
	const left = fraction(rect.left, window.innerWidth);
	const top = fraction(rect.top, window.innerHeight);
	const right = fraction(rect.right, window.innerWidth);
	const bottom = fraction(rect.bottom, window.innerHeight);
	const current = LocationSplit.area;
	if (current?.left === left && current.top === top && current.right === right && current.bottom === bottom) return;
	LocationSplit.setArea(left < right && top < bottom ? {left, top, right, bottom} : null);
}

function moveFocus(pane: HTMLElement | null, otherPane: HTMLElement | null, channelId: string | null): void {
	window.requestAnimationFrame(() => {
		if (pane === null || pane.contains(document.activeElement)) return;
		if (channelId !== null) ComponentBus.dispatch('FOCUS_TEXTAREA', {channelId});
		const active = document.activeElement;
		if (active instanceof HTMLElement && otherPane?.contains(active)) active.blur();
	});
}

export const LocationSplitLayout = observer(function LocationSplitLayout({children}: {children: React.ReactNode}) {
	const {i18n} = useLingui();
	const containerRef = useRef<HTMLDivElement>(null);
	const leftRef = useRef<HTMLDivElement>(null);
	const rightRef = useRef<HTMLDivElement>(null);
	const previousFocus = useRef<SplitSide | null>(null);
	const [containerWidth, setContainerWidth] = useState(0);
	const split = LocationTabs.shownSplit;
	const rightTab = split === null ? undefined : LocationTabs.tabs.find((tab) => tab.id === split.rightId);
	const channel = rightTab === undefined ? null : splitConversationChannel(rightTab.route);
	const showing = split !== null && channel !== null && !MobileLayout.enabled && !VoiceCallFullscreen.isActive;
	const scale = useAppRemScale();
	const bounds: SplitBounds = {
		available: containerWidth - (SidebarWidth.width ?? SIDEBAR_WIDTH_DEFAULT) * scale,
		paneMin: PANE_MIN_PX * scale,
	};
	const narrow = bounds.available < bounds.paneMin * 2;
	const focus = LocationTabs.splitFocus;
	const dropSide = LocationTabs.splitDropSide;
	const rightVisible = showing && (!narrow || focus === 'right');
	const leftHidden = showing && narrow && focus === 'right';
	const visibleChannelId = rightVisible ? channel.id : null;
	const rightFocused = showing && focus === 'right';
	const mainCovered = dropSide === 'left' || (narrow && dropSide !== null);
	const leftPane = useMemo<SplitPane>(
		() => ({focused: !rightFocused, visible: !leftHidden}),
		[rightFocused, leftHidden],
	);
	const rightPane = useMemo<SplitPane>(
		() => ({focused: rightFocused, visible: rightVisible}),
		[rightFocused, rightVisible],
	);
	useLayoutEffect(() => {
		const container = containerRef.current;
		if (container === null) return;
		const measure = () => {
			setContainerWidth(container.getBoundingClientRect().width);
			measureArea(container);
		};
		measure();
		const observer = new ResizeObserver(measure);
		observer.observe(container);
		window.addEventListener('resize', measure);
		return () => {
			observer.disconnect();
			window.removeEventListener('resize', measure);
			LocationSplit.setArea(null);
		};
	}, []);
	useEffect(() => {
		LocationSplit.setPanes({visibleChannelId, mainHidden: leftHidden, mainCovered, rightFocused});
		return () =>
			LocationSplit.setPanes({visibleChannelId: null, mainHidden: false, mainCovered: false, rightFocused: false});
	}, [visibleChannelId, leftHidden, mainCovered, rightFocused]);
	useEffect(() => {
		if (!showing || narrow) return;
		const followDrag = (event: DragEvent) => {
			const right = rightRef.current?.getBoundingClientRect();
			if (right === undefined) return;
			const overRight = event.clientX >= right.left && event.clientX <= right.right;
			focusLocationSplitSide(overRight ? 'right' : 'left');
		};
		window.addEventListener('dragover', followDrag, {capture: true});
		return () => window.removeEventListener('dragover', followDrag, {capture: true});
	}, [showing, narrow]);
	useEffect(() => {
		if (!showing) {
			previousFocus.current = null;
			return;
		}
		const before = previousFocus.current;
		previousFocus.current = focus;
		if (before === focus || (before === null && focus === 'left')) return;
		if (focus === 'left') moveFocus(leftRef.current, rightRef.current, SelectedChannel.currentChannelId);
		else moveFocus(rightRef.current, leftRef.current, visibleChannelId);
	}, [showing, focus, visibleChannelId]);
	const focusSide = (side: SplitSide) => () => {
		if (showing) focusLocationSplitSide(side);
	};
	const resize = (designWidth: number) => {
		if (narrow) return;
		resizeLocationSplit(rightWidthPx((designWidth * scale) / bounds.available, bounds) / bounds.available);
	};
	return (
		<div
			ref={containerRef}
			className={clsx(styles.split, narrow && styles.narrow)}
			style={showing ? ({'--split-ratio': split.ratio} as React.CSSProperties) : undefined}
			data-split-drop-root=""
			data-flx="desktop-tabs.location-split-layout"
		>
			<div
				ref={leftRef}
				className={clsx(
					styles.left,
					leftHidden && styles.paneHidden,
					showing && !narrow && focus === 'left' && styles.focused,
				)}
				{...(showing ? {role: 'region', 'aria-label': i18n._(MAIN_VIEW_DESCRIPTOR)} : {})}
				onFocusCapture={focusSide('left')}
				onPointerDownCapture={focusSide('left')}
				data-flx="desktop-tabs.location-split-layout.left"
			>
				<SplitPaneContext.Provider value={leftPane}>{children}</SplitPaneContext.Provider>
			</div>
			{showing && rightTab !== undefined && (
				<div
					ref={rightRef}
					className={clsx(
						styles.right,
						narrow && focus === 'left' && styles.paneHidden,
						!narrow && focus === 'right' && styles.focused,
					)}
					role="region"
					aria-label={i18n._(SPLIT_PANE_DESCRIPTOR, {name: isolateBidi(channelTitle(channel))})}
					onFocusCapture={focusSide('right')}
					onPointerDownCapture={focusSide('right')}
					data-flx="desktop-tabs.location-split-layout.right"
				>
					{!narrow && (
						<SidePanelResizeHandle
							width={rightWidthPx(split.ratio, bounds) / scale}
							onResize={resize}
							keyboard={{
								label: i18n._(RESIZE_SPLIT_VIEW_DESCRIPTOR),
								valueNow: Math.round((rightWidthPx(split.ratio, bounds) / bounds.available) * 100),
							}}
							data-flx="desktop-tabs.location-split-layout.divider"
						/>
					)}
					<SplitPaneContext.Provider value={rightPane}>
						<SplitConversationPane
							key={`${rightTab.id}:${channel.id}`}
							tabId={rightTab.id}
							channel={channel}
							data-flx="desktop-tabs.location-split-layout.pane"
						/>
					</SplitPaneContext.Provider>
				</div>
			)}
			{dropSide !== null && (
				<div
					className={clsx(styles.dropPreview, dropSide === 'left' ? styles.dropPreviewLeft : styles.dropPreviewRight)}
					aria-hidden
					data-flx="desktop-tabs.location-split-layout.drop-preview"
				>
					<SquareSplitHorizontalIcon
						size={remFromPx(28)}
						weight="fill"
						data-flx="desktop-tabs.location-split-layout.drop-icon"
					/>
					<span data-flx="desktop-tabs.location-split-layout.drop-label">{i18n._(DROP_TO_SPLIT_DESCRIPTOR)}</span>
				</div>
			)}
		</div>
	);
});

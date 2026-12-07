// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import Channels from '@app/features/channel/state/Channels';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import SelectedChannel from '@app/features/navigation/state/SelectedChannel';
import {Platform} from '@app/features/platform/types/Platform';
import {FAVORITES_GUILD_ID, ME} from '@fluxer/constants/src/AppConstants';
import type React from 'react';
import {createContext, useContext, useEffect, useLayoutEffect, useRef, useState} from 'react';
import {createPortal} from 'react-dom';

const CLAIM_DISTANCE_PX = 10;
const AXIS_LOCK_RATIO = 0.84;
const FLING_VELOCITY_PX_PER_MS = 0.6;
const COMMIT_PROGRESS = 0.5;
const BROWSER_EDGE_PX = 20;
const VELOCITY_WINDOW_MS = 100;
const SCROLL_IDLE_MS = 120;
const SPRING_RESPONSE_MS = 280;
const SPRING_REST_DISTANCE = 0.005;
const SPRING_STEPS = 40;
const FALLBACK_EASING = 'cubic-bezier(0.32, 0.72, 0, 1)';

export interface MobilePaneRoute {
	scope: string;
	chat: boolean;
}

export function parseMobilePaneRoute(pathname: string): MobilePaneRoute | null {
	const [, root, scope, child] = pathname.split('/');
	if (root !== 'channels' || !scope) return null;
	const guildScope = !scope.startsWith('@');
	if (!guildScope && scope !== ME && scope !== FAVORITES_GUILD_ID) return null;
	return {scope, chat: Boolean(child) && !(guildScope && child === 'members')};
}

export const MobileChatHostContext = createContext<HTMLElement | null>(null);

export function MobileChatPane({children}: {children: React.ReactNode}) {
	const host = useContext(MobileChatHostContext);
	return host ? createPortal(children, host) : null;
}

interface VelocityPoint {
	x: number;
	time: number;
}

interface SwipeIn {
	phase: 'pending' | 'dragging' | 'settling';
	touchId: number;
	scope: string;
	channelId: string;
	sign: 1 | -1;
	width: number;
	startX: number;
	startY: number;
	originX: number;
	offset: number;
	points: Array<VelocityPoint>;
	animation: Animation | null;
}

function directionSign(element: HTMLElement): 1 | -1 {
	return getComputedStyle(element).direction === 'rtl' ? -1 : 1;
}

function chatRestLeft(pager: HTMLElement): number {
	return directionSign(pager) * pager.clientWidth;
}

function isEditable(target: EventTarget | null): boolean {
	return target instanceof HTMLElement && (target.isContentEditable || target.matches('input, textarea, select'));
}

function scrollsHorizontally(target: EventTarget | null, boundary: HTMLElement): boolean {
	for (let node = target instanceof Element ? target : null; node && node !== boundary; node = node.parentElement) {
		if (node.scrollWidth > node.clientWidth + 1) {
			const overflowX = getComputedStyle(node).overflowX;
			if (overflowX === 'auto' || overflowX === 'scroll') return true;
		}
	}
	return false;
}

function hasSelectionWithin(element: HTMLElement): boolean {
	const selection = document.getSelection();
	return selection !== null && !selection.isCollapsed && element.contains(selection.anchorNode);
}

function findTouch(touches: TouchList, id: number): Touch | null {
	for (const touch of touches) {
		if (touch.identifier === id) return touch;
	}
	return null;
}

function lastChannelId(scope: string): string | null {
	const channelId = SelectedChannel.getNavigableSelectedChannelId(scope);
	return channelId !== null && Channels.getChannel(channelId) ? channelId : null;
}

function velocityTowardChat(swipe: SwipeIn): number {
	const last = swipe.points[swipe.points.length - 1];
	const first = swipe.points.find((point) => last.time - point.time <= VELOCITY_WINDOW_MS) ?? last;
	const elapsed = last.time - first.time;
	return elapsed > 0 ? (-swipe.sign * (last.x - first.x)) / elapsed : 0;
}

function springTiming(initialVelocity: number): {duration: number; easing: string} {
	if (!CSS.supports('animation-timing-function', 'linear(0, 1)')) {
		return {duration: SPRING_RESPONSE_MS, easing: FALLBACK_EASING};
	}
	const omega = (2 * Math.PI) / SPRING_RESPONSE_MS;
	const velocity = Math.min(Math.max(initialVelocity, 0), omega);
	const remaining = (time: number) => (1 + (omega - velocity) * time) * Math.exp(-omega * time);
	let duration = 0;
	while (remaining(duration) > SPRING_REST_DISTANCE) duration += 4;
	const stops: Array<string> = [];
	for (let step = 0; step <= SPRING_STEPS; step++) {
		stops.push((1 - remaining((duration * step) / SPRING_STEPS)).toFixed(4));
	}
	stops[SPRING_STEPS] = '1';
	return {duration, easing: `linear(${stops.join(', ')})`};
}

export function useMobileChatPager(layoutRef: React.RefObject<HTMLElement | null>, route: MobilePaneRoute | null) {
	const [pager, setPager] = useState<HTMLDivElement | null>(null);
	const [chatHost, setChatHost] = useState<HTMLDivElement | null>(null);
	const [swipeInActive, setSwipeInActive] = useState(false);
	const slotRef = useRef<HTMLDivElement | null>(null);
	const routeRef = useRef(route);
	const swipeRef = useRef<SwipeIn | null>(null);
	const abortSwipeInRef = useRef<() => void>(() => {});
	const syncLockRef = useRef<() => void>(() => {});
	const touchingRef = useRef(false);
	const returningRef = useRef(false);
	const scope = route?.scope ?? null;
	const chat = route?.chat ?? false;

	useLayoutEffect(() => {
		routeRef.current = route;
	});

	useLayoutEffect(() => {
		returningRef.current = false;
		if (!pager || scope === null) return;
		const swipe = swipeRef.current;
		if (swipe?.phase === 'settling' && chat && swipe.scope === scope) return;
		if (swipe) abortSwipeInRef.current();
		syncLockRef.current();
		pager.scrollLeft = chat ? chatRestLeft(pager) : 0;
	}, [pager, scope, chat]);

	useEffect(() => {
		const slot = slotRef.current;
		if (!pager || !slot) return;
		let idleTimer: ReturnType<typeof setTimeout> | null = null;
		const settle = () => {
			if (idleTimer !== null) clearTimeout(idleTimer);
			idleTimer = null;
			const current = routeRef.current;
			if (touchingRef.current || swipeRef.current || returningRef.current || !current?.chat) return;
			if (Math.abs(pager.scrollLeft) > 1) return;
			returningRef.current = true;
			NavigationCommands.selectChannel(current.scope);
		};
		const scheduleSettle = () => {
			if (idleTimer !== null) clearTimeout(idleTimer);
			idleTimer = setTimeout(settle, SCROLL_IDLE_MS);
		};
		const syncLock = () => {
			const active = document.activeElement;
			if ((isEditable(active) && slot.contains(active)) || hasSelectionWithin(slot)) {
				pager.dataset.locked = 'true';
			} else {
				delete pager.dataset.locked;
			}
		};
		const syncLockAfterBlur = () => {
			setTimeout(syncLock, 0);
		};
		const handleTouchStart = () => {
			touchingRef.current = true;
			returningRef.current = false;
			syncLock();
		};
		const handleTouchEnd = (event: TouchEvent) => {
			if (event.touches.length > 0) return;
			touchingRef.current = false;
			scheduleSettle();
		};
		const restAtRoute = () => {
			if (touchingRef.current || swipeRef.current) return;
			pager.scrollLeft = routeRef.current?.chat ? chatRestLeft(pager) : 0;
		};
		const resizeObserver = new ResizeObserver(restAtRoute);
		resizeObserver.observe(pager);
		const directionObserver = new MutationObserver(restAtRoute);
		directionObserver.observe(document.documentElement, {attributes: true, attributeFilter: ['dir']});
		pager.addEventListener('scroll', scheduleSettle, {passive: true});
		pager.addEventListener('scrollend', settle);
		pager.addEventListener('touchstart', handleTouchStart, {passive: true});
		pager.addEventListener('touchend', handleTouchEnd);
		pager.addEventListener('touchcancel', handleTouchEnd);
		slot.addEventListener('focusin', syncLock);
		slot.addEventListener('focusout', syncLockAfterBlur);
		document.addEventListener('selectionchange', syncLock);
		syncLockRef.current = syncLock;
		return () => {
			syncLockRef.current = () => {};
			slot.removeEventListener('focusin', syncLock);
			slot.removeEventListener('focusout', syncLockAfterBlur);
			document.removeEventListener('selectionchange', syncLock);
			if (idleTimer !== null) clearTimeout(idleTimer);
			resizeObserver.disconnect();
			directionObserver.disconnect();
			pager.removeEventListener('scroll', scheduleSettle);
			pager.removeEventListener('scrollend', settle);
			pager.removeEventListener('touchstart', handleTouchStart);
			pager.removeEventListener('touchend', handleTouchEnd);
			pager.removeEventListener('touchcancel', handleTouchEnd);
			touchingRef.current = false;
			delete pager.dataset.locked;
		};
	}, [pager]);

	useEffect(() => {
		const layout = layoutRef.current;
		const slot = slotRef.current;
		if (!pager || !layout || !slot) return;
		const end = () => {
			const swipe = swipeRef.current;
			swipeRef.current = null;
			swipe?.animation?.cancel();
			window.removeEventListener('touchmove', handleTouchMove);
			window.removeEventListener('touchend', handleTouchEnd);
			window.removeEventListener('touchcancel', handleTouchCancel);
			slot.style.transform = '';
			setSwipeInActive(false);
		};
		const openChat = (swipe: SwipeIn) => {
			NavigationCommands.selectChannel(swipe.scope, swipe.channelId);
		};
		const finish = () => {
			end();
			pager.scrollLeft = routeRef.current?.chat ? chatRestLeft(pager) : 0;
		};
		const release = (cancelled: boolean, instant = false) => {
			const swipe = swipeRef.current;
			if (swipe?.phase !== 'dragging') {
				if (swipe?.phase === 'pending') end();
				return;
			}
			const velocity = cancelled ? 0 : velocityTowardChat(swipe);
			const commit =
				Math.abs(velocity) >= FLING_VELOCITY_PX_PER_MS ? velocity > 0 : swipe.offset >= swipe.width * COMMIT_PROGRESS;
			const target = commit ? swipe.width : 0;
			const distance = target - swipe.offset;
			if (instant || Accessibility.useReducedMotion || Math.abs(distance) < 1) {
				end();
				if (commit) openChat(swipe);
				return;
			}
			const from = `translate3d(${-swipe.sign * swipe.offset}px, 0, 0)`;
			const to = `translate3d(${-swipe.sign * target}px, 0, 0)`;
			const {duration, easing} = springTiming(velocity / distance);
			const animation = slot.animate([{transform: from}, {transform: to}], {duration, easing});
			slot.style.transform = to;
			swipe.phase = 'settling';
			swipe.animation = animation;
			animation.onfinish = () => {
				if (swipeRef.current === swipe) finish();
			};
			if (commit) {
				requestAnimationFrame(() => {
					setTimeout(() => {
						if (swipeRef.current === swipe) openChat(swipe);
					}, 0);
				});
			}
		};
		const handleTouchMove = (event: TouchEvent) => {
			const swipe = swipeRef.current;
			const touch = swipe ? findTouch(event.touches, swipe.touchId) : null;
			if (!swipe || !touch) return;
			if (swipe.phase === 'pending') {
				const dx = touch.clientX - swipe.startX;
				const dy = touch.clientY - swipe.startY;
				if (Math.hypot(dx, dy) < CLAIM_DISTANCE_PX) return;
				if (-swipe.sign * dx <= 0 || Math.abs(dy) > Math.abs(dx) * AXIS_LOCK_RATIO) {
					end();
					return;
				}
				swipe.phase = 'dragging';
				swipe.originX = touch.clientX;
				swipe.points = [{x: touch.clientX, time: event.timeStamp}];
				setSwipeInActive(true);
				return;
			}
			if (swipe.phase !== 'dragging') return;
			swipe.offset = Math.min(Math.max(-swipe.sign * (touch.clientX - swipe.originX), 0), swipe.width);
			swipe.points.push({x: touch.clientX, time: event.timeStamp});
			if (swipe.points.length > 12) swipe.points.shift();
			slot.style.transform = `translate3d(${-swipe.sign * swipe.offset}px, 0, 0)`;
		};
		const handleTouchEnd = (event: TouchEvent) => {
			const swipe = swipeRef.current;
			if (swipe && findTouch(event.changedTouches, swipe.touchId)) release(false);
		};
		const handleTouchCancel = () => release(true);
		const handleTouchStart = (event: TouchEvent) => {
			const swipe = swipeRef.current;
			if (swipe) {
				if (event.touches.length > 1) release(true);
				return;
			}
			const current = routeRef.current;
			const touch = event.touches[0];
			if (!current || current.chat || event.touches.length !== 1 || !touch) return;
			const sign = directionSign(pager);
			const trailingGap = sign === 1 ? window.innerWidth - touch.clientX : touch.clientX;
			if (!Platform.isPWA && trailingGap < BROWSER_EDGE_PX) return;
			if (isEditable(event.target) || scrollsHorizontally(event.target, layout) || hasSelectionWithin(layout)) return;
			const channelId = lastChannelId(current.scope);
			if (!channelId) return;
			swipeRef.current = {
				phase: 'pending',
				touchId: touch.identifier,
				scope: current.scope,
				channelId,
				sign,
				width: pager.clientWidth,
				startX: touch.clientX,
				startY: touch.clientY,
				originX: touch.clientX,
				offset: 0,
				points: [],
				animation: null,
			};
			window.addEventListener('touchmove', handleTouchMove, {passive: true});
			window.addEventListener('touchend', handleTouchEnd);
			window.addEventListener('touchcancel', handleTouchCancel);
		};
		const stopNow = () => {
			const swipe = swipeRef.current;
			if (swipe?.phase === 'settling') {
				swipe.animation?.finish();
			} else {
				release(true, true);
			}
		};
		const handleVisibilityChange = () => {
			if (document.hidden) stopNow();
		};
		abortSwipeInRef.current = end;
		layout.addEventListener('touchstart', handleTouchStart, {passive: true});
		document.addEventListener('visibilitychange', handleVisibilityChange);
		window.addEventListener('pagehide', stopNow);
		return () => {
			abortSwipeInRef.current = () => {};
			layout.removeEventListener('touchstart', handleTouchStart);
			document.removeEventListener('visibilitychange', handleVisibilityChange);
			window.removeEventListener('pagehide', stopNow);
			end();
		};
	}, [pager, layoutRef]);

	return {pagerRef: setPager, slotRef, hostRef: setChatHost, chatHost, swipeInActive};
}

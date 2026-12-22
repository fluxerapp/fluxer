// SPDX-License-Identifier: AGPL-3.0-or-later

import {AppStorageKey} from '@app/features/platform/state/AppStorageKeys';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {type DragBounds, getBoundsForSize, type Point} from '@app/features/ui/floating_pane';
import {appZoomPx} from '@app/features/ui/utils/AppZoomUtils';

export type IncomingCallMode = 'free' | 'snap' | 'banner';

type IncomingCallAnchor = 'top-left' | 'top-center' | 'top-right' | 'bottom-left' | 'bottom-center' | 'bottom-right';

const ANCHORS: ReadonlyArray<IncomingCallAnchor> = [
	'top-left',
	'top-center',
	'top-right',
	'bottom-left',
	'bottom-center',
	'bottom-right',
];

const DEFAULT_ANCHOR: IncomingCallAnchor = 'top-center';
const FREE_MODE_MIN_WIDTH = 1280;
const FREE_MODE_MIN_HEIGHT = 720;
const EDGE_PADDING = 16;
const FLING_LOOKAHEAD_SECONDS = 0.2;

interface Size {
	width: number;
	height: number;
}

export function resolveIncomingCallMode(viewport: Size, mobileLayout: boolean): IncomingCallMode {
	if (mobileLayout) return 'banner';
	if (viewport.width >= appZoomPx(FREE_MODE_MIN_WIDTH) && viewport.height >= appZoomPx(FREE_MODE_MIN_HEIGHT)) {
		return 'free';
	}
	return 'snap';
}

function getTopInset(): number {
	const root = document.documentElement;
	if (!root.classList.contains('platform-native') || root.classList.contains('platform-macos')) return 0;
	const parsed = Number.parseFloat(getComputedStyle(root).getPropertyValue('--native-titlebar-height'));
	return Number.isFinite(parsed) ? parsed : 0;
}

export function getIncomingCallBounds(viewport: Size, size: Size): DragBounds {
	return getBoundsForSize(viewport, size, appZoomPx(EDGE_PADDING), getTopInset());
}

export function getCentredPoint(bounds: DragBounds): Point {
	return {x: Math.round((bounds.minX + bounds.maxX) / 2), y: Math.round((bounds.minY + bounds.maxY) / 2)};
}

export function getAnchorPoint(anchor: IncomingCallAnchor, bounds: DragBounds): Point {
	const centreX = Math.round((bounds.minX + bounds.maxX) / 2);
	const [vertical, horizontal] = anchor.split('-') as ['top' | 'bottom', 'left' | 'center' | 'right'];
	let x = centreX;
	if (horizontal === 'left') x = bounds.minX;
	if (horizontal === 'right') x = bounds.maxX;
	return {x, y: vertical === 'top' ? bounds.minY : bounds.maxY};
}

export function pickAnchorForRelease(point: Point, velocity: Point, bounds: DragBounds): IncomingCallAnchor {
	const projected = {
		x: point.x + velocity.x * FLING_LOOKAHEAD_SECONDS,
		y: point.y + velocity.y * FLING_LOOKAHEAD_SECONDS,
	};
	let best = DEFAULT_ANCHOR;
	let bestDistance = Number.POSITIVE_INFINITY;
	for (const anchor of ANCHORS) {
		const target = getAnchorPoint(anchor, bounds);
		const distance = Math.hypot(target.x - projected.x, target.y - projected.y);
		if (distance < bestDistance) {
			best = anchor;
			bestDistance = distance;
		}
	}
	return best;
}

function isAnchor(value: string | null): value is IncomingCallAnchor {
	return value != null && ANCHORS.includes(value as IncomingCallAnchor);
}

export function readStoredAnchor(): IncomingCallAnchor {
	const stored = AppStorage.getItem(AppStorageKey.UI_INCOMING_CALL_ANCHOR);
	return isAnchor(stored) ? stored : DEFAULT_ANCHOR;
}

export function storeAnchor(anchor: IncomingCallAnchor): void {
	AppStorage.setItem(AppStorageKey.UI_INCOMING_CALL_ANCHOR, anchor);
}

export function readStoredPosition(): Point | null {
	const stored = AppStorage.getJSON<Point>(AppStorageKey.UI_INCOMING_CALL_POSITION);
	if (!stored || !Number.isFinite(stored.x) || !Number.isFinite(stored.y)) return null;
	return {x: stored.x, y: stored.y};
}

export function storePosition(point: Point): void {
	AppStorage.setJSON(AppStorageKey.UI_INCOMING_CALL_POSITION, {x: Math.round(point.x), y: Math.round(point.y)});
}

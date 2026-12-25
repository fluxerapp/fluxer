// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';
import stageStyles from '@app/features/voice/components/stage/VoiceStage.module.css';
import styles from '@app/features/voice/components/VoiceGridLayout.module.css';
import {
	getVoiceGridRowStyle,
	resolveVoiceGridPackedLayoutMetrics,
	type VoiceGridRowStyle,
} from '@app/features/voice/components/VoiceGridLayoutMetrics';
import {FADE_MS} from '@app/features/voice/presentation/VoicePresentationTimings';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState} from 'react';

export interface VoiceStageGridCell {
	key: string;
	leaving: boolean;
	reserved: boolean;
	render: () => React.ReactNode;
}

export interface VoiceGridCapacityInfo {
	visibleTileCount: number;
	totalTileCount: number;
	overflow: boolean;
	viewportWidth: number;
	viewportHeight: number;
}

interface VoiceStageGridProps {
	cells: ReadonlyArray<VoiceStageGridCell>;
	edgeToEdge?: boolean;
	compact?: boolean;
	onCapacityChange?: (info: VoiceGridCapacityInfo) => void;
}

type GridStyle = React.CSSProperties &
	VoiceGridRowStyle & {
		'--voice-grid-columns'?: string;
		'--voice-grid-rows'?: string;
	};

interface VoiceGridViewportSize {
	width: number;
	height: number;
}

function roundViewportSize(value: number): number {
	if (!Number.isFinite(value)) return 0;
	return Math.max(0, Math.round(value));
}

function readElementSize(element: HTMLElement): VoiceGridViewportSize {
	return {
		width: roundViewportSize(element.clientWidth),
		height: roundViewportSize(element.clientHeight),
	};
}

function readResizeObserverSize(entry: ResizeObserverEntry): VoiceGridViewportSize {
	return {
		width: roundViewportSize(entry.contentRect.width),
		height: roundViewportSize(entry.contentRect.height),
	};
}

function useGridViewportSize(viewportRef: React.RefObject<HTMLDivElement | null>): VoiceGridViewportSize | null {
	const [viewportSize, setViewportSize] = useState<VoiceGridViewportSize | null>(null);
	useLayoutEffect(() => {
		const viewportNode = viewportRef.current;
		if (!viewportNode) return;
		const ownerWindow = viewportNode.ownerDocument.defaultView ?? window;
		const commitSize = (nextSize: VoiceGridViewportSize) => {
			setViewportSize((previousSize) => {
				if (previousSize?.width === nextSize.width && previousSize.height === nextSize.height) return previousSize;
				return nextSize;
			});
		};
		commitSize(readElementSize(viewportNode));
		if (typeof ownerWindow.ResizeObserver === 'undefined') {
			const handleResize = () => commitSize(readElementSize(viewportNode));
			ownerWindow.addEventListener('resize', handleResize);
			return () => ownerWindow.removeEventListener('resize', handleResize);
		}
		const resizeObserver = new ownerWindow.ResizeObserver((entries) => {
			const entry = entries[0];
			if (!entry) return;
			commitSize(readResizeObserverSize(entry));
		});
		resizeObserver.observe(viewportNode);
		return () => resizeObserver.disconnect();
	}, [viewportRef]);
	return viewportSize;
}

interface VoiceGridCellOffset {
	left: number;
	top: number;
}

function readLayoutOffset(element: HTMLElement): VoiceGridCellOffset {
	let left = element.offsetLeft;
	let top = element.offsetTop;
	let parent = element.offsetParent as HTMLElement | null;
	while (parent !== null) {
		left += parent.offsetLeft + parent.clientLeft;
		top += parent.offsetTop + parent.clientTop;
		parent = parent.offsetParent as HTMLElement | null;
	}
	return {left, top};
}

function readCellOffsets(
	grid: HTMLDivElement,
	nodes: ReadonlyMap<string, HTMLDivElement>,
): Map<string, VoiceGridCellOffset> {
	const gridOffset = readLayoutOffset(grid);
	const offsets = new Map<string, VoiceGridCellOffset>();
	for (const [key, node] of nodes) {
		const offset = readLayoutOffset(node);
		offsets.set(key, {left: offset.left - gridOffset.left, top: offset.top - gridOffset.top});
	}
	return offsets;
}

function readRunningTranslation(
	grid: HTMLDivElement,
	node: HTMLDivElement,
	layoutOffset: VoiceGridCellOffset,
): VoiceGridCellOffset {
	const gridRect = grid.getBoundingClientRect();
	const rect = node.getBoundingClientRect();
	return {
		left: rect.left - gridRect.left - layoutOffset.left,
		top: rect.top - gridRect.top - layoutOffset.top,
	};
}

function useCellReflow(layoutKey: string, viewportSize: VoiceGridViewportSize | null) {
	const gridRef = useRef<HTMLDivElement | null>(null);
	const nodesRef = useRef(new Map<string, HTMLDivElement>());
	const offsetsRef = useRef(new Map<string, VoiceGridCellOffset>());
	const animationsRef = useRef(new Map<string, Animation>());
	const cellRefsRef = useRef(new Map<string, (node: HTMLDivElement | null) => void>());
	const viewportRef = useRef<VoiceGridViewportSize | null>(null);
	const resizeObserverRef = useRef<ResizeObserver | null>(null);
	const reducedMotion = Accessibility.useReducedMotion;
	useLayoutEffect(() => {
		const grid = gridRef.current;
		if (!grid) return;
		const previousViewport = viewportRef.current;
		const viewportChanged =
			previousViewport?.width !== viewportSize?.width || previousViewport?.height !== viewportSize?.height;
		const previousOffsets = offsetsRef.current;
		const nextOffsets = readCellOffsets(grid, nodesRef.current);
		offsetsRef.current = nextOffsets;
		viewportRef.current = viewportSize;
		if (reducedMotion || viewportChanged) return;
		const translations = new Map<string, VoiceGridCellOffset>();
		for (const [key, animation] of animationsRef.current) {
			const node = nodesRef.current.get(key);
			const offset = nextOffsets.get(key);
			if (node === undefined || offset === undefined || animation.playState !== 'running') continue;
			translations.set(key, readRunningTranslation(grid, node, offset));
		}
		for (const [key, offset] of nextOffsets) {
			const previous = previousOffsets.get(key);
			const node = nodesRef.current.get(key);
			if (previous === undefined || node === undefined) continue;
			let dx = previous.left - offset.left;
			let dy = previous.top - offset.top;
			if (Math.abs(dx) < 0.5 && Math.abs(dy) < 0.5) continue;
			if (typeof node.animate !== 'function') continue;
			const translation = translations.get(key);
			if (translation !== undefined) {
				dx += translation.left;
				dy += translation.top;
				animationsRef.current.get(key)?.cancel();
			}
			const animation = node.animate([{transform: `translate(${dx}px, ${dy}px)`}, {transform: 'none'}], {
				duration: FADE_MS,
				easing: 'ease-out',
			});
			animationsRef.current.set(key, animation);
		}
	}, [layoutKey, reducedMotion, viewportSize]);
	useEffect(() => {
		const grid = gridRef.current;
		if (!grid) return;
		const ownerWindow = grid.ownerDocument.defaultView ?? window;
		if (typeof ownerWindow.ResizeObserver === 'undefined') return;
		const resizeObserver = new ownerWindow.ResizeObserver(() => {
			offsetsRef.current = readCellOffsets(grid, nodesRef.current);
		});
		resizeObserver.observe(grid);
		for (const node of nodesRef.current.values()) resizeObserver.observe(node);
		resizeObserverRef.current = resizeObserver;
		return () => {
			resizeObserverRef.current = null;
			resizeObserver.disconnect();
		};
	}, []);
	const cellRef = useCallback((key: string) => {
		const existing = cellRefsRef.current.get(key);
		if (existing !== undefined) return existing;
		const register = (node: HTMLDivElement | null) => {
			const previous = nodesRef.current.get(key);
			if (previous !== undefined && previous !== node) resizeObserverRef.current?.unobserve(previous);
			if (node !== null) {
				nodesRef.current.set(key, node);
				resizeObserverRef.current?.observe(node);
				return;
			}
			nodesRef.current.delete(key);
			animationsRef.current.delete(key);
			cellRefsRef.current.delete(key);
		};
		cellRefsRef.current.set(key, register);
		return register;
	}, []);
	return {gridRef, cellRef};
}

export const VoiceStageGrid = observer(function VoiceStageGrid({
	cells,
	edgeToEdge = false,
	compact = false,
	onCapacityChange,
}: VoiceStageGridProps) {
	const viewportRef = useRef<HTMLDivElement | null>(null);
	const viewportSize = useGridViewportSize(viewportRef);
	const mountedRef = useRef(false);
	const enteredRef = useRef(new Set<string>());
	const seenRef = useRef(new Set<string>());
	const reservedRef = useRef(new Set<string>());
	const revealedRef = useRef(new Set<string>());
	for (const cell of cells) {
		if (mountedRef.current && !seenRef.current.has(cell.key)) enteredRef.current.add(cell.key);
		if (cell.reserved) {
			reservedRef.current.add(cell.key);
			revealedRef.current.delete(cell.key);
		} else if (reservedRef.current.has(cell.key)) {
			reservedRef.current.delete(cell.key);
			revealedRef.current.add(cell.key);
		}
	}
	useLayoutEffect(() => {
		mountedRef.current = true;
		const present = new Set<string>();
		for (const cell of cells) {
			present.add(cell.key);
			seenRef.current.add(cell.key);
		}
		for (const key of seenRef.current) {
			if (present.has(key)) continue;
			seenRef.current.delete(key);
			enteredRef.current.delete(key);
			reservedRef.current.delete(key);
			revealedRef.current.delete(key);
		}
	}, [cells]);
	const zoomLevel = Accessibility.zoomLevel;
	const packedMetrics = useMemo(() => {
		if (!viewportSize) return cells.length;
		if (viewportSize.width === 0 || viewportSize.height === 0) return cells.length;
		return resolveVoiceGridPackedLayoutMetrics({
			tileCount: cells.length,
			containerWidth: viewportSize.width,
			containerHeight: viewportSize.height,
			compact,
			edgeToEdge,
			remScale: getAppRemScale(viewportRef.current?.ownerDocument),
		});
	}, [compact, edgeToEdge, cells.length, viewportSize, zoomLevel]);
	const visibleTileCount = typeof packedMetrics === 'number' ? packedMetrics : packedMetrics.visibleTileCount;
	const visibleCells = useMemo(() => cells.slice(0, visibleTileCount), [cells, visibleTileCount]);
	const hiddenTileCount = Math.max(0, cells.length - visibleCells.length);
	useEffect(() => {
		if (!onCapacityChange) return;
		onCapacityChange({
			visibleTileCount,
			totalTileCount: cells.length,
			overflow: hiddenTileCount > 0,
			viewportWidth: viewportSize?.width ?? 0,
			viewportHeight: viewportSize?.height ?? 0,
		});
	}, [hiddenTileCount, onCapacityChange, cells.length, visibleTileCount, viewportSize]);
	const layoutKey = useMemo(() => {
		const gridSize =
			typeof packedMetrics === 'number' ? `${packedMetrics}` : `${packedMetrics.columns}x${packedMetrics.rows}`;
		const keys = visibleCells.map(
			(cell) => `${cell.key}${cell.leaving ? '/leaving' : ''}${cell.reserved ? '/reserved' : ''}`,
		);
		return `${gridSize}|${compact}|${edgeToEdge}|${keys.join('|')}`;
	}, [compact, edgeToEdge, packedMetrics, visibleCells]);
	const {gridRef, cellRef} = useCellReflow(layoutKey, viewportSize);
	const gridStyle = useMemo<GridStyle>(() => {
		const rowStyle = getVoiceGridRowStyle(visibleCells.length);
		if (typeof packedMetrics === 'number') return rowStyle;
		return {
			...rowStyle,
			'--voice-grid-columns': `${packedMetrics.columns}`,
			'--voice-grid-rows': `${packedMetrics.rows}`,
		};
	}, [packedMetrics, visibleCells.length]);
	return (
		<div
			ref={viewportRef}
			className={clsx(styles.gridViewport, compact && styles.gridViewportCompact)}
			data-edge-to-edge={edgeToEdge ? 'true' : undefined}
			data-flx="voice.voice-grid-layout.grid-viewport"
		>
			<div
				ref={gridRef}
				className={styles.grid}
				data-tile-count={visibleCells.length}
				data-total-tile-count={cells.length}
				data-hidden-tile-count={hiddenTileCount > 0 ? hiddenTileCount : undefined}
				style={gridStyle}
				data-flx="voice.voice-grid-layout.grid"
			>
				{visibleCells.map((cell) => (
					<div
						key={cell.key}
						ref={cellRef(cell.key)}
						className={clsx(
							styles.gridItem,
							stageStyles.cell,
							enteredRef.current.has(cell.key) && stageStyles.cellEntering,
							cell.leaving && stageStyles.cellLeaving,
						)}
						data-voice-stage-key={cell.key}
						data-voice-stage-leaving={cell.leaving ? 'true' : undefined}
						data-flx="voice.voice-grid-layout.grid-item"
					>
						{cell.reserved ? (
							<div
								className={stageStyles.reservedCell}
								aria-hidden="true"
								data-voice-stage-reserved
								data-flx="voice.voice-grid-layout.grid-item.reserved"
							/>
						) : (
							<div
								className={clsx(
									stageStyles.cellFill,
									revealedRef.current.has(cell.key) && stageStyles.cellFillRevealing,
								)}
								data-voice-stage-revealing={revealedRef.current.has(cell.key) ? 'true' : undefined}
								data-flx="voice.voice-grid-layout.grid-item.fill"
							>
								{cell.render()}
							</div>
						)}
					</div>
				))}
			</div>
		</div>
	);
});

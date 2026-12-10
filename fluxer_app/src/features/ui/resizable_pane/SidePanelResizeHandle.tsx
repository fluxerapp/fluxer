// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/ui/resizable_pane/SidePanelResizeHandle.module.css';
import type React from 'react';
import {useCallback} from 'react';

interface SidePanelResizeHandleProps {
	width: number;
	onResize: (width: number) => void;
	'data-flx': string;
}

export function SidePanelResizeHandle({width, onResize, 'data-flx': dataFlx}: SidePanelResizeHandleProps) {
	const handlePointerDown = useCallback(
		(event: React.PointerEvent<HTMLDivElement>) => {
			event.preventDefault();
			const startX = event.clientX;
			const panel = event.currentTarget.parentElement;
			const ownerDocument = event.currentTarget.ownerDocument;
			const ownerWindow = ownerDocument.defaultView ?? window;
			const rootFontSize =
				Number.parseFloat(ownerWindow.getComputedStyle(ownerDocument.documentElement).fontSize) || 16;
			const renderedWidth = panel ? (panel.getBoundingClientRect().width * 16) / rootFontSize : width;
			const startWidth = Math.min(width, renderedWidth);
			const handleMove = (moveEvent: PointerEvent) => {
				onResize(startWidth + (startX - moveEvent.clientX));
			};
			const handleUp = () => {
				ownerWindow.removeEventListener('pointermove', handleMove);
				ownerWindow.removeEventListener('pointerup', handleUp);
				ownerWindow.removeEventListener('pointercancel', handleUp);
			};
			ownerWindow.addEventListener('pointermove', handleMove);
			ownerWindow.addEventListener('pointerup', handleUp);
			ownerWindow.addEventListener('pointercancel', handleUp);
		},
		[width, onResize],
	);
	return (
		<div
			className={styles.handle}
			role="separator"
			aria-orientation="vertical"
			onPointerDown={handlePointerDown}
			data-flx={dataFlx}
		/>
	);
}

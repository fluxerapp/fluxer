// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/ui/resizable_pane/SidePanelResizeHandle.module.css';
import type React from 'react';
import {useCallback} from 'react';

const KEYBOARD_STEP = 16;

interface SidePanelResizeKeyboard {
	readonly label: string;
	readonly valueNow: number;
}

interface SidePanelResizeHandleProps {
	width: number;
	onResize: (width: number) => void;
	keyboard?: SidePanelResizeKeyboard;
	'data-flx': string;
}

export function SidePanelResizeHandle({width, onResize, keyboard, 'data-flx': dataFlx}: SidePanelResizeHandleProps) {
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
	const handleKeyDown = (event: React.KeyboardEvent<HTMLDivElement>) => {
		const rtl = getComputedStyle(event.currentTarget).direction === 'rtl';
		const grow = rtl ? 'ArrowRight' : 'ArrowLeft';
		const shrink = rtl ? 'ArrowLeft' : 'ArrowRight';
		if (event.key !== grow && event.key !== shrink) return;
		event.preventDefault();
		onResize(width + (event.key === grow ? KEYBOARD_STEP : -KEYBOARD_STEP));
	};
	return (
		<div
			className={styles.handle}
			role="separator"
			aria-orientation="vertical"
			tabIndex={keyboard === undefined ? undefined : 0}
			aria-label={keyboard?.label}
			aria-valuenow={keyboard?.valueNow}
			aria-valuemin={keyboard === undefined ? undefined : 0}
			aria-valuemax={keyboard === undefined ? undefined : 100}
			onPointerDown={handlePointerDown}
			onKeyDown={keyboard === undefined ? undefined : handleKeyDown}
			data-flx={dataFlx}
		/>
	);
}

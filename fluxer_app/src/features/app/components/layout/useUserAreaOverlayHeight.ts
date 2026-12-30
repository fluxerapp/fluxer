// SPDX-License-Identifier: AGPL-3.0-or-later

import {getResizeObserverEntryBlockSize} from '@app/features/app/components/layout/UserArea';
import {currentUserAreaOverlayHeight, recordUserAreaOverlayHeight} from '@app/features/boot_state/BootViewport';
import {type RefObject, useEffect} from 'react';

const OVERLAY_HEIGHT_VARIABLE = '--layout-user-area-overlay-height';

export function useUserAreaOverlayHeight(
	layoutRef: RefObject<HTMLElement | null>,
	userAreaWrapperRef: RefObject<HTMLElement | null>,
	enabled: boolean,
): void {
	useEffect(() => {
		const layoutElement = layoutRef.current;
		if (!layoutElement) return;
		const clearOverlayHeight = () => {
			recordUserAreaOverlayHeight(null);
			layoutElement.style.removeProperty(OVERLAY_HEIGHT_VARIABLE);
		};
		if (!enabled) {
			clearOverlayHeight();
			return;
		}
		const userAreaWrapperElement = userAreaWrapperRef.current;
		if (!userAreaWrapperElement || typeof ResizeObserver === 'undefined') {
			clearOverlayHeight();
			return;
		}
		const applyOverlayHeight = (height: number) => {
			const roundedHeight = Math.ceil(height);
			if (roundedHeight > 0) {
				if (currentUserAreaOverlayHeight() === roundedHeight) return;
				recordUserAreaOverlayHeight(roundedHeight);
				layoutElement.style.setProperty(OVERLAY_HEIGHT_VARIABLE, `${roundedHeight}px`);
			} else {
				clearOverlayHeight();
			}
		};
		applyOverlayHeight(userAreaWrapperElement.getBoundingClientRect().height);
		const observer = new ResizeObserver((entries) => {
			const entry = entries[0];
			if (!entry) return;
			applyOverlayHeight(getResizeObserverEntryBlockSize(entry));
		});
		observer.observe(userAreaWrapperElement);
		return () => {
			observer.disconnect();
			clearOverlayHeight();
		};
	}, [layoutRef, userAreaWrapperRef, enabled]);
}

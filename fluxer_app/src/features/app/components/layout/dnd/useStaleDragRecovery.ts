// SPDX-License-Identifier: AGPL-3.0-or-later

import {useEffect} from 'react';
import {useDragDropManager} from 'react-dnd';

export function useStaleDragRecovery(active: boolean): void {
	const dragDropManager = useDragDropManager();
	useEffect(() => {
		if (!active) return;
		const recover = () => {
			if (dragDropManager.getMonitor().isDragging()) {
				dragDropManager.getActions().endDrag();
			}
		};
		window.addEventListener('pointerdown', recover, true);
		return () => window.removeEventListener('pointerdown', recover, true);
	}, [active, dragDropManager]);
}

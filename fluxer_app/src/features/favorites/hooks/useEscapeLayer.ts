// SPDX-License-Identifier: AGPL-3.0-or-later

import LayerManager, {LayerType} from '@app/features/ui/state/LayerManager';
import {useEffect, useId, useLayoutEffect, useRef} from 'react';

export function useEscapeLayer(active: boolean, onEscape: () => void): void {
	const layerKey = useId();
	const onEscapeRef = useRef(onEscape);
	useLayoutEffect(() => {
		onEscapeRef.current = onEscape;
	}, [onEscape]);
	useEffect(() => {
		if (!active) return;
		LayerManager.addLayer(LayerType.MODAL, layerKey, () => onEscapeRef.current());
		return () => LayerManager.removeLayer(LayerType.MODAL, layerKey);
	}, [active, layerKey]);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';
import {useMemo} from 'react';

interface AppZoomPositionerSpacing {
	sideOffset: number;
	collisionPadding: number;
}

export function useAppRemScale(ownerDocument?: Document | null): number {
	const zoomLevel = Accessibility.zoomLevel;
	return useMemo(() => getAppRemScale(ownerDocument ?? undefined), [ownerDocument, zoomLevel]);
}

export function useAppZoomPx(designPx: number, ownerDocument?: Document | null): number {
	return designPx * useAppRemScale(ownerDocument);
}

export function useAppZoomPositionerSpacing(
	sideOffsetPx: number,
	collisionPaddingPx: number,
	ownerDocument?: Document | null,
): AppZoomPositionerSpacing {
	const remScale = useAppRemScale(ownerDocument);
	return useMemo(
		() => ({sideOffset: sideOffsetPx * remScale, collisionPadding: collisionPaddingPx * remScale}),
		[sideOffsetPx, collisionPaddingPx, remScale],
	);
}

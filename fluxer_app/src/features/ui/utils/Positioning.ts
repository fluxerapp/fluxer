// SPDX-License-Identifier: AGPL-3.0-or-later

import {getAppZoomDesignViewportSize} from '@app/features/ui/utils/AppZoomUtils';

export function getAdaptivePadding(ownerWindow: Window): number {
	const {width, height} = getAppZoomDesignViewportSize(ownerWindow.document);
	const minDimension = Math.min(width, height);
	if (minDimension < 400) return 4;
	if (minDimension < 768) return 8;
	if (minDimension < 1024) return 12;
	return 16;
}

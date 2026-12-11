// SPDX-License-Identifier: AGPL-3.0-or-later

import {MASONRY_TILE_SPACING_PX} from '@app/features/channel/components/pickers/shared/PickerConstants';
import {getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';

export interface ComputeColumnsOptions {
	minColumns?: number;
}

export function computeMasonryColumns(containerWidth: number, options: ComputeColumnsOptions = {}): number {
	const minColumns = options.minColumns ?? 1;
	if (containerWidth <= 0) return minColumns;
	const logicalWidth = containerWidth / getAppRemScale();
	const columns = Math.floor((logicalWidth + MASONRY_TILE_SPACING_PX) / (200 + MASONRY_TILE_SPACING_PX));
	return Math.max(minColumns, Math.min(columns, 8));
}

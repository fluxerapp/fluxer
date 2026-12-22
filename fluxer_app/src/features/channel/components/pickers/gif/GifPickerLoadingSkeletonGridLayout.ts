// SPDX-License-Identifier: AGPL-3.0-or-later

import {computeMasonryColumns} from '@app/features/channel/components/pickers/shared/ComputeColumns';
import {
	MASONRY_PADDING_PX,
	MASONRY_TILE_SPACING_PX,
} from '@app/features/channel/components/pickers/shared/PickerConstants';
import {getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';

interface GifPickerLoadingSkeletonGifSpec {
	key: string;
	width: number;
	height: number;
}

export interface GifPickerLoadingSkeletonLayoutItem extends GifPickerLoadingSkeletonGifSpec {
	index: number;
	column: number;
	left: number;
	top: number;
	renderedWidth: number;
	renderedHeight: number;
}

export interface GifPickerLoadingSkeletonLayoutInput {
	viewportWidth: number;
	viewportHeight: number;
}

const GIF_PICKER_LOADING_SKELETON_GIF_SPECS: ReadonlyArray<GifPickerLoadingSkeletonGifSpec> = [
	{key: 'square-255', width: 255, height: 255},
	{key: 'wide-640-358', width: 640, height: 358},
	{key: 'wide-480-270', width: 480, height: 270},
	{key: 'near-square-640-584', width: 640, height: 584},
	{key: 'wide-640-360', width: 640, height: 360},
	{key: 'wide-640-356', width: 640, height: 356},
	{key: 'square-640', width: 640, height: 640},
	{key: 'landscape-244-160', width: 244, height: 160},
	{key: 'landscape-498-296', width: 498, height: 296},
	{key: 'square-400', width: 400, height: 400},
	{key: 'portrait-325-498', width: 325, height: 498},
	{key: 'portrait-400-498', width: 400, height: 498},
	{key: 'panorama-498-200', width: 498, height: 200},
	{key: 'landscape-300-170', width: 300, height: 170},
	{key: 'square-498', width: 498, height: 498},
	{key: 'half-wide-498-249', width: 498, height: 249},
	{key: 'landscape-360-216', width: 360, height: 216},
	{key: 'landscape-640-428', width: 640, height: 428},
	{key: 'near-square-244-240', width: 244, height: 240},
	{key: 'landscape-498-278', width: 498, height: 278},
	{key: 'portrait-640-602', width: 640, height: 602},
	{key: 'half-wide-400-200', width: 400, height: 200},
	{key: 'landscape-640-292', width: 640, height: 292},
	{key: 'portrait-498-407', width: 498, height: 407},
	{key: 'square-232', width: 232, height: 232},
	{key: 'landscape-640-352', width: 640, height: 352},
	{key: 'portrait-498-468', width: 498, height: 468},
	{key: 'panorama-365-182', width: 365, height: 182},
];

export function buildGifPickerLoadingSkeletonLayout({
	viewportWidth,
	viewportHeight,
}: GifPickerLoadingSkeletonLayoutInput): Array<GifPickerLoadingSkeletonLayoutItem> {
	if (viewportWidth <= 0 || viewportHeight <= 0) {
		return [];
	}
	const remScale = getAppRemScale();
	const tileSpacing = MASONRY_TILE_SPACING_PX * remScale;
	const paddingPx = MASONRY_PADDING_PX * remScale;
	const columns = computeMasonryColumns(viewportWidth, {minColumns: 2});
	const laneWidth = (viewportWidth - paddingPx * 2 - tileSpacing * Math.max(0, columns - 1)) / Math.max(1, columns);
	if (laneWidth <= 0) {
		return [];
	}
	const laneFill = Array.from({length: columns}, () => paddingPx);
	const visibleBottom = viewportHeight + paddingPx * 2;
	const layout: Array<GifPickerLoadingSkeletonLayoutItem> = [];
	for (let index = 0; index < GIF_PICKER_LOADING_SKELETON_GIF_SPECS.length; index += 1) {
		const spec = GIF_PICKER_LOADING_SKELETON_GIF_SPECS[index];
		if (!spec) {
			continue;
		}
		const column = findShortestColumnIndex(laneFill);
		const left = paddingPx + column * (laneWidth + tileSpacing);
		const top = laneFill[column] ?? paddingPx;
		const renderedHeight = laneWidth * (spec.height / spec.width);
		laneFill[column] = top + renderedHeight + tileSpacing;
		if (top > visibleBottom) {
			continue;
		}
		layout.push({
			...spec,
			index,
			column,
			left,
			top,
			renderedWidth: laneWidth,
			renderedHeight,
		});
	}
	return layout;
}

function findShortestColumnIndex(laneFill: ReadonlyArray<number>): number {
	let shortestColumn = 0;
	let shortestHeight = laneFill[0] ?? 0;
	for (let column = 1; column < laneFill.length; column += 1) {
		const height = laneFill[column];
		if (height < shortestHeight) {
			shortestColumn = column;
			shortestHeight = height;
		}
	}
	return shortestColumn;
}

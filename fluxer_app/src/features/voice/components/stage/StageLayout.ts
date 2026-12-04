// SPDX-License-Identifier: AGPL-3.0-or-later

export interface StageLayoutMetrics {
	readonly mobile: boolean;
	readonly padding: number;
	readonly inner: number;
	readonly gap: number;
	readonly columnGap: number;
	readonly titleHeight: number;
	readonly headingHeight: number;
	readonly speakerColumns: number;
	readonly speakerWidth: number;
	readonly speakerHeight: number;
	readonly audienceColumns: number;
	readonly audienceWidth: number;
	readonly audienceHeight: number;
}

export interface StageLayoutRow {
	readonly key: string;
	readonly kind: 'title' | 'speakers-heading' | 'audience-heading' | 'speaker-row' | 'speaker-empty' | 'audience-row';
	readonly top: number;
	readonly height: number;
	readonly index: number;
}

export interface StagePlacement {
	readonly x: number;
	readonly y: number;
	readonly width: number;
	readonly height: number;
}

export interface StageSections {
	readonly speakersOpen: boolean;
	readonly audienceOpen: boolean;
}

const PADDING = 16;
const GAP = 8;
const TOP_PADDING = 24;
const TITLE_HEIGHT = 54;
const MOBILE_TITLE_HEIGHT = 50;
const TITLE_GAP = 16;
const MEDIA_GAP = 8;
const HEADING_HEIGHT = 48;
const HEADING_GAP = 8;
const SECTION_GAP = 16;
const AUDIENCE_CELL = 102;
const AUDIENCE_ROW = 98;
const EMPTY_AUDIENCE_HEIGHT = 98;
const BOTTOM_PADDING = 16;
const SPEAKER_ASPECT = 9 / 16;
const COMPACT_SPEAKER_HEIGHT = 112;

function speakerColumnsFor(inner: number, panelOpen: boolean): number {
	if (inner < 424) return 1;
	if (inner < 624) return 2;
	if (inner < 824 || panelOpen) return 3;
	return 4;
}

function balancedColumns(count: number, columns: number): number {
	if (count <= columns) return Math.max(1, count);
	return Math.ceil(count / Math.ceil(count / columns));
}

export function resolveStageLayoutMetrics(
	containerWidth: number,
	mobile: boolean,
	speakerCount: number,
	panelOpen = false,
	titleHeight: number | null = null,
): StageLayoutMetrics {
	const inner = Math.max(0, containerWidth - PADDING * 2);
	const audienceColumns = Math.max(1, Math.floor(inner / AUDIENCE_CELL));
	const audienceWidth = Math.floor(inner / audienceColumns);
	const columns = mobile ? audienceColumns : speakerColumnsFor(inner, panelOpen);
	const columnGap = mobile ? 0 : GAP;
	const speakerWidth = mobile ? audienceWidth : Math.max(0, Math.floor((inner - columnGap * (columns - 1)) / columns));
	return {
		mobile,
		padding: PADDING,
		inner,
		gap: GAP,
		columnGap,
		titleHeight: titleHeight ?? (mobile ? MOBILE_TITLE_HEIGHT : TITLE_HEIGHT),
		headingHeight: HEADING_HEIGHT,
		speakerColumns: mobile ? Math.max(1, Math.min(speakerCount, columns)) : balancedColumns(speakerCount, columns),
		speakerWidth,
		speakerHeight: mobile ? COMPACT_SPEAKER_HEIGHT : Math.round(speakerWidth * SPEAKER_ASPECT),
		audienceColumns,
		audienceWidth,
		audienceHeight: AUDIENCE_ROW,
	};
}

export function buildStageRows(
	metrics: StageLayoutMetrics,
	mediaHeight: number,
	speakerCount: number,
	audienceSlots: number,
	sections: StageSections,
	emptySpeakerHeight: number = metrics.speakerHeight,
): {rows: Array<StageLayoutRow>; height: number} {
	const rows: Array<StageLayoutRow> = [];
	let top = TOP_PADDING;
	rows.push({key: 'title', kind: 'title', top, height: metrics.titleHeight, index: 0});
	top += metrics.titleHeight + TITLE_GAP;
	if (mediaHeight > 0) top += mediaHeight + MEDIA_GAP;
	rows.push({key: 'speakers-heading', kind: 'speakers-heading', top, height: metrics.headingHeight, index: 0});
	top += metrics.headingHeight;
	if (sections.speakersOpen) {
		top += HEADING_GAP;
		const speakerRows = Math.ceil(speakerCount / metrics.speakerColumns);
		if (speakerRows === 0) {
			rows.push({key: 'speaker-empty', kind: 'speaker-empty', top, height: emptySpeakerHeight, index: 0});
			top += emptySpeakerHeight;
		}
		for (let row = 0; row < speakerRows; row++) {
			rows.push({key: `speaker-row-${row}`, kind: 'speaker-row', top, height: metrics.speakerHeight, index: row});
			top += metrics.speakerHeight + (row < speakerRows - 1 ? metrics.gap : 0);
		}
	}
	top += SECTION_GAP;
	rows.push({key: 'audience-heading', kind: 'audience-heading', top, height: metrics.headingHeight, index: 0});
	top += metrics.headingHeight;
	if (sections.audienceOpen) {
		top += HEADING_GAP;
		if (audienceSlots === 0) {
			rows.push({key: 'audience-row-0', kind: 'audience-row', top, height: EMPTY_AUDIENCE_HEIGHT, index: 0});
			top += EMPTY_AUDIENCE_HEIGHT;
		}
		const audienceRows = Math.ceil(audienceSlots / metrics.audienceColumns);
		for (let row = 0; row < audienceRows; row++) {
			rows.push({key: `audience-row-${row}`, kind: 'audience-row', top, height: metrics.audienceHeight, index: row});
			top += metrics.audienceHeight;
		}
	}
	return {rows, height: top + BOTTOM_PADDING};
}

export function mediaTop(metrics: StageLayoutMetrics): number {
	return TOP_PADDING + metrics.titleHeight + TITLE_GAP;
}

export function placeSpeaker(
	metrics: StageLayoutMetrics,
	firstRowTop: number,
	index: number,
	count: number,
): StagePlacement {
	const row = Math.floor(index / metrics.speakerColumns);
	const column = index % metrics.speakerColumns;
	const inRow = Math.min(metrics.speakerColumns, count - row * metrics.speakerColumns);
	const used = inRow * metrics.speakerWidth + metrics.columnGap * (inRow - 1);
	const offset = Math.max(0, Math.floor((metrics.inner - used) / 2));
	return {
		x: metrics.padding + offset + column * (metrics.speakerWidth + metrics.columnGap),
		y: firstRowTop + row * (metrics.speakerHeight + metrics.gap),
		width: metrics.speakerWidth,
		height: metrics.speakerHeight,
	};
}

export function placeAudience(metrics: StageLayoutMetrics, firstRowTop: number, index: number): StagePlacement {
	const row = Math.floor(index / metrics.audienceColumns);
	const column = index % metrics.audienceColumns;
	const offset = Math.floor((metrics.inner - metrics.audienceColumns * metrics.audienceWidth) / 2);
	return {
		x: metrics.padding + offset + column * metrics.audienceWidth,
		y: firstRowTop + row * metrics.audienceHeight,
		width: metrics.audienceWidth,
		height: metrics.audienceHeight,
	};
}

export function visibleAudienceRange(
	metrics: StageLayoutMetrics,
	firstRowTop: number,
	scrollTop: number,
	viewportHeight: number,
	slots: number,
): [number, number] {
	if (slots === 0) return [0, -1];
	const rowStride = metrics.audienceHeight;
	const firstRow = Math.max(0, Math.floor((scrollTop - firstRowTop) / rowStride) - 1);
	const lastRow = Math.max(0, Math.ceil((scrollTop + viewportHeight - firstRowTop) / rowStride) + 1);
	const first = Math.min(slots - 1, firstRow * metrics.audienceColumns);
	const last = Math.min(slots - 1, (lastRow + 1) * metrics.audienceColumns - 1);
	return [first, last];
}

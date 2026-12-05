// SPDX-License-Identifier: AGPL-3.0-or-later

export interface StageLayoutMetrics {
	readonly mobile: boolean;
	readonly compact: boolean;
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
	readonly audienceTileWidth: number;
	readonly audienceHeight: number;
}

export interface StageLayoutRow {
	readonly key: string;
	readonly kind:
		| 'title'
		| 'notice'
		| 'speakers-heading'
		| 'audience-heading'
		| 'speaker-row'
		| 'speaker-empty'
		| 'audience-row';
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
const DESKTOP_TOP_PADDING = 8;
const MOBILE_TITLE_HEIGHT = 50;
const TITLE_GAP = 16;
const FOCUS_GAP = 8;
const HEADING_HEIGHT = 40;
const HEADING_GAP = 12;
const SECTION_GAP = 16;
const NOTICE_GAP = 8;
const COMPACT_SPEAKER_CELL = 102;
const AUDIENCE_TILE_MIN = 76;
const AUDIENCE_TILE_MAX = 104;
const AUDIENCE_TILE_GAP = 8;
const AUDIENCE_ROW = 106;
const EMPTY_AUDIENCE_HEIGHT = 98;
const BOTTOM_PADDING = 16;
const MOBILE_BOTTOM_PADDING = 40;
const SPEAKER_ASPECT = 9 / 16;
const COMPACT_SPEAKER_HEIGHT = 112;
const FOCUS_TILE_MIN_WIDTH = 168;
const FOCUS_MAX_COLUMNS = 6;
const FOCUS_MIN_HEIGHT = 180;
const FOCUS_VIEWPORT_SHARE = 0.68;
const SPEAKER_VIEWPORT_SHARE = 0.56;
const SPEAKER_MIN_WIDTH = 168;
const SPEAKER_MAX_WIDTH = 960;

export interface StageLayoutOptions {
	readonly compact: boolean;
	readonly focused: boolean;
	readonly viewportHeight: number;
}

function speakerColumnsFor(inner: number, panelOpen: boolean, focused: boolean): number {
	if (focused) {
		const fit = Math.floor((inner + GAP) / (FOCUS_TILE_MIN_WIDTH + GAP));
		return Math.max(1, Math.min(FOCUS_MAX_COLUMNS, fit));
	}
	if (inner < 424) return 1;
	if (inner < 624) return 2;
	if (inner < 824 || panelOpen) return 3;
	return 4;
}

function fittedSpeakerWidth(inner: number, columns: number, speakerCount: number, viewportHeight: number): number {
	const byWidth = Math.floor((inner - GAP * (columns - 1)) / columns);
	const rows = Math.max(1, Math.ceil(speakerCount / columns));
	const heightBudget = Math.max(0, viewportHeight * SPEAKER_VIEWPORT_SHARE - GAP * (rows - 1)) / rows;
	const byHeight = Math.floor(heightBudget / SPEAKER_ASPECT);
	return Math.max(0, Math.min(byWidth, SPEAKER_MAX_WIDTH, Math.max(SPEAKER_MIN_WIDTH, byHeight)));
}

function balancedColumns(count: number, columns: number): number {
	if (count <= columns) return Math.max(1, count);
	return Math.ceil(count / Math.ceil(count / columns));
}

export function resolveStageLayoutMetrics(
	containerWidth: number,
	mobile: boolean,
	speakerCount: number,
	panelOpen: boolean,
	titleHeight: number | null,
	options: StageLayoutOptions,
): StageLayoutMetrics {
	const {compact, focused, viewportHeight} = options;
	const inner = Math.max(0, containerWidth - PADDING * 2);
	const compactColumns = Math.max(1, Math.floor(inner / COMPACT_SPEAKER_CELL));
	const audienceColumns = Math.max(
		1,
		Math.floor((inner + AUDIENCE_TILE_GAP) / (AUDIENCE_TILE_MIN + AUDIENCE_TILE_GAP)),
	);
	const audienceTileWidth = Math.min(
		AUDIENCE_TILE_MAX,
		Math.max(0, (inner - AUDIENCE_TILE_GAP * (audienceColumns - 1)) / audienceColumns),
	);
	const compactWidth = Math.floor(inner / compactColumns);
	const columns = compact ? compactColumns : speakerColumnsFor(inner, panelOpen, focused);
	const columnGap = compact ? 0 : GAP;
	const usedColumns = balancedColumns(speakerCount, columns);
	let speakerWidth = compactWidth;
	if (!compact && (focused || speakerCount === 0)) {
		speakerWidth = Math.max(0, Math.floor((inner - columnGap * (columns - 1)) / columns));
	} else if (!compact && mobile) {
		speakerWidth = Math.max(0, Math.floor((inner - columnGap * (usedColumns - 1)) / usedColumns));
	} else if (!compact) {
		speakerWidth = fittedSpeakerWidth(inner, usedColumns, speakerCount, viewportHeight);
	}
	return {
		mobile,
		compact,
		padding: PADDING,
		inner,
		gap: GAP,
		columnGap,
		titleHeight: mobile ? (titleHeight ?? MOBILE_TITLE_HEIGHT) : 0,
		headingHeight: HEADING_HEIGHT,
		speakerColumns: compact ? Math.max(1, Math.min(speakerCount, columns)) : usedColumns,
		speakerWidth,
		speakerHeight: compact ? COMPACT_SPEAKER_HEIGHT : Math.round(speakerWidth * SPEAKER_ASPECT),
		audienceColumns,
		audienceTileWidth,
		audienceHeight: AUDIENCE_ROW,
	};
}

export function focusHeightFor(metrics: StageLayoutMetrics, viewportHeight: number, noticeHeight = 0): number {
	const above = topPadding(metrics) + (metrics.titleHeight > 0 ? metrics.titleHeight + TITLE_GAP : 0) + noticeHeight;
	const below =
		FOCUS_GAP +
		metrics.headingHeight +
		HEADING_GAP +
		metrics.speakerHeight +
		SECTION_GAP +
		metrics.headingHeight +
		BOTTOM_PADDING;
	const byWidth = metrics.inner * SPEAKER_ASPECT;
	const byViewport = Math.max(
		FOCUS_MIN_HEIGHT,
		Math.min(viewportHeight * FOCUS_VIEWPORT_SHARE, viewportHeight - above - below),
	);
	return Math.round(Math.min(byWidth, byViewport));
}

export function buildStageRows(
	metrics: StageLayoutMetrics,
	focusHeight: number,
	speakerCount: number,
	audienceSlots: number,
	sections: StageSections,
	noticeHeight = 0,
	bottomReserve = 0,
): {rows: Array<StageLayoutRow>; height: number} {
	const rows: Array<StageLayoutRow> = [];
	let top = topPadding(metrics);
	if (metrics.titleHeight > 0) {
		rows.push({key: 'title', kind: 'title', top, height: metrics.titleHeight, index: 0});
		top += metrics.titleHeight + TITLE_GAP;
	}
	if (noticeHeight > 0) {
		rows.push({key: 'notice', kind: 'notice', top, height: noticeHeight - NOTICE_GAP, index: 0});
		top += noticeHeight;
	}
	if (focusHeight > 0) top += focusHeight + FOCUS_GAP;
	rows.push({key: 'speakers-heading', kind: 'speakers-heading', top, height: metrics.headingHeight, index: 0});
	top += metrics.headingHeight;
	if (sections.speakersOpen) {
		top += HEADING_GAP;
		const speakerRows = Math.ceil(speakerCount / metrics.speakerColumns);
		if (speakerRows === 0 && focusHeight === 0) {
			rows.push({key: 'speaker-empty', kind: 'speaker-empty', top, height: metrics.speakerHeight, index: 0});
			top += metrics.speakerHeight;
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
	return {rows, height: top + (metrics.mobile ? MOBILE_BOTTOM_PADDING : BOTTOM_PADDING) + bottomReserve};
}

function topPadding(metrics: StageLayoutMetrics): number {
	return metrics.titleHeight > 0 ? TOP_PADDING : DESKTOP_TOP_PADDING;
}

export function placeFocus(
	metrics: StageLayoutMetrics,
	focusHeight: number,
	noticeHeight: number,
	aspect: number,
): StagePlacement {
	const title = metrics.titleHeight > 0 ? metrics.titleHeight + TITLE_GAP : 0;
	const lead = noticeHeight;
	const width = Math.min(metrics.inner, Math.round(focusHeight * aspect));
	const height = Math.min(focusHeight, Math.round(metrics.inner / aspect));
	return {
		x: metrics.padding + Math.floor((metrics.inner - width) / 2),
		y: topPadding(metrics) + title + lead + Math.floor((focusHeight - height) / 2),
		width,
		height,
	};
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
	return {
		x: metrics.padding + column * (metrics.audienceTileWidth + AUDIENCE_TILE_GAP),
		y: firstRowTop + row * metrics.audienceHeight,
		width: metrics.audienceTileWidth,
		height: metrics.audienceHeight - AUDIENCE_TILE_GAP,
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

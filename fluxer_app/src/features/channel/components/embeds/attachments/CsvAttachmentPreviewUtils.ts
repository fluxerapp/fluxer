// SPDX-License-Identifier: AGPL-3.0-or-later

import {TableAlignment} from '@app/features/messaging/utils/markdown/parser/Enums';
import type {TableNode, TableRowNode} from '@app/features/messaging/utils/markdown/parser/Nodes';
import type {MessageAttachment} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';

type CsvRows = Array<Array<string>>;

export interface CsvPreview {
	rows: CsvRows;
	rowCount: number;
	columnCount: number;
}

export interface CsvPreviewLayout {
	hiddenColumnCount: number;
	hiddenRowCount: number;
	visibleColumnCount: number;
	visibleRowCount: number;
}

const MAX_CSV_PREVIEW_COLUMNS = 50;
const MAX_CSV_PREVIEW_CELLS = 5000;
const MAX_CSV_PREVIEW_CELL_LENGTH = 1000;
const TRUNCATED_CELL_SUFFIX = '...';

function getAttachmentExtension(attachment: MessageAttachment): string {
	return (attachment.filename ?? attachment.title ?? '').split('.').pop()?.toLowerCase() ?? '';
}

export function isCsvAttachment(attachment: MessageAttachment): boolean {
	const normalizedType = (attachment.content_type ?? '').toLowerCase().split(';')[0].trim();
	return (
		getAttachmentExtension(attachment) === 'csv' ||
		normalizedType === 'text/csv' ||
		normalizedType === 'application/csv'
	);
}

function isLineBreak(value: string): boolean {
	return value === '\n' || value === '\r';
}

export function parseCsvPreview(content: string | null): CsvPreview | null {
	if (content == null) {
		return null;
	}
	const rows: CsvRows = [];
	let rowCount = 0;
	let columnCount = 0;
	let storedCellCount = 0;
	let row: Array<string> = [];
	let rowColumnCount = 0;
	let cell = '';
	let cellLength = 0;
	let inQuotes = false;

	const isStoringCell = () => storedCellCount < MAX_CSV_PREVIEW_CELLS && rowColumnCount < MAX_CSV_PREVIEW_COLUMNS;
	const appendToCell = (value: string) => {
		if (cellLength < MAX_CSV_PREVIEW_CELL_LENGTH && isStoringCell()) {
			cell += value;
		}
		cellLength++;
	};
	const pushCell = () => {
		if (isStoringCell()) {
			row.push(cellLength > MAX_CSV_PREVIEW_CELL_LENGTH ? cell + TRUNCATED_CELL_SUFFIX : cell);
		}
		rowColumnCount++;
		cell = '';
		cellLength = 0;
	};
	const pushRow = () => {
		pushCell();
		if (storedCellCount < MAX_CSV_PREVIEW_CELLS) {
			rows.push(row);
			storedCellCount += row.length;
		}
		rowCount++;
		columnCount = Math.max(columnCount, rowColumnCount);
		row = [];
		rowColumnCount = 0;
	};

	for (let index = 0; index < content.length; index++) {
		const character = content[index];
		if (character === '"') {
			if (inQuotes && content[index + 1] === '"') {
				appendToCell('"');
				index++;
				continue;
			}
			inQuotes = !inQuotes;
			continue;
		}
		if (!inQuotes && character === ',') {
			pushCell();
			continue;
		}
		if (!inQuotes && isLineBreak(character)) {
			pushRow();
			if (character === '\r' && content[index + 1] === '\n') {
				index++;
			}
			continue;
		}
		appendToCell(character);
	}

	if (cellLength > 0 || rowColumnCount > 0) {
		pushRow();
	}
	return {rows, rowCount, columnCount};
}

export function getCsvPreviewLayout(preview: CsvPreview, maxRows: number): CsvPreviewLayout {
	const visibleColumnCount = Math.max(1, Math.min(preview.columnCount, MAX_CSV_PREVIEW_COLUMNS));
	const visibleRowCount = Math.min(
		preview.rows.length,
		maxRows,
		Math.floor(MAX_CSV_PREVIEW_CELLS / visibleColumnCount),
	);
	return {
		hiddenColumnCount: preview.columnCount - visibleColumnCount,
		hiddenRowCount: preview.rowCount - visibleRowCount,
		visibleColumnCount,
		visibleRowCount,
	};
}

function buildTableRow(row: Array<string>, columnCount: number): TableRowNode {
	return {
		type: 'TableRow',
		cells: Array.from({length: columnCount}, (_, cellIndex) => ({
			type: 'TableCell',
			children: [
				{
					type: 'Text',
					content: row[cellIndex] ?? '',
				},
			],
		})),
	};
}

export function buildCsvTableNode(
	preview: CsvPreview,
	layout: CsvPreviewLayout,
	hiddenColumnsLabel: string | null,
	hiddenRowsLabel: string | null,
): TableNode {
	const columnCount = layout.visibleColumnCount + (hiddenColumnsLabel === null ? 0 : 1);
	const [header = [], ...bodyRows] = preview.rows.slice(0, layout.visibleRowCount);
	const headerCells = header.slice(0, layout.visibleColumnCount);
	if (hiddenColumnsLabel !== null) {
		headerCells[layout.visibleColumnCount] = hiddenColumnsLabel;
	}
	const rows = bodyRows.map((row) => buildTableRow(row.slice(0, layout.visibleColumnCount), columnCount));
	if (hiddenRowsLabel !== null) {
		rows.push(buildTableRow([hiddenRowsLabel], columnCount));
	}
	return {
		type: 'Table',
		header: buildTableRow(headerCells, columnCount),
		alignments: Array.from({length: columnCount}, () => TableAlignment.None),
		rows,
	};
}

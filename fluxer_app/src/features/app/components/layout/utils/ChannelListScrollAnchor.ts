// SPDX-License-Identifier: AGPL-3.0-or-later

const SELECTED_ROW_SELECTOR = '[aria-current="page"]';

interface AnchorCandidate {
	readonly selector: string;
	readonly offset: number;
}

export interface ChannelListScrollAnchor {
	readonly candidates: ReadonlyArray<AnchorCandidate>;
	readonly revealSelected: boolean;
}

function offsetInViewport(viewport: HTMLElement, node: HTMLElement): number {
	return node.getBoundingClientRect().top - viewport.getBoundingClientRect().top;
}

function rowCandidate(viewport: HTMLElement, row: HTMLElement): AnchorCandidate {
	return {
		selector: `[data-scroll-id="${CSS.escape(row.dataset.scrollId ?? '')}"]`,
		offset: offsetInViewport(viewport, row),
	};
}

export function readChannelListScrollAnchor(viewport: HTMLElement, revealSelected: boolean): ChannelListScrollAnchor {
	const viewportHeight = viewport.clientHeight;
	const candidates: Array<AnchorCandidate> = [];
	const selected = viewport.querySelector<HTMLElement>(SELECTED_ROW_SELECTOR);
	if (selected) {
		const offset = offsetInViewport(viewport, selected);
		if (offset >= 0 && offset + selected.offsetHeight <= viewportHeight) {
			candidates.push({selector: SELECTED_ROW_SELECTOR, offset});
		}
	}
	const rows = Array.from(viewport.querySelectorAll<HTMLElement>('[data-scroll-id]'));
	const firstVisible = rows.findIndex((row) => offsetInViewport(viewport, row) + row.offsetHeight > 0);
	if (firstVisible !== -1) {
		for (let index = firstVisible; index < rows.length; index++) {
			const candidate = rowCandidate(viewport, rows[index]);
			if (candidate.offset >= viewportHeight) break;
			candidates.push(candidate);
		}
		for (let index = firstVisible - 1; index >= 0; index--) {
			candidates.push(rowCandidate(viewport, rows[index]));
		}
	}
	return {candidates, revealSelected};
}

export function restoreChannelListScrollAnchor(viewport: HTMLElement, anchor: ChannelListScrollAnchor): void {
	for (const candidate of anchor.candidates) {
		const node = viewport.querySelector<HTMLElement>(candidate.selector);
		if (!node) continue;
		viewport.scrollTop += offsetInViewport(viewport, node) - candidate.offset;
		break;
	}
	if (!anchor.revealSelected) return;
	const selected = viewport.querySelector<HTMLElement>(SELECTED_ROW_SELECTOR);
	if (!selected) return;
	const top = offsetInViewport(viewport, selected);
	const bottom = top + selected.offsetHeight;
	if (top < 0) {
		viewport.scrollTop += top;
	} else if (bottom > viewport.clientHeight) {
		viewport.scrollTop += bottom - viewport.clientHeight;
	}
}

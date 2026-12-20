// SPDX-License-Identifier: AGPL-3.0-or-later

const TAB_MIN_WIDTH_PX = 96;
const TAB_ACTIVE_MIN_WIDTH_PX = 128;
const TAB_ICON_ONLY_WIDTH_PX = 40;

export function formatElapsed(ms: number): string {
	const totalSeconds = Math.max(0, Math.floor(ms / 1000));
	const hours = Math.floor(totalSeconds / 3600);
	const minutes = Math.floor((totalSeconds % 3600) / 60);
	const seconds = totalSeconds % 60;
	const pad = (value: number) => value.toString().padStart(2, '0');
	return hours > 0 ? `${hours}:${pad(minutes)}:${pad(seconds)}` : `${minutes}:${pad(seconds)}`;
}

type TabFit = 'full' | 'compact';

export interface TabLayout {
	readonly fit: TabFit;
	readonly labelledInactive: number;
}

export function layoutTabs(
	count: number,
	available: number,
	tabGap: number,
	scale: number,
	labelExtra = 0,
	paired = false,
): TabLayout {
	const inactive = Math.max(0, count - 1);
	const minWidth = (TAB_MIN_WIDTH_PX + labelExtra) * scale;
	const iconOnlyWidth = TAB_ICON_ONLY_WIDTH_PX * scale;
	const pairExtra = paired ? (TAB_ACTIVE_MIN_WIDTH_PX - TAB_MIN_WIDTH_PX) * scale : 0;
	const spare = available - inactive * tabGap - (TAB_ACTIVE_MIN_WIDTH_PX + labelExtra) * scale - pairExtra;
	if (inactive * minWidth <= spare) return {fit: 'full', labelledInactive: inactive};
	const labelCost = minWidth - iconOnlyWidth;
	const labelled = Math.floor((spare - inactive * iconOnlyWidth) / labelCost);
	return {fit: 'compact', labelledInactive: Math.min(inactive, Math.max(0, labelled))};
}

export function labelledTabIds(
	tabs: ReadonlyArray<{readonly id: string}>,
	activeId: string | null,
	layout: TabLayout,
): ReadonlySet<string> {
	const activeIndex = Math.max(
		0,
		tabs.findIndex((tab) => tab.id === activeId),
	);
	const byDistance = tabs
		.map((tab, index) => ({id: tab.id, distance: Math.abs(index - activeIndex), index}))
		.filter((entry) => entry.id !== activeId)
		.sort((left, right) => left.distance - right.distance || left.index - right.index);
	return new Set(byDistance.slice(0, layout.labelledInactive).map((entry) => entry.id));
}

export function labelledWithPartner<T extends {readonly id: string}>(
	tabs: ReadonlyArray<T>,
	activeId: string | null,
	partnerId: string | null,
	layout: TabLayout,
	pick: (tabs: ReadonlyArray<T>, activeId: string | null, layout: TabLayout) => ReadonlySet<string>,
): ReadonlySet<string> {
	if (partnerId === null || layout.fit === 'full') return pick(tabs, activeId, layout);
	const budget: TabLayout = {fit: 'compact', labelledInactive: Math.max(0, layout.labelledInactive - 1)};
	const labelled = new Set(
		pick(
			tabs.filter((tab) => tab.id !== partnerId),
			activeId,
			budget,
		),
	);
	labelled.add(partnerId);
	return labelled;
}

export type OverflowFade = 'none' | 'left' | 'right' | 'both';

export function readOverflowFade(tablist: HTMLElement): OverflowFade {
	if (tablist.scrollWidth <= tablist.clientWidth) return 'none';
	const bounds = tablist.getBoundingClientRect();
	let left = false;
	let right = false;
	for (const tab of tablist.querySelectorAll<HTMLElement>('[role="tab"]')) {
		const rect = tab.getBoundingClientRect();
		if (rect.left < bounds.left - 1) left = true;
		if (rect.right > bounds.right + 1) right = true;
	}
	if (left && right) return 'both';
	if (left) return 'left';
	return right ? 'right' : 'none';
}

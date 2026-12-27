// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FriendsTab} from '@app/features/channel/components/friends/FriendsTypes';
import {useLayoutEffect, useRef, useState} from 'react';
import {flushSync} from 'react-dom';

export type FriendsViewTab = Exclude<FriendsTab, 'add'>;
export type FriendsHeaderFitItem = FriendsViewTab | 'title' | 'divider' | 'addLabel' | 'addIcon' | 'more' | 'moreBadge';

export interface FriendsHeaderFit {
	readonly showTitle: boolean;
	readonly compactAdd: boolean;
	readonly hiddenTabs: ReadonlyArray<FriendsViewTab>;
}

export const FRIENDS_VIEW_TABS: ReadonlyArray<FriendsViewTab> = ['online', 'all', 'pending'];
const KEEP_PRIORITY: ReadonlyArray<FriendsViewTab> = ['online', 'pending', 'all'];
const FULL_FIT: FriendsHeaderFit = {showTitle: true, compactAdd: false, hiddenTabs: []};

interface FitInput {
	readonly available: number;
	readonly headerGap: number;
	readonly tabGap: number;
	readonly tabPadding: number;
	readonly widths: Readonly<Record<FriendsHeaderFitItem, number>>;
	readonly activeTab: FriendsTab;
	readonly titleAllowed: boolean;
	readonly previousHidden: ReadonlyArray<FriendsViewTab>;
}

function resolveFit({
	available,
	headerGap,
	tabGap,
	tabPadding,
	widths,
	activeTab,
	titleAllowed,
	previousHidden,
}: FitInput): FriendsHeaderFit {
	const row = (items: ReadonlyArray<number>) =>
		tabPadding * 2 + items.reduce((sum, width) => sum + width, 0) + tabGap * (items.length - 1);
	const fits = (width: number) => width <= available + 0.5;
	const allTabs = FRIENDS_VIEW_TABS.map((tab) => widths[tab]);
	const titleBlock = widths.title + widths.divider + headerGap * 2;
	if (titleAllowed && fits(titleBlock + row([...allTabs, widths.addLabel]))) return FULL_FIT;
	if (fits(row([...allTabs, widths.addLabel]))) return {showTitle: false, compactAdd: false, hiddenTabs: []};
	if (fits(row([...allTabs, widths.addIcon]))) return {showTitle: false, compactAdd: true, hiddenTabs: []};
	const candidates = KEEP_PRIORITY.filter((tab) => tab !== activeTab);
	const order = [
		...(activeTab === 'add' ? [] : [activeTab]),
		...candidates.filter((tab) => !previousHidden.includes(tab)),
		...candidates.filter((tab) => previousHidden.includes(tab)),
	];
	const kept: Array<FriendsViewTab> = [];
	for (const tab of order) {
		const candidate = [...kept, tab];
		const more = candidate.includes('pending') ? widths.more : widths.moreBadge;
		const candidateWidths = candidate.map((keptTab) => widths[keptTab]);
		if (kept.length === 0 || fits(row([...candidateWidths, widths.addIcon]) + tabGap + more)) kept.push(tab);
	}
	return {
		showTitle: false,
		compactAdd: true,
		hiddenTabs: FRIENDS_VIEW_TABS.filter((tab) => !kept.includes(tab)),
	};
}

function fitsAreEqual(a: FriendsHeaderFit, b: FriendsHeaderFit): boolean {
	return (
		a.showTitle === b.showTitle &&
		a.compactAdd === b.compactAdd &&
		a.hiddenTabs.length === b.hiddenTabs.length &&
		a.hiddenTabs.every((tab, index) => b.hiddenTabs[index] === tab)
	);
}

const px = (value: string) => Number.parseFloat(value) || 0;

export function useFriendsHeaderFit(activeTab: FriendsTab, titleAllowed: boolean) {
	const containerRef = useRef<HTMLDivElement | null>(null);
	const tablistRef = useRef<HTMLDivElement | null>(null);
	const measureRef = useRef<HTMLDivElement | null>(null);
	const [fit, setFit] = useState<FriendsHeaderFit>(FULL_FIT);
	const fitRef = useRef(fit);
	fitRef.current = fit;
	useLayoutEffect(() => {
		const container = containerRef.current;
		const tablist = tablistRef.current;
		const measure = measureRef.current;
		if (!container || !tablist || !measure) return;
		const measureItem = (item: FriendsHeaderFitItem) =>
			measure.querySelector(`[data-fit-item="${item}"]`)?.getBoundingClientRect().width ?? 0;
		const evaluate = (sync: boolean) => {
			const tablistStyle = getComputedStyle(tablist);
			const next = resolveFit({
				available: container.clientWidth,
				headerGap: px(getComputedStyle(container).columnGap),
				tabGap: px(tablistStyle.columnGap),
				tabPadding: px(tablistStyle.paddingInlineStart),
				widths: {
					title: measureItem('title'),
					divider: measureItem('divider'),
					online: measureItem('online'),
					all: measureItem('all'),
					pending: measureItem('pending'),
					addLabel: measureItem('addLabel'),
					addIcon: measureItem('addIcon'),
					more: measureItem('more'),
					moreBadge: measureItem('moreBadge'),
				},
				activeTab,
				titleAllowed,
				previousHidden: fitRef.current.hiddenTabs,
			});
			const apply = () => setFit((previous) => (fitsAreEqual(previous, next) ? previous : next));
			if (sync) flushSync(apply);
			else apply();
		};
		evaluate(false);
		const resizeObserver = new ResizeObserver(() => evaluate(true));
		resizeObserver.observe(container);
		resizeObserver.observe(measure);
		return () => resizeObserver.disconnect();
	}, [activeTab, titleAllowed]);
	return {fit, containerRef, tablistRef, measureRef};
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {UNREAD_BADGE_DOT} from '@electron/main/UnreadBadge';
import type {AccountEngineAccountSummary} from '@fluxer/desktop_ipc/src/AccountEngineContract';

export interface DesktopBadgeAccountCounts {
	readonly mentions: number;
	readonly unread: boolean;
}

interface DesktopBadgeSources {
	readonly apply: (badge: number) => void;
	readonly accountKeys: () => ReadonlyArray<string>;
	readonly engineSummaries: () => ReadonlyArray<AccountEngineAccountSummary>;
	readonly changed: (accountKey: string) => void;
}

const viewReports = new Map<string, number>();
let sources: DesktopBadgeSources | null = null;
let appliedBadge: number | null = null;

export function configureDesktopBadge(next: DesktopBadgeSources | null): void {
	sources = next;
	viewReports.clear();
	appliedBadge = null;
	if (next !== null) recomputeDesktopBadge();
}

export function setDesktopBadgeViewReport(accountKey: string, badge: number): void {
	const changed = viewReports.get(accountKey) !== badge;
	viewReports.set(accountKey, badge);
	recomputeDesktopBadge();
	if (changed) sources?.changed(accountKey);
}

export function forgetDesktopBadgeViewReport(accountKey: string): void {
	if (!viewReports.delete(accountKey)) return;
	recomputeDesktopBadge();
	sources?.changed(accountKey);
}

function countsFromViewReport(badge: number): DesktopBadgeAccountCounts {
	if (badge === UNREAD_BADGE_DOT) return {mentions: 0, unread: true};
	return {mentions: Math.max(0, badge), unread: badge > 0};
}

function countsFromSummary(summary: AccountEngineAccountSummary | undefined): DesktopBadgeAccountCounts {
	if (summary === undefined) return {mentions: 0, unread: false};
	return {mentions: summary.mentionCount, unread: summary.unreadChannelCount > 0 || summary.mentionCount > 0};
}

export function desktopBadgeCountsFor(accountKey: string): DesktopBadgeAccountCounts {
	const current = sources;
	if (current === null) return {mentions: 0, unread: false};
	const report = viewReports.get(accountKey);
	if (report !== undefined) return countsFromViewReport(report);
	return countsFromSummary(current.engineSummaries().find((summary) => summary.accountKey === accountKey));
}

function aggregateBadge(mentions: number, unread: boolean): number {
	if (mentions > 0) return mentions;
	return unread ? UNREAD_BADGE_DOT : 0;
}

export function recomputeDesktopBadge(): void {
	const current = sources;
	if (current === null) return;
	let mentions = 0;
	let unread = false;
	for (const accountKey of current.accountKeys()) {
		const counts = desktopBadgeCountsFor(accountKey);
		mentions += counts.mentions;
		unread ||= counts.unread;
	}
	const badge = aggregateBadge(mentions, unread);
	if (badge === appliedBadge) return;
	appliedBadge = badge;
	current.apply(badge);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import {getDesktopTabsBridge, isDesktopTabsActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import MentionFeed from '@app/features/notification/state/MentionFeed';
import {Logger} from '@app/features/platform/utils/AppLogger';
import type {AccountEngineAccountActivity} from '@fluxer/desktop_ipc/src/AccountEngineContract';
import type {
	DesktopTabsChannelMatch,
	DesktopTabsGuildMatch,
	DesktopTabsSearchAccount,
	DesktopTabsSearchAnswer,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {makeAutoObservable, observableRef, runInAction} from 'mobx';

const logger = new Logger('TabsOtherAccounts');

interface LoadTabsActivityOptions {
	readonly query?: string;
	readonly channelLimit: number;
	readonly mentionLimit: number;
}

interface TabsAccountActivity extends AccountEngineAccountActivity {
	readonly channels: ReadonlyArray<DesktopTabsChannelMatch>;
	readonly guilds: ReadonlyArray<DesktopTabsGuildMatch>;
}

function toActivity(account: DesktopTabsSearchAccount): TabsAccountActivity {
	return {
		accountKey: account.railId,
		channels: account.answer?.channels ?? [],
		totalChannelCount: account.answer?.totalChannelCount ?? 0,
		guilds: account.answer?.guilds ?? [],
		mentions: account.answer?.mentions ?? [],
	};
}

function withChannelRead(account: DesktopTabsSearchAccount, channelId: string): DesktopTabsSearchAccount {
	const answer = account.answer;
	const channel = answer?.channels.find((entry) => entry.channelId === channelId);
	if (answer == null || channel === undefined || (channel.mentionCount === 0 && !channel.unread)) return account;
	const nextAnswer: DesktopTabsSearchAnswer = {
		...answer,
		channels: answer.channels.map((entry) =>
			entry.channelId === channelId ? {...entry, mentionCount: 0, unread: false} : entry,
		),
		totalChannelCount: Math.max(0, answer.totalChannelCount - 1),
	};
	const unread = nextAnswer.totalChannelCount > 0;
	return {
		...account,
		answer: nextAnswer,
		unread,
		mentions: unread ? Math.max(0, account.mentions - channel.mentionCount) : 0,
	};
}

function keepMentionState(
	account: DesktopTabsSearchAccount,
	previous: DesktopTabsSearchAccount | undefined,
): DesktopTabsSearchAccount {
	const kept = previous?.answer;
	if (kept == null) return account;
	if (account.answer == null) return {...account, answer: kept};
	return {
		...account,
		answer: {
			...account.answer,
			mentions: kept.mentions,
			mentionsPending: kept.mentionsPending,
			mentionsFailed: kept.mentionsFailed,
			mentionsPartial: kept.mentionsPartial,
		},
	};
}

class TabsOtherAccounts {
	accounts: ReadonlyArray<DesktopTabsSearchAccount> = [];
	revision = 0;
	private requested = 0;
	private applied = 0;

	constructor() {
		makeAutoObservable<this, 'requested' | 'applied'>(
			this,
			{accounts: observableRef, requested: false, applied: false},
			{autoBind: true},
		);
	}

	getAccount(railId: string): DesktopTabsSearchAccount | null {
		return this.accounts.find((account) => account.railId === railId) ?? null;
	}

	get withActivity(): ReadonlyArray<DesktopTabsSearchAccount> {
		return this.accounts
			.filter((account) => account.mentions > 0 || account.unread)
			.sort((left, right) => {
				const mentionOrder = Number(right.mentions > 0) - Number(left.mentions > 0);
				return mentionOrder !== 0 ? mentionOrder : right.lastFocusedAt - left.lastFocusedAt;
			});
	}

	get mentionsPending(): boolean {
		return this.accounts.some((account) => account.answer?.mentionsPending === true);
	}

	get mentionCount(): number {
		return this.accounts.reduce((total, account) => total + account.mentions, 0);
	}

	get accountsWithMentionsCount(): number {
		return this.accounts.filter((account) => account.mentions > 0).length;
	}

	get spanSeveralHosts(): boolean {
		return (
			this.accounts.some((account) => !account.sameInstance) ||
			new Set(this.accounts.map((account) => account.host)).size > 1
		);
	}

	noteAccountsChanged(): void {
		this.revision += 1;
	}

	refreshAccounts(): void {
		void this.loadActivity({channelLimit: 0, mentionLimit: 0});
	}

	async loadActivity(options: LoadTabsActivityOptions): Promise<ReadonlyArray<TabsAccountActivity>> {
		const bridge = getDesktopTabsBridge();
		if (bridge === null || !isDesktopTabsActive()) return [];
		this.requested += 1;
		const request = this.requested;
		try {
			const {includeEveryone, includeRoles} = MentionFeed.getFilters();
			const accounts = await bridge.search({
				query: options.query ?? '',
				channelLimit: options.channelLimit,
				mentionLimit: options.mentionLimit,
				mentionTypes: {includeEveryone, includeRoles},
			});
			runInAction(() => {
				if (request < this.applied) return;
				this.applied = request;
				if (options.mentionLimit > 0) {
					this.accounts = accounts;
					return;
				}
				const previous = new Map(this.accounts.map((account) => [account.railId, account]));
				this.accounts = accounts.map((account) => keepMentionState(account, previous.get(account.railId)));
			});
			return accounts.map(toActivity);
		} catch (error) {
			logger.warn('Failed to search the other accounts', error);
			return [];
		}
	}

	async ackChannel(railId: string, channelId: string, messageId: string): Promise<boolean> {
		const bridge = getDesktopTabsBridge();
		if (bridge === null) return false;
		try {
			const acked = await bridge.ackAccountChannel(railId, channelId, messageId);
			if (acked) {
				runInAction(() => {
					this.accounts = this.accounts.map((account) =>
						account.railId === railId ? withChannelRead(account, channelId) : account,
					);
				});
			}
			return acked;
		} catch (error) {
			logger.warn('Failed to mark a channel on another account as read', error);
			return false;
		}
	}

	open(railId: string, path: string | null, {newTab}: {readonly newTab: boolean} = {newTab: false}): void {
		getDesktopTabsBridge()?.openAccountRoute(railId, path, newTab);
	}
}

export default new TabsOtherAccounts();

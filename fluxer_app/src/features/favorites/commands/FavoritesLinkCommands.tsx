// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {ToastWithAction} from '@app/features/favorites/components/FavoritesToast';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {makeAutoObservable} from 'mobx';
import {observer} from 'mobx-react-lite';

const ADDING_DESCRIPTOR = msg({
	message: 'Adding link {done, number} of {total, number}',
	comment: 'Progress toast while several links are added to Favorites one after another. Followed by a Cancel action.',
});
const ADDING_SPOKEN_DESCRIPTOR = msg({
	message: 'Adding links to Favorites',
	comment:
		'Read out by screen readers when adding several links to Favorites starts, in place of the changing progress.',
});
const ADDED_DESCRIPTOR = msg({
	message: '{count, plural, one {Added # link to Favorites} other {Added # links to Favorites}}',
	comment: 'Toast after several links were added to Favorites.',
});
const ALREADY_FAVORITE_DESCRIPTOR = msg({
	message: '{count, plural, one {# link was already in your Favorites} other {# links were already in your Favorites}}',
	comment: 'Toast after adding several links to Favorites where some of them were favorites already.',
});
const CANCELLED_DESCRIPTOR = msg({
	message: 'Stopped adding links',
	comment: 'Toast after someone cancelled adding several links to Favorites.',
});

export type LinkFailureReason = Exclude<FavoriteItemCommands.LinkOutcome, 'added' | 'existing' | 'cancelled'>;

export interface LinkFailure {
	url: string;
	reason: LinkFailureReason;
}

class FavoritesLinkQueueState {
	queue: Array<string> = [];
	total = 0;
	done = 0;
	private controller: AbortController | null = null;

	constructor() {
		makeAutoObservable<this, 'controller'>(this, {controller: false}, {autoBind: true});
	}

	get busy(): boolean {
		return this.controller !== null;
	}

	add(urls: ReadonlyArray<string>): void {
		const fresh = urls.filter((url) => !this.queue.includes(url));
		this.queue.push(...fresh);
		this.total += fresh.length;
	}

	begin(): AbortSignal {
		this.controller = new AbortController();
		return this.controller.signal;
	}

	next(): string | null {
		return this.queue.shift() ?? null;
	}

	step(): void {
		this.done++;
	}

	cancel(): void {
		this.controller?.abort();
	}

	finish(): void {
		this.controller = null;
		this.queue = [];
		this.total = 0;
		this.done = 0;
	}
}

const FavoritesLinkQueue = new FavoritesLinkQueueState();

ResettableStates.register(FavoritesLinkQueue, () => {
	FavoritesLinkQueue.cancel();
	FavoritesLinkQueue.finish();
});

const LinkProgress = observer(({i18n}: {i18n: I18n}) => (
	<ToastWithAction
		label={i18n._(ADDING_DESCRIPTOR, {
			done: Math.min(FavoritesLinkQueue.total, FavoritesLinkQueue.done + 1),
			total: FavoritesLinkQueue.total,
		})}
		spokenLabel={i18n._(ADDING_SPOKEN_DESCRIPTOR)}
		action={i18n._(CANCEL_DESCRIPTOR)}
		data-flx="favorites.favorites-link-commands.link-progress.toast-with-action"
	/>
));

async function drainQueue(i18n: I18n, onFailed: (failures: Array<LinkFailure>) => void): Promise<void> {
	const signal = FavoritesLinkQueue.begin();
	const toastId = ToastCommands.createToast({
		type: 'info',
		persistent: true,
		children: <LinkProgress i18n={i18n} data-flx="favorites.favorites-link-commands.drain-queue.link-progress" />,
		onClick: () => FavoritesLinkQueue.cancel(),
	});
	let added = 0;
	let existing = 0;
	const failures: Array<LinkFailure> = [];
	try {
		for (let url = FavoritesLinkQueue.next(); url !== null && !signal.aborted; url = FavoritesLinkQueue.next()) {
			const outcome = await FavoriteItemCommands.addLink(url, signal);
			if (outcome === 'added') added++;
			else if (outcome === 'existing') existing++;
			else if (outcome !== 'cancelled') failures.push({url, reason: outcome});
			FavoritesLinkQueue.step();
		}
	} finally {
		ToastCommands.destroyToast(toastId);
		FavoritesLinkQueue.finish();
	}
	if (signal.aborted) ToastCommands.success(i18n._(CANCELLED_DESCRIPTOR));
	if (added > 0) ToastCommands.success(i18n._(ADDED_DESCRIPTOR, {count: added}));
	if (existing > 0)
		ToastCommands.createToast({type: 'info', children: i18n._(ALREADY_FAVORITE_DESCRIPTOR, {count: existing})});
	if (failures.length > 0) onFailed(failures);
}

export function queueFavoriteLinks(
	i18n: I18n,
	urls: ReadonlyArray<string>,
	onFailed: (failures: Array<LinkFailure>) => void,
): void {
	if (urls.length === 0) return;
	FavoritesLinkQueue.add(urls);
	if (!FavoritesLinkQueue.busy) void drainQueue(i18n, onFailed);
}

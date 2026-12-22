// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {ToastWithAction} from '@app/features/favorites/components/FavoritesToast';
import {maxUploadBytes} from '@app/features/favorites/state/FavoritesCopies';
import {favoriteFileSize} from '@app/features/favorites/utils/FavoriteFileSize';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {makeAutoObservable} from 'mobx';
import {observer} from 'mobx-react-lite';

const UPLOADING_ONE_DESCRIPTOR = msg({
	message: 'Uploading {name} ({percent, number, percent})',
	comment: 'Progress toast while one file is uploaded to Favorites. percent is how much is sent, such as 40%.',
});
const UPLOADING_MANY_DESCRIPTOR = msg({
	message: 'Uploading {done, number} of {total, number} ({percent, number, percent})',
	comment:
		'Progress toast while several files are uploaded to Favorites. done is the file being sent, percent is how much of all files is sent.',
});
const UPLOADING_SPOKEN_DESCRIPTOR = msg({
	message: 'Uploading files to Favorites',
	comment:
		'Read out by screen readers when an upload to Favorites starts, in place of the progress that keeps changing.',
});
const UPLOADED_DESCRIPTOR = msg({
	message: '{count, plural, one {Added # file to Favorites} other {Added # files to Favorites}}',
	comment: 'Toast after files were uploaded to Favorites.',
});
const ALREADY_FAVORITE_DESCRIPTOR = msg({
	message: '{count, plural, one {# file was already in your Favorites} other {# files were already in your Favorites}}',
	comment: 'Toast after an upload to Favorites where some files were favorites already.',
});
const UPLOAD_TOO_LARGE_DESCRIPTOR = msg({
	message: '{name} is too large to add to Favorites. The limit is {limit}.',
	comment: 'Toast when a file chosen for Favorites is over the upload limit. limit is a size such as 25 MB.',
});
const UPLOAD_UNSUPPORTED_DESCRIPTOR = msg({
	message: "{name} can't be added to Favorites. Choose an image, GIF, video or audio file.",
	comment: 'Toast when a file chosen for Favorites is not media that Fluxer can show.',
});
const UPLOAD_FAILED_DESCRIPTOR = msg({
	message: "Couldn't add {name} to Favorites. Try again.",
	comment: 'Toast when uploading a file to Favorites failed. name is the file name.',
});
const UPLOAD_CANCELLED_DESCRIPTOR = msg({
	message: 'Upload cancelled',
	comment: 'Toast after someone cancelled an upload of files to Favorites.',
});

const MEDIA_TYPE = /^(image|video|audio)\//;

function isFavoriteUploadCandidate(file: File): boolean {
	return file.type === '' || MEDIA_TYPE.test(file.type);
}

class FavoritesUploadState {
	queue: Array<File> = [];
	total = 0;
	done = 0;
	totalBytes = 0;
	sentBytes = 0;
	currentBytes = 0;
	currentName = '';
	private controller: AbortController | null = null;

	constructor() {
		makeAutoObservable<this, 'controller'>(this, {controller: false}, {autoBind: true});
	}

	get busy(): boolean {
		return this.controller !== null;
	}

	get fraction(): number {
		if (this.totalBytes === 0) return 0;
		return Math.min(1, (this.sentBytes + this.currentBytes) / this.totalBytes);
	}

	add(files: ReadonlyArray<File>): void {
		this.queue.push(...files);
		this.total += files.length;
		this.totalBytes += files.reduce((sum, file) => sum + file.size, 0);
	}

	begin(): AbortSignal {
		this.controller = new AbortController();
		return this.controller.signal;
	}

	next(): File | null {
		const file = this.queue.shift() ?? null;
		this.currentName = file?.name ?? '';
		this.currentBytes = 0;
		return file;
	}

	progress(loaded: number): void {
		this.currentBytes = loaded;
	}

	step(file: File): void {
		this.done++;
		this.sentBytes += file.size;
		this.currentBytes = 0;
	}

	cancel(): void {
		this.controller?.abort();
	}

	finish(): void {
		this.controller = null;
		this.queue = [];
		this.total = 0;
		this.done = 0;
		this.totalBytes = 0;
		this.sentBytes = 0;
		this.currentBytes = 0;
		this.currentName = '';
	}
}

const FavoritesUpload = new FavoritesUploadState();

ResettableStates.register(FavoritesUpload, () => {
	FavoritesUpload.cancel();
	FavoritesUpload.finish();
});

const UploadProgress = observer(({i18n}: {i18n: I18n}) => (
	<ToastWithAction
		label={
			FavoritesUpload.total > 1
				? i18n._(UPLOADING_MANY_DESCRIPTOR, {
						done: Math.min(FavoritesUpload.total, FavoritesUpload.done + 1),
						total: FavoritesUpload.total,
						percent: FavoritesUpload.fraction,
					})
				: i18n._(UPLOADING_ONE_DESCRIPTOR, {name: FavoritesUpload.currentName, percent: FavoritesUpload.fraction})
		}
		spokenLabel={i18n._(UPLOADING_SPOKEN_DESCRIPTOR)}
		action={i18n._(CANCEL_DESCRIPTOR)}
		data-flx="favorites.favorites-upload-commands.upload-progress.toast-with-action"
	/>
));

function reportFailure(i18n: I18n, name: string, outcome: FavoriteItemCommands.UploadOutcome, limit: number): void {
	switch (outcome) {
		case 'too_large':
			ToastCommands.error(i18n._(UPLOAD_TOO_LARGE_DESCRIPTOR, {name, limit: favoriteFileSize(limit)}));
			return;
		case 'unsupported':
			ToastCommands.error(i18n._(UPLOAD_UNSUPPORTED_DESCRIPTOR, {name}));
			return;
		case 'failed':
			ToastCommands.error(i18n._(UPLOAD_FAILED_DESCRIPTOR, {name}));
			return;
		case 'added':
		case 'existing':
		case 'blocked':
		case 'cancelled':
			return;
	}
}

async function drainQueue(i18n: I18n): Promise<void> {
	const signal = FavoritesUpload.begin();
	const toastId = ToastCommands.createToast({
		type: 'info',
		persistent: true,
		children: <UploadProgress i18n={i18n} data-flx="favorites.favorites-upload-commands.drain-queue.upload-progress" />,
		onClick: () => FavoritesUpload.cancel(),
	});
	let added = 0;
	let existing = 0;
	try {
		for (let file = FavoritesUpload.next(); file !== null && !signal.aborted; file = FavoritesUpload.next()) {
			const limit = maxUploadBytes();
			const outcome = isFavoriteUploadCandidate(file)
				? await FavoriteItemCommands.uploadFile(file, {
						maxBytes: limit,
						signal,
						onProgress: FavoritesUpload.progress,
					})
				: 'unsupported';
			if (outcome === 'added') added++;
			if (outcome === 'existing') existing++;
			reportFailure(i18n, file.name, outcome, limit);
			FavoritesUpload.step(file);
		}
	} finally {
		ToastCommands.destroyToast(toastId);
		FavoritesUpload.finish();
	}
	if (signal.aborted) ToastCommands.success(i18n._(UPLOAD_CANCELLED_DESCRIPTOR));
	if (added > 0) ToastCommands.success(i18n._(UPLOADED_DESCRIPTOR, {count: added}));
	if (existing > 0)
		ToastCommands.createToast({type: 'info', children: i18n._(ALREADY_FAVORITE_DESCRIPTOR, {count: existing})});
}

export function uploadFavoriteFiles(i18n: I18n, files: ReadonlyArray<File>): void {
	if (files.length === 0) return;
	FavoritesUpload.add(files);
	if (!FavoritesUpload.busy) void drainQueue(i18n);
}

export function pickAndUploadFavorites(i18n: I18n): void {
	const input = document.createElement('input');
	input.type = 'file';
	input.multiple = true;
	input.accept = 'image/*,video/*,audio/*';
	input.addEventListener('change', () => uploadFavoriteFiles(i18n, Array.from(input.files ?? [])), {once: true});
	input.click();
}

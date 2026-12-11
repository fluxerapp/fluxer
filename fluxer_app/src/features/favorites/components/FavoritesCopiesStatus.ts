// SPDX-License-Identifier: AGPL-3.0-or-later

import {COPIES_ON_THIS_COMPUTER_DESCRIPTOR} from '@app/features/favorites/components/FavoritesMessages';
import {favoriteFileSize} from '@app/features/favorites/utils/FavoriteFileSize';
import {getRelativeTimeFormat} from '@app/features/ui/utils/RelativeDayLabels';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import type {FavoritesCopiesError, FavoritesCopiesStatus} from '@fluxer/desktop_ipc/src/FavoritesCopiesContract';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {
	ArrowClockwiseIcon,
	CheckCircleIcon,
	CloudSlashIcon,
	HardDrivesIcon,
	PauseIcon,
	WarningCircleIcon,
} from '@phosphor-icons/react';

const OFF_TITLE_DESCRIPTOR = msg({
	message: 'Copies on this computer are off',
	comment: 'Status of the desktop app feature that keeps a copy of every favorite in a folder.',
});
const OFF_DETAIL_DESCRIPTOR = msg({
	message: 'Keep a copy of each favorite in a folder you choose.',
	comment: 'Second line of the status when copies on this computer are off.',
});
const COPYING_DESCRIPTOR = msg({
	message: 'Copying {done, number} of {total, number}',
	comment: 'Status while favorites are being copied to this computer.',
});
const UP_TO_DATE_TITLE_DESCRIPTOR = msg({
	message: 'Copies on this computer are up to date',
	comment: 'Status when every favorite has a copy on this computer.',
});
export const UP_TO_DATE_DESCRIPTOR = msg({
	message: 'Up to date',
	comment: 'Short status when every favorite has a copy on this computer.',
});
const COUNT_AND_SIZE_DESCRIPTOR = msg({
	message: '{count, plural, one {# file} other {# files}}, {size}',
	comment: 'How many favorites have a copy on this computer and how much space they use, such as 26 files, 4.2 MB.',
});
const UP_TO_DATE_COPIED_DESCRIPTOR = msg({
	message: 'Up to date, last copied {when}',
	comment: 'Short status when every favorite has a copy on this computer. when is a time such as 2 minutes ago.',
});
const PAUSED_TITLE_DESCRIPTOR = msg({message: 'Copies paused', comment: 'Status when copying favorites is paused.'});
const PAUSED_DETAIL_DESCRIPTOR = msg({
	message: 'Resume from Favorites settings',
	comment: 'Second line when copying favorites was paused by the person.',
});
const OFFLINE_TITLE_DESCRIPTOR = msg({
	message: 'Waiting for a connection',
	comment: 'Status when favorites cannot be copied because the computer is offline.',
});
const OFFLINE_DETAIL_DESCRIPTOR = msg({
	message: "Copying resumes when you're back online",
	comment: 'Second line when favorites cannot be copied because the computer is offline.',
});
const DISK_FULL_DESCRIPTOR = msg({
	message: 'Your disk is full. Free up some space and try again.',
	comment: 'Error when copies of favorites cannot be written because the disk is full.',
});
const MISSING_FOLDER_DESCRIPTOR = msg({
	message: "Fluxer can't find the folder. Reconnect the drive or choose another folder.",
	comment: 'Error when the folder for copies of favorites is gone, for example an unplugged drive.',
});
const NO_PERMISSION_DESCRIPTOR = msg({
	message: "Fluxer isn't allowed to write to this folder. Choose another folder or change its permissions.",
	comment: 'Error when the folder for copies of favorites cannot be written to.',
});
const OTHER_ACCOUNT_DESCRIPTOR = msg({
	message: "This folder has another account's favorites. Choose another folder.",
	comment: 'Error when the chosen folder already holds copies for a different account.',
});

type CopiesTone = 'off' | 'busy' | 'ok' | 'paused' | 'error';

interface CopiesStatusText {
	tone: CopiesTone;
	title: string;
	detail: string;
}

export function copiesStatusIcon(state: FavoritesCopiesStatus['state']): typeof CheckCircleIcon {
	switch (state) {
		case 'off':
			return HardDrivesIcon;
		case 'copying':
			return ArrowClockwiseIcon;
		case 'paused':
			return PauseIcon;
		case 'offline':
			return CloudSlashIcon;
		case 'error':
			return WarningCircleIcon;
		default:
			return CheckCircleIcon;
	}
}

export function relativeTime(iso: string | null): string | null {
	if (!iso) return null;
	const seconds = Math.round((Date.parse(iso) - Date.now()) / 1000);
	const format = getRelativeTimeFormat(getFormattingLocale());
	const abs = Math.abs(seconds);
	if (abs < 60) return format.format(Math.round(seconds), 'second');
	if (abs < 3600) return format.format(Math.round(seconds / 60), 'minute');
	if (abs < 86_400) return format.format(Math.round(seconds / 3600), 'hour');
	return format.format(Math.round(seconds / 86_400), 'day');
}

export function copiesErrorText(i18n: I18n, error: FavoritesCopiesError | null): string {
	switch (error) {
		case 'disk_full':
			return i18n._(DISK_FULL_DESCRIPTOR);
		case 'missing_folder':
			return i18n._(MISSING_FOLDER_DESCRIPTOR);
		case 'other_account':
			return i18n._(OTHER_ACCOUNT_DESCRIPTOR);
		default:
			return i18n._(NO_PERMISSION_DESCRIPTOR);
	}
}

function countAndSize(i18n: I18n, status: FavoritesCopiesStatus): string {
	return i18n._(COUNT_AND_SIZE_DESCRIPTOR, {count: status.files, size: favoriteFileSize(status.bytes)});
}

function upToDateDetail(i18n: I18n, when: string | null): string {
	return when ? i18n._(UP_TO_DATE_COPIED_DESCRIPTOR, {when}) : i18n._(UP_TO_DATE_DESCRIPTOR);
}

export function copiesStatusText(i18n: I18n, status: FavoritesCopiesStatus, long = false): CopiesStatusText {
	switch (status.state) {
		case 'off':
			return {tone: 'off', title: i18n._(OFF_TITLE_DESCRIPTOR), detail: i18n._(OFF_DETAIL_DESCRIPTOR)};
		case 'copying':
			return {
				tone: 'busy',
				title: i18n._(COPYING_DESCRIPTOR, {done: status.done, total: status.total}),
				detail: countAndSize(i18n, status),
			};
		case 'paused':
			return {
				tone: 'paused',
				title: i18n._(PAUSED_TITLE_DESCRIPTOR),
				detail: long ? countAndSize(i18n, status) : i18n._(PAUSED_DETAIL_DESCRIPTOR),
			};
		case 'offline':
			return {tone: 'paused', title: i18n._(OFFLINE_TITLE_DESCRIPTOR), detail: i18n._(OFFLINE_DETAIL_DESCRIPTOR)};
		case 'error':
			return {tone: 'error', title: i18n._(PAUSED_TITLE_DESCRIPTOR), detail: copiesErrorText(i18n, status.error)};
		default:
			return {
				tone: 'ok',
				title: long ? i18n._(UP_TO_DATE_TITLE_DESCRIPTOR) : i18n._(COPIES_ON_THIS_COMPUTER_DESCRIPTOR),
				detail: long ? countAndSize(i18n, status) : upToDateDetail(i18n, relativeTime(status.lastSyncedAt)),
			};
	}
}

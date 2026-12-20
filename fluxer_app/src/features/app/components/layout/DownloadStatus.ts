// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	DOWNLOAD_CANCELLED_DESCRIPTOR,
	DOWNLOAD_COMPLETED_DESCRIPTOR,
	DOWNLOAD_FAILED_DESCRIPTOR,
	DOWNLOAD_FILE_MISSING_DESCRIPTOR,
	DOWNLOAD_PROGRESS_DESCRIPTOR,
	DOWNLOAD_STARTING_DESCRIPTOR,
} from '@app/features/app/components/layout/DownloadsMessages';
import {formatFileSize} from '@app/features/messaging/utils/FileUtils';
import {formatRoundedPercentage} from '@app/features/ui/utils/PercentageFormatting';
import type {DownloadEntryEvent} from '@app/types/electron';
import type {I18n} from '@lingui/core';

type DownloadStatus = Pick<DownloadEntryEvent, 'state' | 'receivedBytes' | 'totalBytes' | 'fileExists'>;

export function describeDownload(i18n: I18n, entry: DownloadStatus): string {
	switch (entry.state) {
		case 'completed':
			return i18n._(entry.fileExists ? DOWNLOAD_COMPLETED_DESCRIPTOR : DOWNLOAD_FILE_MISSING_DESCRIPTOR);
		case 'canceled':
			return i18n._(DOWNLOAD_CANCELLED_DESCRIPTOR);
		case 'failed':
			return i18n._(DOWNLOAD_FAILED_DESCRIPTOR);
		case 'started':
			return i18n._(DOWNLOAD_STARTING_DESCRIPTOR);
		default:
			if (entry.totalBytes != null && entry.totalBytes > 0) {
				return i18n._(DOWNLOAD_PROGRESS_DESCRIPTOR, {
					progress: formatRoundedPercentage(i18n.locale, (entry.receivedBytes / entry.totalBytes) * 100),
					total: formatFileSize(i18n.locale, entry.totalBytes),
				});
			}
			return formatFileSize(i18n.locale, entry.receivedBytes);
	}
}

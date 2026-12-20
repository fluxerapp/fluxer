// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const DOWNLOADS_DESCRIPTOR = msg({
	message: 'View downloads',
	comment: 'Button in the app layout native titlebar that opens the downloads panel.',
});
export const DOWNLOADS_ACTIVE_DESCRIPTOR = msg({
	message: 'View downloads. {count, plural, one {# download in progress} other {# downloads in progress}}',
	comment:
		'Screen reader label of the titlebar button that opens the downloads panel, used while downloads are running. {count} is the number of downloads in progress.',
});
export const DOWNLOADS_TITLE_DESCRIPTOR = msg({
	message: 'Downloads',
	comment: 'Heading of the downloads panel.',
});
export const CLEAR_LIST_DESCRIPTOR = msg({
	message: 'Clear list',
	comment:
		'Removes finished downloads from the downloads panel. Downloaded files stay on disk and in-progress downloads stay in the list.',
});
export const SHOW_IN_FOLDER_DESCRIPTOR = msg({
	message: 'Show in folder',
	comment: 'Opens the folder containing a downloaded file.',
});
export const CANCEL_DOWNLOAD_DESCRIPTOR = msg({
	message: 'Cancel download',
	comment: 'Stops an in-progress download and deletes the partial file.',
});
export const REMOVE_DOWNLOAD_DESCRIPTOR = msg({
	message: 'Remove from list',
	comment: 'Removes a finished download from the downloads panel.',
});
export const DOWNLOAD_COMPLETED_DESCRIPTOR = msg({
	message: 'Completed',
	comment:
		'Status shown under a file name in the downloads panel once the file has finished downloading. Keep it short.',
});
export const DOWNLOAD_CANCELLED_DESCRIPTOR = msg({
	message: 'Cancelled. The partial file was deleted.',
	comment:
		'Status shown under a file name in the downloads panel after the user cancels the download. The part of the file that had already downloaded is deleted.',
});
export const DOWNLOAD_FILE_MISSING_DESCRIPTOR = msg({
	message: 'The file was moved or deleted.',
	comment:
		'Status shown under a file name in the downloads panel when the download finished but the file is no longer where it was saved.',
});
export const DOWNLOAD_FAILED_DESCRIPTOR = msg({
	message: 'Failed',
	comment: 'Status shown under a file name in the downloads panel when the download did not finish. Keep it short.',
});
export const DOWNLOAD_STARTING_DESCRIPTOR = msg({
	message: 'Starting',
	comment:
		'Status shown under a file name in the downloads panel while the download is starting and no data has arrived yet. Keep it short.',
});
export const DOWNLOAD_PROGRESS_DESCRIPTOR = msg({
	message: '{progress} of {total}',
	comment:
		'Download progress shown under a file name in the downloads panel. {progress} is the formatted percentage downloaded so far, for example 42%. {total} is the formatted size of the whole file, for example 3.2 MB.',
});

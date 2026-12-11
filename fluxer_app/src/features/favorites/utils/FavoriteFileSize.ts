// SPDX-License-Identifier: AGPL-3.0-or-later

import {formatFileSize} from '@app/features/messaging/utils/FileUtils';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';

export function favoriteFileSize(bytes: number): string {
	return formatFileSize(getFormattingLocale(), bytes, 'short', true);
}

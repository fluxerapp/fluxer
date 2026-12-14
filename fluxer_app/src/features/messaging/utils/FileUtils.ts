// SPDX-License-Identifier: AGPL-3.0-or-later

import {getCachedNumberFormat} from '@app/features/i18n/utils/IntlCache';

const FILE_SIZE_UNIT_BYTES = 1024;
const FILE_SIZE_UNITS = ['byte', 'kilobyte', 'megabyte', 'gigabyte', 'terabyte'] as const;

export function formatFileSize(
	locale: string,
	bytes: number,
	unitDisplay: 'narrow' | 'short' = 'narrow',
	fixedFraction = false,
): string {
	if (!Number.isSafeInteger(bytes) || bytes < 0) {
		throw new RangeError('File size must be a non-negative safe integer');
	}
	let unitIndex =
		bytes === 0
			? 0
			: Math.min(Math.floor(Math.log(bytes) / Math.log(FILE_SIZE_UNIT_BYTES)), FILE_SIZE_UNITS.length - 1);
	let value = bytes / FILE_SIZE_UNIT_BYTES ** unitIndex;
	if (Math.round(value * 10) / 10 >= FILE_SIZE_UNIT_BYTES && unitIndex < FILE_SIZE_UNITS.length - 1) {
		unitIndex += 1;
		value /= FILE_SIZE_UNIT_BYTES;
	}
	return getCachedNumberFormat(locale, {
		style: 'unit',
		unit: FILE_SIZE_UNITS[unitIndex],
		unitDisplay,
		minimumFractionDigits: fixedFraction && unitIndex > 0 ? 1 : 0,
		maximumFractionDigits: 1,
	}).format(value);
}

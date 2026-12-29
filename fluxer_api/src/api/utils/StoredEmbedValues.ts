// SPDX-License-Identifier: AGPL-3.0-or-later

import {isIsoTimestampMs} from '@fluxer/schema/src/primitives/DateValidators';

export function storableEmbedTimestamp(value: Date | null | undefined): Date | null {
	if (!value) return null;
	const timestamp = new Date(value);
	return isIsoTimestampMs(timestamp.getTime()) ? timestamp : null;
}

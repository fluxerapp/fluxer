// SPDX-License-Identifier: AGPL-3.0-or-later

import {readOptionalEnv} from '@app/api/utils/IntegerOptions';

function readActivityStreamSetting(): boolean {
	const value = readOptionalEnv('FLUXER_ACTIVITY_EVENTS')?.trim().toLowerCase() || 'false';
	if (value !== 'true' && value !== 'false') {
		throw new Error('FLUXER_ACTIVITY_EVENTS must be true or false');
	}
	return value === 'true';
}

const enabled = readActivityStreamSetting();

export function activityStreamEnabled(): boolean {
	return enabled;
}

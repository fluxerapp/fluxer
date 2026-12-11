// SPDX-License-Identifier: AGPL-3.0-or-later

import {readOptionalEnv} from '@app/api/utils/IntegerOptions';

export function hostedMediaBaseUrl(): string | null {
	return readOptionalEnv('FLUXER_HOSTED_MEDIA_BASE_URL')?.trim().replace(/\/+$/, '') || null;
}

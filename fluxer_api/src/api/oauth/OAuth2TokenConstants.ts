// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ApplicationID, createApplicationID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {ADMIN_OAUTH2_APPLICATION_ID} from '@fluxer/constants/src/Core';
import {seconds} from 'itty-time';

export const ACCESS_TOKEN_TTL_SECONDS = seconds('7 days');
const ADMIN_APPLICATION_ID = createApplicationID(ADMIN_OAUTH2_APPLICATION_ID);

export function accessTokenTtlSeconds(applicationId: ApplicationID): number {
	return applicationId === ADMIN_APPLICATION_ID ? Config.admin.sessionTtlHours * 3600 : ACCESS_TOKEN_TTL_SECONDS;
}
export const AUTHORIZATION_CODE_TTL_SECONDS = seconds('10 minutes');
export const REFRESH_TOKEN_TTL_SECONDS = seconds('30 days');

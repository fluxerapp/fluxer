// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID, type UserID} from '@app/api/BrandedTypes';
import {DELETED_USER_ID} from '@fluxer/constants/src/UserConstants';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';

export const SYSTEM_USER_ID = createUserID(0n);
export const SYNTHETIC_USER_IDS: ReadonlyArray<UserID> = [SYSTEM_USER_ID, createUserID(DELETED_USER_ID)];

export function isSyntheticUserId(userId: UserID): boolean {
	return SYNTHETIC_USER_IDS.includes(userId);
}

export function assertMutableUserId(userId: UserID): void {
	if (isSyntheticUserId(userId)) {
		throw new UnknownUserError();
	}
}

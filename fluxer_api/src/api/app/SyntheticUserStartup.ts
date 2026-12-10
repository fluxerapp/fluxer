// SPDX-License-Identifier: AGPL-3.0-or-later

import {SYNTHETIC_USER_IDS} from '@app/api/constants/Core';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import type {LoggerInterface} from '@fluxer/logger/src/LoggerInterface';

export async function removeStoredSyntheticUsers(users: UserRepository, logger: LoggerInterface): Promise<void> {
	for (const userId of SYNTHETIC_USER_IDS) {
		const removed = await users.removeStoredSyntheticUser(userId);
		if (removed) {
			logger.warn(
				{user_id: userId.toString(), username: removed.username, discriminator: removed.discriminator},
				'Removed a stored users row for a built-in account',
			);
		}
	}
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import type {User} from '@app/api/models/User';
import {getUserSearchService} from '@app/api/SearchFactory';
import {runSearchWrite} from '@app/api/search/SearchBackgroundWrite';

export class UserSearchRepository {
	indexUser(user: User): void {
		const userSearchService = getUserSearchService();
		if (!userSearchService) return;
		runSearchWrite('Failed to index user in search', () => userSearchService.indexUser(user), {
			key: `user:${user.id}`,
			context: {userId: user.id},
		});
	}

	updateUser(user: User): void {
		const userSearchService = getUserSearchService();
		if (!userSearchService) return;
		runSearchWrite('Failed to update user in search', () => userSearchService.updateUser(user), {
			key: `user:${user.id}`,
			context: {userId: user.id},
		});
	}
}

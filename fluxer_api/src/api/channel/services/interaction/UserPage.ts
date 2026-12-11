// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {mapUserToPartialResponse} from '@app/api/user/UserMappers';
import type {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';

export interface UserPage {
	users: Array<UserPartialResponse>;
	has_more: boolean;
	next_after: string | null;
}

export async function buildUserPage(
	userRepository: UserRepository,
	userIds: ReadonlyArray<UserID>,
	limit: number,
): Promise<UserPage> {
	const hasMore = userIds.length > limit;
	const pageIds = hasMore ? userIds.slice(0, limit) : userIds;
	if (pageIds.length === 0) return {users: [], has_more: false, next_after: null};
	const users = await userRepository.listUsers([...pageIds]);
	const usersById = new Map(users.map((user) => [user.id.toString(), user]));
	return {
		users: pageIds.flatMap((userId) => {
			const user = usersById.get(userId.toString());
			return user ? [mapUserToPartialResponse(user)] : [];
		}),
		has_more: hasMore,
		next_after: hasMore ? pageIds[pageIds.length - 1]!.toString() : null,
	};
}

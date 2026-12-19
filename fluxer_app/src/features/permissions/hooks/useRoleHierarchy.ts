// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Guild} from '@app/features/guild/models/Guild';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import Users from '@app/features/user/state/Users';
import {useCallback, useMemo} from 'react';

export function useRoleHierarchy(guild: Guild | null | undefined) {
	const currentUser = Users.currentUser;
	const wireGuild = useMemo(() => guild?.toJSON() ?? null, [guild]);
	const currentUserHighestRole = useMemo(() => {
		if (!wireGuild || !currentUser) return null;
		return PermissionUtils.getHighestRole(wireGuild, currentUser.id);
	}, [wireGuild, currentUser]);
	const canManageRole = useCallback(
		(role: {id: string; position: number; permissions: bigint}): boolean => {
			if (!guild || !wireGuild || !currentUser) return false;
			if (guild.isOwner(currentUser.id)) return true;
			if (!currentUserHighestRole) return false;
			return PermissionUtils.isRoleHigher(wireGuild, currentUser.id, currentUserHighestRole, role);
		},
		[guild, wireGuild, currentUser, currentUserHighestRole],
	);
	const canManageTarget = useCallback(
		(targetUserId: string): boolean => {
			if (!guild || !wireGuild || !currentUser) return false;
			if (guild.isOwner(currentUser.id)) return true;
			if (guild.isOwner(targetUserId)) return false;
			return PermissionUtils.canManageTargetUser(wireGuild, currentUser.id, currentUserHighestRole, targetUserId);
		},
		[guild, wireGuild, currentUser, currentUserHighestRole],
	);
	return {canManageRole, canManageTarget, currentUserHighestRole};
}

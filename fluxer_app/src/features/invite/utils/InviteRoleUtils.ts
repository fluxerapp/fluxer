// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildRole} from '@app/features/guild/models/GuildRole';
import type {GuildRoleOption} from '@app/features/permissions/hooks/useGuildRoleOptions';

export function getInviteAssignableRoles(options: ReadonlyArray<GuildRoleOption>): Array<GuildRole> {
	return options.filter(({role, canManage}) => canManage && !role.managed && !role.isEveryone).map(({role}) => role);
}

export function resolveInviteRoles(
	roleIds: ReadonlyArray<string> | undefined,
	roles: Readonly<Record<string, GuildRole>>,
): Array<GuildRole> {
	if (!roleIds || roleIds.length === 0) return [];
	const resolved: Array<GuildRole> = [];
	for (const id of roleIds) {
		const role = roles[id];
		if (role && !role.isEveryone) resolved.push(role);
	}
	return resolved.sort((a, b) => b.position - a.position);
}

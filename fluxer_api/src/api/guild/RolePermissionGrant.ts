// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID} from '@app/api/BrandedTypes';
import {mapGuildRoleToResponse} from '@app/api/guild/GuildModel';
import {type GuildUpdateLocks, withGuildUpdateLock} from '@app/api/guild/GuildUpdateLock';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {GuildRole} from '@app/api/models/GuildRole';

export async function grantRolePermissions(params: {
	guildId: GuildID;
	guildRepository: Pick<GuildRepository, 'listRoles' | 'upsertRole'>;
	gatewayService: Pick<IGatewayService, 'dispatchGuild'>;
	locks: GuildUpdateLocks;
	grant: (role: GuildRole) => bigint;
}): Promise<number> {
	const {guildId, guildRepository, gatewayService, locks, grant} = params;
	const updated = await withGuildUpdateLock(locks, guildId, async () => {
		const roles = await guildRepository.listRoles(guildId);
		return Promise.all(
			roles.flatMap((role) => {
				const missing = grant(role) & ~role.permissions;
				if (missing === 0n) return [];
				const row = role.toRow();
				return [guildRepository.upsertRole({...row, permissions: role.permissions | missing}, row)];
			}),
		);
	});
	if (updated.length === 0) return 0;
	await gatewayService.dispatchGuild({
		guildId,
		event: 'GUILD_ROLE_UPDATE_BULK',
		data: {roles: updated.map(mapGuildRoleToResponse)},
	});
	return updated.length;
}

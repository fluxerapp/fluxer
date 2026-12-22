// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import GuildMembers from '@app/features/member/state/GuildMembers';
import Users from '@app/features/user/state/Users';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const MANAGED_BY_DESCRIPTOR = msg({
	message: 'Managed by {botName}',
	comment: 'Label on a role that belongs to a bot. It is added to the bot automatically. {botName} is the bot name.',
});
const MANAGED_BY_A_BOT_DESCRIPTOR = msg({
	message: 'Managed by a bot',
	comment: 'Label on a role that belongs to a bot whose name is not known.',
});

export function managedRoleBotName(role: GuildRole): string | null {
	if (!role.managed || role.botId == null) return null;
	return Users.getUser(role.botId)?.displayName ?? null;
}

export function describeManagedRoleOwner(i18n: I18n, role: GuildRole): string | null {
	if (!role.managed) return null;
	const botName = managedRoleBotName(role);
	return botName != null ? i18n._(MANAGED_BY_DESCRIPTOR, {botName}) : i18n._(MANAGED_BY_A_BOT_DESCRIPTOR);
}

export function isManagedRoleOrphan(guild: Guild, role: GuildRole): boolean {
	if (!role.managed || role.botId == null) return false;
	return GuildMembers.isMembershipKnown(guild.id, role.botId) && GuildMembers.getMember(guild.id, role.botId) == null;
}

export function managedRoleDeleteBlocked(guild: Guild, role: GuildRole): boolean {
	return role.managed && !isManagedRoleOrphan(guild, role);
}

export function describeManagedRole(i18n: I18n, guild: Guild, role: GuildRole): string | null {
	if (isManagedRoleOrphan(guild, role)) return null;
	return describeManagedRoleOwner(i18n, role);
}

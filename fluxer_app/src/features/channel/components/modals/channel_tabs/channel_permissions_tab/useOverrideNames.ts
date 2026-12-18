// SPDX-License-Identifier: AGPL-3.0-or-later

import * as M from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionMessages';
import type {PermissionOverwrite} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/shared';
import type {Guild} from '@app/features/guild/models/Guild';
import GuildMembers from '@app/features/member/state/GuildMembers';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {useLingui} from '@lingui/react/macro';
import {useMemo} from 'react';

function overrideName(
	guild: Guild,
	overwrite: Pick<PermissionOverwrite, 'id' | 'type'>,
	unknownRole: string,
	unknownMember: string,
): string {
	if (overwrite.id === guild.id) return '@everyone';
	if (overwrite.type === 0) return guild.roles[overwrite.id]?.name ?? unknownRole;
	const nick = GuildMembers.getMember(guild.id, overwrite.id)?.nick;
	if (nick) return nick;
	const user = Users.getUser(overwrite.id);
	return user ? NicknameUtils.getDisplayName(user) : unknownMember;
}

export function useOverrideNames(
	guild: Guild | undefined,
	overwrites: ReadonlyArray<PermissionOverwrite>,
): ReadonlyMap<string, string> {
	const {i18n} = useLingui();
	const entries: Array<[string, string]> = [];
	if (guild) {
		const unknownRole = i18n._(M.UNKNOWN_ROLE);
		const unknownMember = i18n._(M.UNKNOWN_MEMBER);
		for (const overwrite of overwrites) {
			entries.push([overwrite.id, overrideName(guild, overwrite, unknownRole, unknownMember)]);
		}
	}
	const key = JSON.stringify(entries);
	return useMemo(() => new Map<string, string>(JSON.parse(key) as Array<[string, string]>), [key]);
}

// SPDX-License-Identifier: AGPL-3.0-or-later

import GuildRolesTab from '@app/features/guild/components/modals/guild_tabs/GuildRolesTab';
import GuildRolesTabRedesign from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign';
import SelfAssignableRolesRollout from '@app/features/guild/state/SelfAssignableRolesRollout';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const GuildRolesTabGate: React.FC<{guildId: string}> = observer(({guildId}) =>
	SelfAssignableRolesRollout.isActiveIn(guildId) ? (
		<GuildRolesTabRedesign
			guildId={guildId}
			data-flx="guild.guild-tabs.guild-roles-tab-gate.guild-roles-tab-redesign"
		/>
	) : (
		<GuildRolesTab guildId={guildId} data-flx="guild.guild-tabs.guild-roles-tab-gate.guild-roles-tab" />
	),
);

export default GuildRolesTabGate;

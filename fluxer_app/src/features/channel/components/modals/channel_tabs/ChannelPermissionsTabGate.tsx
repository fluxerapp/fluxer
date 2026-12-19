// SPDX-License-Identifier: AGPL-3.0-or-later

import ChannelPermissionsTab from '@app/features/channel/components/modals/channel_tabs/ChannelPermissionsTab';
import ChannelPermissionsTabRedesign from '@app/features/channel/components/modals/channel_tabs/ChannelPermissionsTabRedesign';
import Channels from '@app/features/channel/state/Channels';
import SelfAssignableRolesRollout from '@app/features/guild/state/SelfAssignableRolesRollout';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const ChannelPermissionsTabGate: React.FC<{channelId: string}> = observer(({channelId}) =>
	SelfAssignableRolesRollout.isActiveIn(Channels.getChannel(channelId)?.guildId) ? (
		<ChannelPermissionsTabRedesign
			channelId={channelId}
			data-flx="channel.channel-tabs.channel-permissions-tab-gate.channel-permissions-tab-redesign"
		/>
	) : (
		<ChannelPermissionsTab
			channelId={channelId}
			data-flx="channel.channel-tabs.channel-permissions-tab-gate.channel-permissions-tab"
		/>
	),
);

export default ChannelPermissionsTabGate;

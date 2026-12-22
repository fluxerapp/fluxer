// SPDX-License-Identifier: AGPL-3.0-or-later

import {getRoleColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import {Message} from '@app/features/channel/components/ChannelMessage';
import {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import {
	PREVIEW_MEMBER_NAME,
	PREVIEW_MESSAGE_TEXT,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import {Message as MessageModel} from '@app/features/messaging/models/MessagingMessage';
import UserSettings from '@app/features/user/state/UserSettings';
import {MessagePreviewContext, MessageStates, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useEffect, useMemo} from 'react';

const PREVIEW_CHANNEL_ID = '1000000000000000070';
const PREVIEW_MESSAGE_ID = '1000000000000000071';
const PREVIEW_AUTHOR_ID = '1000000000000000072';

export const RolePreviewMessage = observer(function RolePreviewMessage({role}: {readonly role: GuildRole}) {
	const {i18n} = useLingui();
	const compact = UserSettings.getMessageDisplayCompact();
	const memberName = i18n._(PREVIEW_MEMBER_NAME);
	const channel = useMemo(
		() =>
			new Channel({
				id: PREVIEW_CHANNEL_ID,
				type: 0,
				name: 'role-preview',
				position: 0,
				parent_id: null,
				topic: null,
				url: null,
				nsfw: false,
				last_message_id: null,
				last_pin_timestamp: null,
				bitrate: null,
				user_limit: null,
				permission_overwrites: [],
			}),
		[],
	);
	useEffect(() => {
		Channels.handleChannelCreate({channel: channel.toJSON()});
		return () => {
			Channels.handleChannelDelete({channel: channel.toJSON()});
		};
	}, [channel]);
	const message = useMemo(
		() =>
			new MessageModel(
				{
					id: PREVIEW_MESSAGE_ID,
					channel_id: PREVIEW_CHANNEL_ID,
					author: {
						id: PREVIEW_AUTHOR_ID,
						username: memberName.toLocaleLowerCase(),
						discriminator: '0000',
						global_name: memberName,
						avatar: null,
						avatar_color: null,
						flags: 0,
					},
					type: MessageTypes.DEFAULT,
					flags: 0,
					pinned: false,
					mention_everyone: false,
					content: i18n._(PREVIEW_MESSAGE_TEXT),
					timestamp: new Date().toISOString(),
					state: MessageStates.SENT,
				},
				{skipUserCache: true},
			),
		[memberName, i18n.locale],
	);
	const previewOverrides = useMemo(
		() => ({
			usernameColor: role.color === 0 ? undefined : getRoleColor(role.color),
			displayName: memberName,
			iconRole: role,
		}),
		[role, memberName],
	);
	return (
		<div
			className={clsx(styles.preview, compact && styles.previewCompact)}
			aria-hidden={true}
			inert={true}
			data-flx="guild.guild-tabs.guild-roles-tab.role-preview-message.preview"
		>
			<Message
				channel={channel}
				message={message}
				compact={compact}
				removeTopSpacing={true}
				previewContext={MessagePreviewContext.SETTINGS}
				previewOverrides={previewOverrides}
				data-flx="guild.guild-tabs.guild-roles-tab.role-preview-message.message"
			/>
		</div>
	);
});

// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelChatLayout} from '@app/features/channel/components/ChannelChatLayout';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import {Messages} from '@app/features/channel/components/ChannelMessages';
import {ChannelTextarea} from '@app/features/channel/components/ChannelTextarea';
import {ChannelHeaderIcon} from '@app/features/channel/components/channel_header_components/ChannelHeaderIcon';
import {GuildChannelChatArea} from '@app/features/channel/components/channel_view/GuildChannelChatArea';
import type {Channel} from '@app/features/channel/models/Channel';
import {getDMDisplayName} from '@app/features/channel/utils/ChannelUtils';
import styles from '@app/features/desktop_tabs/components/SplitConversationPane.module.css';
import {SplitViewMenu} from '@app/features/desktop_tabs/components/SplitViewMenu';
import {exitLocationSplit, openLocationSplitRightAsMain} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import {ThreadComposerArea} from '@app/features/threads/components/ThreadComposerArea';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ArrowsOutSimpleIcon, DotsThreeIcon, XIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const SPLIT_VIEW_OPTIONS_DESCRIPTOR = msg({
	message: 'Split view options',
	comment:
		'Desktop tabs. Button in the header of the right-hand split view pane that opens a menu of split view actions.',
});
const OPEN_AS_MAIN_VIEW_DESCRIPTOR = msg({
	message: 'Open as main view',
	comment:
		'Desktop tabs. Button in the header of the right-hand split view pane that ends split view and shows this conversation full width.',
});
const EXIT_SPLIT_VIEW_DESCRIPTOR = msg({
	message: 'Exit split view',
	comment: 'Desktop tabs. Button in the header of the right-hand split view pane that ends split view.',
});

export function channelTitle(channel: Channel): string {
	return channel.isPrivate() ? getDMDisplayName(channel) : (channel.name ?? '');
}

function composerFor(channel: Channel): React.ReactNode {
	if (channel.isThread()) {
		return <ThreadComposerArea thread={channel} data-flx="desktop-tabs.split-conversation-pane.thread-composer" />;
	}
	if (channel.isPrivate()) {
		return <ChannelTextarea channel={channel} data-flx="desktop-tabs.split-conversation-pane.channel-textarea" />;
	}
	return <GuildChannelChatArea channel={channel} data-flx="desktop-tabs.split-conversation-pane.guild-chat-area" />;
}

interface SplitConversationPaneProps {
	readonly tabId: string;
	readonly channel: Channel;
}

export const SplitConversationPane = observer(function SplitConversationPane({
	tabId,
	channel,
}: SplitConversationPaneProps) {
	const {i18n} = useLingui();
	const openMenu = (event: React.MouseEvent) => {
		ContextMenuCommands.openFromEvent(event, ({onClose}) => (
			<SplitViewMenu
				tabId={tabId}
				withClose={true}
				onClose={onClose}
				data-flx="desktop-tabs.split-conversation-pane.menu"
			/>
		));
	};
	return (
		<>
			<div className={styles.header} data-flx="desktop-tabs.split-conversation-pane.header">
				<ChannelIcon
					channel={channel}
					className={styles.headerIcon}
					data-flx="desktop-tabs.split-conversation-pane.icon"
				/>
				<span className={styles.headerTitle} dir="auto" data-flx="desktop-tabs.split-conversation-pane.title">
					{channelTitle(channel)}
				</span>
				<div className={styles.headerActions} data-flx="desktop-tabs.split-conversation-pane.actions">
					<ChannelHeaderIcon
						icon={ArrowsOutSimpleIcon}
						label={i18n._(OPEN_AS_MAIN_VIEW_DESCRIPTOR)}
						onClick={openLocationSplitRightAsMain}
						data-flx="desktop-tabs.split-conversation-pane.open-as-main"
					/>
					<ChannelHeaderIcon
						icon={DotsThreeIcon}
						iconWeight="bold"
						label={i18n._(SPLIT_VIEW_OPTIONS_DESCRIPTOR)}
						aria-haspopup="menu"
						onClick={openMenu}
						data-flx="desktop-tabs.split-conversation-pane.options"
					/>
					<ChannelHeaderIcon
						icon={XIcon}
						iconWeight="bold"
						label={i18n._(EXIT_SPLIT_VIEW_DESCRIPTOR)}
						keybindAction="tabs_toggle_split"
						onClick={exitLocationSplit}
						data-flx="desktop-tabs.split-conversation-pane.exit"
					/>
				</div>
			</div>
			<div className={styles.content} data-flx="desktop-tabs.split-conversation-pane.content">
				<ChannelChatLayout
					messages={
						<Messages key={channel.id} channel={channel} data-flx="desktop-tabs.split-conversation-pane.messages" />
					}
					textarea={composerFor(channel)}
					jumpSections={false}
					data-flx="desktop-tabs.split-conversation-pane.chat-layout"
				/>
			</div>
		</>
	);
});

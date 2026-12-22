// SPDX-License-Identifier: AGPL-3.0-or-later

import {Messages} from '@app/features/channel/components/ChannelMessages';
import {ChannelSearchResults} from '@app/features/channel/components/ChannelSearchResults';
import {GuildChannelChatArea} from '@app/features/channel/components/channel_view/GuildChannelChatArea';
import {useChannelSearchState} from '@app/features/channel/components/channel_view/useChannelSearchState';
import type {Channel} from '@app/features/channel/models/Channel';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import ThreadPanelWidth from '@app/features/threads/state/ThreadPanelWidth';
import {SidePanelResizeHandle} from '@app/features/ui/resizable_pane/SidePanelResizeHandle';
import {StageChatPanel} from '@app/features/voice/components/stage/StageChatPanel';
import {StageRequestsPanel} from '@app/features/voice/components/stage/StageRequests';
import styles from '@app/features/voice/components/stage/StageSidePanel.module.css';
import type {StagePanelKind} from '@app/features/voice/state/StagePanel';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';

const StageSearchResults = observer(function StageSearchResults({channel}: {channel: Channel}) {
	const {activeSearchQuery, activeSearchSegments, searchRefreshKey, setIsSearchActive} = useChannelSearchState(channel);
	return (
		<ChannelSearchResults
			channel={channel}
			searchQuery={activeSearchQuery}
			searchSegments={activeSearchSegments}
			refreshKey={searchRefreshKey}
			onClose={() => setIsSearchActive(false)}
			data-flx="channel.channel-view.guild-channel-view.stage-channel-search-results"
		/>
	);
});

export const StageSidePanel = observer(function StageSidePanel({
	channel,
	kind,
}: {
	channel: Channel;
	kind: StagePanelKind | 'search';
}) {
	const resizable = kind !== 'requests';
	return (
		<aside
			className={clsx(styles.panel, !resizable && styles.panelFixed)}
			style={resizable ? {width: remFromPx(ThreadPanelWidth.width)} : undefined}
			data-flx="channel.channel-view.guild-channel-view.stage-panel"
		>
			{resizable && (
				<SidePanelResizeHandle
					width={ThreadPanelWidth.width}
					onResize={ThreadPanelWidth.setWidth}
					data-flx="channel.channel-view.guild-channel-view.stage-panel-resize-handle"
				/>
			)}
			{kind === 'search' && (
				<StageSearchResults channel={channel} data-flx="channel.channel-view.guild-channel-view.stage-search-results" />
			)}
			{kind === 'requests' && (
				<StageRequestsPanel channel={channel} data-flx="channel.channel-view.guild-channel-view.stage-requests-panel" />
			)}
			{kind === 'chat' && (
				<StageChatPanel
					channel={channel}
					messages={
						<Messages
							key={channel.id}
							channel={channel}
							data-flx="channel.channel-view.guild-channel-view.stage-messages"
						/>
					}
					textarea={<GuildChannelChatArea channel={channel} data-flx="voice.stage.stage-side-panel.chat-area" />}
					data-flx="channel.channel-view.guild-channel-view.stage-chat-panel"
				/>
			)}
		</aside>
	);
});

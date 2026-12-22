// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelChatLayout} from '@app/features/channel/components/ChannelChatLayout';
import {ChannelPinsButton} from '@app/features/channel/components/channel_header_components/ChannelPinsButton';
import type {Channel} from '@app/features/channel/models/Channel';
import {CLOSE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import requestStyles from '@app/features/voice/components/stage/StageRequests.module.css';
import StagePanel from '@app/features/voice/state/StagePanel';
import {useLingui} from '@lingui/react/macro';
import {ChatCircleIcon, XIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

export const StageChatPanel = observer(function StageChatPanel({
	channel,
	messages,
	textarea,
}: {
	channel: Channel;
	messages: React.ReactNode;
	textarea: React.ReactNode;
}) {
	const {i18n} = useLingui();
	const closeLabel = i18n._(CLOSE_DESCRIPTOR);
	return (
		<section
			className={requestStyles.panel}
			aria-label={channel.name ?? ''}
			data-flx="voice.stage.stage-chat-panel.panel"
		>
			<header className={requestStyles.panelHeader} data-flx="voice.stage.stage-chat-panel.panel-header">
				<h2 className={requestStyles.title} data-flx="voice.stage.stage-chat-panel.title">
					<ChatCircleIcon
						size={remFromPx(20)}
						weight="fill"
						className={requestStyles.titleIcon}
						aria-hidden={true}
						data-flx="voice.stage.stage-chat-panel.title-icon"
					/>
					<span className={requestStyles.titleText} data-flx="voice.stage.stage-chat-panel.title-text">
						{channel.name}
					</span>
				</h2>
				<div className={requestStyles.headerActions} data-flx="voice.stage.stage-chat-panel.header-actions">
					<ChannelPinsButton channel={channel} data-flx="voice.stage.stage-chat-panel.channel-pins-button" />
					<Tooltip text={closeLabel} position="bottom" data-flx="voice.stage.stage-chat-panel.tooltip">
						<button
							type="button"
							className={requestStyles.close}
							aria-label={closeLabel}
							onClick={StagePanel.close}
							data-flx="voice.stage.stage-chat-panel.close"
						>
							<XIcon size={remFromPx(20)} weight="bold" data-flx="voice.stage.stage-chat-panel.x-icon" />
						</button>
					</Tooltip>
				</div>
			</header>
			<div className={requestStyles.chat} data-flx="voice.stage.stage-chat-panel.chat">
				<ChannelChatLayout messages={messages} textarea={textarea} data-flx="voice.stage.stage-chat-panel.layout" />
			</div>
		</section>
	);
});

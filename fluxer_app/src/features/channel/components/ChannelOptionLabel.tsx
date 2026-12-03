// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import styles from '@app/features/channel/components/ChannelOptionLabel.module.css';
import Channels from '@app/features/channel/state/Channels';
import {observer} from 'mobx-react-lite';

export const ChannelOptionLabel = observer(function ChannelOptionLabel({
	channelId,
	label,
}: {
	channelId: string | null;
	label: string;
}) {
	const channel = channelId ? Channels.getChannel(channelId) : undefined;
	return (
		<span className={styles.row} data-flx="channel.channel-option-label.row">
			{channel && (
				<ChannelIcon channel={channel} className={styles.icon} data-flx="channel.channel-option-label.icon" />
			)}
			<span className={styles.label} data-flx="channel.channel-option-label.label">
				{label}
			</span>
		</span>
	);
});

export function renderChannelOption(option: {value: string | null; label: string}) {
	return (
		<ChannelOptionLabel
			channelId={option.value}
			label={option.label}
			data-flx="channel.channel-option-label.render-channel-option.channel-option-label"
		/>
	);
}

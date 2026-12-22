// SPDX-License-Identifier: AGPL-3.0-or-later

import guildStyles from '@app/features/app/components/layout/GuildsLayout.module.css';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {MonitorPlayIcon, VideoCameraIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';

interface VoiceBadgeProps {
	className?: string;
	activity?: VoiceBadgeActivity;
}

export type VoiceBadgeActivity = 'voice' | 'stage' | 'screenshare' | 'video';

function getVoiceBadgeIcon(activity: VoiceBadgeActivity): React.JSX.Element {
	switch (activity) {
		case 'screenshare':
			return (
				<MonitorPlayIcon
					weight="bold"
					className={guildStyles.guildVoiceBadgeIcon}
					data-flx="app.sidebar-nav.voice-badge.get-voice-badge-icon.monitor-play-icon"
				/>
			);
		case 'stage':
			return (
				<ChannelIcon
					channel={{type: ChannelTypes.GUILD_STAGE_VOICE}}
					className={guildStyles.guildVoiceBadgeIcon}
					data-flx="app.sidebar-nav.voice-badge.get-voice-badge-icon.stage-channel-icon"
				/>
			);
		case 'video':
			return (
				<VideoCameraIcon
					weight="fill"
					className={guildStyles.guildVoiceBadgeIcon}
					data-flx="app.sidebar-nav.voice-badge.get-voice-badge-icon.video-camera-icon"
				/>
			);
		default:
			return (
				<ChannelIcon
					channel={{type: ChannelTypes.GUILD_VOICE}}
					className={guildStyles.guildVoiceBadgeIcon}
					data-flx="app.sidebar-nav.voice-badge.get-voice-badge-icon.speaker-high-icon"
				/>
			);
	}
}

export function VoiceBadge({className, activity = 'voice'}: VoiceBadgeProps): React.JSX.Element {
	return (
		<div className={clsx(guildStyles.guildVoiceBadge, className)} data-flx="app.sidebar-nav.voice-badge.div">
			<div className={guildStyles.guildVoiceBadgeInner} data-flx="app.sidebar-nav.voice-badge.div--2">
				{getVoiceBadgeIcon(activity)}
			</div>
		</div>
	);
}

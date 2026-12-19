// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/channel/components/modals/channel_tabs/ChannelPermissionsTabRedesign.module.css';
import {OverwriteLeading} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/OverwriteItemRedesign';
import type {PermissionOverwrite} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/shared';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {CaretRightIcon} from '@app/features/ui/icons/DirectionalIcons';
import type {User} from '@app/features/user/models/User';
import type React from 'react';

interface MobileOverrideRowProps {
	overwrite: PermissionOverwrite;
	name: string;
	summary: string;
	color?: number;
	user: User | null;
	isEveryone: boolean;
	guildId: string;
	onClick: () => void;
	onContextMenu?: (event: React.MouseEvent<HTMLButtonElement>) => void;
}

export const MobileOverrideRowRedesign: React.FC<MobileOverrideRowProps> = ({
	overwrite,
	name,
	summary,
	color,
	user,
	isEveryone,
	guildId,
	onClick,
	onContextMenu,
}) => (
	<button
		type="button"
		className={styles.mobileOverrideItem}
		onClick={onClick}
		onContextMenu={onContextMenu}
		data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-item.mobile-overwrite-select.button"
	>
		<OverwriteLeading
			overwrite={overwrite}
			isEveryone={isEveryone}
			color={color}
			user={user}
			guildId={guildId}
			data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-row.overwrite-leading"
		/>
		<span
			className={styles.overwriteText}
			data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-row.overwrite-text"
		>
			<span
				className={styles.mobileOverrideName}
				data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-name"
			>
				{name}
			</span>
			<span
				className={styles.overwriteSummary}
				data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-row.overwrite-summary"
			>
				{summary}
			</span>
		</span>
		<CaretRightIcon
			className={styles.mobileOverrideChevron}
			size={remFromPx(20)}
			weight="bold"
			data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-chevron"
		/>
	</button>
);

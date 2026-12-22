// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/channel/components/modals/channel_tabs/ChannelPermissionsTabRedesign.module.css';
import * as M from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionMessages';
import type {OverrideDifference} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/OverrideRules';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import {useLingui} from '@lingui/react/macro';
import {CheckCircleIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {useId, useState} from 'react';

interface SyncWithParentBannerProps {
	readonly categoryName: string;
	readonly differences: ReadonlyArray<OverrideDifference>;
	readonly names: ReadonlyMap<string, string>;
	readonly canSync: boolean;
	readonly syncBlockedReason: string | null;
	readonly busy: boolean;
	readonly onSync: () => void;
}

export const SyncWithParentBannerRedesign = observer(function SyncWithParentBannerRedesign({
	categoryName,
	differences,
	names,
	canSync,
	syncBlockedReason,
	busy,
	onSync,
}: SyncWithParentBannerProps) {
	const {i18n} = useLingui();
	const listId = useId();
	const [open, setOpen] = useState(false);
	if (differences.length === 0) {
		return (
			<p
				className={styles.syncedNote}
				role="status"
				data-flx="channel.channel-tabs.channel-permissions-tab.sync-banner"
			>
				<CheckCircleIcon
					weight="fill"
					size={remFromPx(16)}
					aria-hidden={true}
					data-flx="channel.channel-tabs.channel-permissions-tab.sync-with-parent-banner.synced-icon"
				/>
				<span data-flx="channel.channel-tabs.channel-permissions-tab.sync-with-parent-banner.span">
					{i18n._(M.SYNCED, {category: categoryName})}
				</span>
			</p>
		);
	}
	const describe = (difference: OverrideDifference) => {
		const name = names.get(difference.id) ?? difference.id;
		if (difference.kind === 'ONLY_HERE') return i18n._(M.DIFFERENCE_ONLY_HERE, {name});
		if (difference.kind === 'ONLY_IN_CATEGORY') return i18n._(M.DIFFERENCE_ONLY_IN_CATEGORY, {name});
		return i18n._(M.DIFFERENCE_DIFFERENT, {name});
	};
	const summary = i18n._(M.NOT_SYNCED, {category: categoryName, count: differences.length});
	return (
		<WarningAlert
			data-flx="channel.channel-tabs.channel-permissions-tab.sync-banner--2"
			details={
				open ? (
					<ul
						id={listId}
						className={styles.differences}
						data-flx="channel.channel-tabs.channel-permissions-tab.sync-with-parent-banner.differences"
					>
						{differences.map((difference) => (
							<li
								key={difference.id}
								data-flx="channel.channel-tabs.channel-permissions-tab.sync-with-parent-banner.li"
							>
								{describe(difference)}
							</li>
						))}
					</ul>
				) : undefined
			}
			actions={
				<>
					<Button
						variant="secondary"
						small={true}
						aria-expanded={open}
						aria-controls={open ? listId : undefined}
						onClick={() => setOpen((value) => !value)}
						data-flx="channel.channel-tabs.channel-permissions-tab.sync-with-parent-banner.button.set-open"
					>
						{i18n._(open ? M.HIDE_DIFFERENCES : M.SHOW_DIFFERENCES)}
					</Button>
					{canSync && (
						<Button
							variant="secondary"
							small={true}
							disabled={busy || syncBlockedReason != null}
							onClick={onSync}
							data-flx="channel.channel-tabs.channel-permissions-tab.button.sync-with-parent--2"
						>
							{i18n._(M.SYNC_NOW)}
						</Button>
					)}
				</>
			}
		>
			{canSync && syncBlockedReason != null ? `${summary} ${syncBlockedReason}` : summary}
		</WarningAlert>
	);
});

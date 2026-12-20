// SPDX-License-Identifier: AGPL-3.0-or-later

import {AddOverrideSheet, openAddOverrideMenu} from '@app/features/app/components/dialogs/shared/AddOverrideMenu';
import {ADD_OVERRIDE} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionMessages';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {useLingui} from '@lingui/react/macro';
import {PlusIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

interface AddOverrideButtonProps {
	readonly guildId: string;
	readonly existingOverwriteIds: ReadonlySet<string>;
	readonly disabled: boolean;
	readonly onAdd: (id: string, type: 0 | 1) => void;
}

export const AddOverrideButton = observer(function AddOverrideButton({
	guildId,
	existingOverwriteIds,
	disabled,
	onAdd,
}: AddOverrideButtonProps) {
	const {i18n} = useLingui();
	const [sheetOpen, setSheetOpen] = useState(false);
	const title = i18n._(ADD_OVERRIDE);
	const open = (event: React.MouseEvent<HTMLButtonElement>) => {
		if (MobileLayout.enabled) {
			setSheetOpen(true);
			return;
		}
		openAddOverrideMenu(event.currentTarget, {guildId, title, existingOverwriteIds, onSelect: onAdd});
	};
	return (
		<>
			<Button
				variant="secondary"
				disabled={disabled}
				aria-haspopup={MobileLayout.enabled ? 'dialog' : 'menu'}
				leftIcon={
					<PlusIcon
						size={remFromPx(18)}
						weight="bold"
						data-flx="channel.channel-tabs.channel-permissions-tab.add-override-button.plus-icon"
					/>
				}
				onClick={open}
				data-flx="channel.channel-tabs.channel-permissions-tab.add-override-button.button.set-open"
			>
				{title}
			</Button>
			{sheetOpen && (
				<AddOverrideSheet
					guildId={guildId}
					title={title}
					existingOverwriteIds={existingOverwriteIds}
					onSelect={onAdd}
					onClose={() => setSheetOpen(false)}
					data-flx="channel.channel-tabs.channel-permissions-tab.add-override-button.add-override-sheet"
				/>
			)}
		</>
	);
});

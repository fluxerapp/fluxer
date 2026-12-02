// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChangeNicknameIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import {SetLocalNicknameModal} from '@app/features/user/components/modals/SetLocalNicknameModal';
import type {User} from '@app/features/user/models/User';
import {Trans} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback} from 'react';

interface LocalNicknameMenuItemProps {
	guildId: string;
	user: User;
	onClose: () => void;
}

export const LocalNicknameMenuItem: React.FC<LocalNicknameMenuItemProps> = observer(
	({guildId, user, onClose}) => {
		const handleSetNickname = useCallback(() => {
			ModalCommands.pushAfterBottomSheetClose(
				onClose,
				modal(() => (
					<SetLocalNicknameModal
						guildId={guildId}
						user={user}
						data-flx="ui.action-menu.items.local-nickname-menu-item.modal"
					/>
				)),
			);
		}, [guildId, onClose, user]);
		if (!getElectronAPI()?.writeLocalNickname) return null;
		return (
			<MenuItem
				icon={<ChangeNicknameIcon data-flx="ui.action-menu.items.local-nickname-menu-item.icon" />}
				onClick={handleSetNickname}
				data-flx="ui.action-menu.items.local-nickname-menu-item.menu-item"
			>
				<Trans>Set Nickname</Trans>
			</MenuItem>
		);
	},
);


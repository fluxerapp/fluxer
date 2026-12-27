// SPDX-License-Identifier: AGPL-3.0-or-later

import {CheckboxItem} from '@app/features/ui/action_menu/ContextMenu';
import styles from '@app/features/ui/action_menu/items/MenuItems.module.css';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import * as VoiceSettingsCommands from '@app/features/voice/commands/VoiceSettingsCommands';
import {
	SHOW_CALL_AVATARS_DESCRIPTOR,
	SHOW_CONNECTION_ID_DESCRIPTOR,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import type {I18n} from '@lingui/core';
import {UsersIcon} from '@phosphor-icons/react';
import type React from 'react';

export function openVoiceConnectionStatusContextMenu(event: React.MouseEvent<HTMLElement>, i18n: I18n): void {
	event.preventDefault();
	event.stopPropagation();
	ContextMenuCommands.openFromEvent(event, ({onClose}) => (
		<MenuGroup data-flx="voice.voice-connection-status.context-menu.menu-group">
			<CheckboxItem
				icon={
					<UsersIcon
						weight="fill"
						className={styles.icon}
						data-flx="voice.voice-connection-status.context-menu.show-call-avatars-icon"
					/>
				}
				checked={VoiceSettings.showVoiceConnectionAvatarStack}
				onCheckedChange={(checked) => {
					VoiceSettingsCommands.update({showVoiceConnectionAvatarStack: checked});
					onClose();
				}}
				data-flx="voice.voice-connection-status.context-menu.show-call-avatars"
			>
				{i18n._(SHOW_CALL_AVATARS_DESCRIPTOR)}
			</CheckboxItem>
			<CheckboxItem
				checked={VoiceSettings.showVoiceConnectionId}
				onCheckedChange={(checked) => {
					VoiceSettingsCommands.update({showVoiceConnectionId: checked});
					onClose();
				}}
				data-flx="voice.voice-connection-status.context-menu.show-connection-id"
			>
				{i18n._(SHOW_CONNECTION_ID_DESCRIPTOR)}
			</CheckboxItem>
		</MenuGroup>
	));
}

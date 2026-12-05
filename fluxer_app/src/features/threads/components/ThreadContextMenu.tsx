// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import {useThreadMenuData} from '@app/features/threads/hooks/useThreadMenuData';
import {DataMenuRenderer} from '@app/features/ui/action_menu/DataMenuRenderer';
import type {MenuSheetItem} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {observer} from 'mobx-react-lite';

interface ThreadContextMenuProps {
	thread: Channel;
	onClose: () => void;
	leadingItems?: Array<MenuSheetItem>;
}

export const ThreadContextMenu = observer(({thread, onClose, leadingItems}: ThreadContextMenuProps) => {
	const {groups} = useThreadMenuData(thread, {onClose});
	return (
		<DataMenuRenderer
			groups={leadingItems && leadingItems.length > 0 ? [{items: leadingItems}, ...groups] : groups}
			data-flx="threads.thread-context-menu.data-menu-renderer"
		/>
	);
});

// SPDX-License-Identifier: AGPL-3.0-or-later

import AppFont, {AppFontKind} from '@app/features/theme/state/AppFont';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {
	USE_SYSTEM_FONT_DESCRIPTOR,
	USES_YOUR_DEVICE_S_INTERFACE_FONT_INSTEAD_OF_FLUXER_SANS_DESCRIPTOR,
} from '@app/features/user/utils/UserMessageDescriptors';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';

export const AppFontTabContent: React.FC = observer(() => {
	const {i18n} = useLingui();
	return (
		<Switch
			label={i18n._(USE_SYSTEM_FONT_DESCRIPTOR)}
			description={i18n._(USES_YOUR_DEVICE_S_INTERFACE_FONT_INSTEAD_OF_FLUXER_SANS_DESCRIPTOR)}
			value={AppFont.usesSystemFont}
			onChange={(value) => AppFont.setFont(value ? AppFontKind.SYSTEM : AppFontKind.FLUXER_SANS)}
			data-flx="user.appearance-tab.app-font-tab.app-font-tab-content.switch.set-font"
		/>
	);
});

// SPDX-License-Identifier: AGPL-3.0-or-later

import {translateDescriptor} from '@app/features/channel/components/channel_header_components/developer_tools/DeveloperToolsShared';
import {updateOption} from '@app/features/channel/components/channel_header_components/developer_tools/ResetOptions';
import {getToggleGroups, type ToggleGroup} from '@app/features/devtools/components/DeveloperOptionsToggleGroups';
import type {DeveloperOptionsState} from '@app/features/devtools/state/DeveloperOptions';
import DeveloperOptions from '@app/features/devtools/state/DeveloperOptions';
import {CheckboxItem, SubMenu as MenuItemSubmenu} from '@app/features/ui/action_menu/ContextMenu';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const ToggleGroupSubmenu: React.FC<{group: ToggleGroup}> = observer(({group}) => {
	const {i18n} = useLingui();
	return (
		<MenuItemSubmenu
			label={translateDescriptor(i18n, group.title)}
			render={() => (
				<>
					{group.items.map(({key, label, description}) => {
						const translatedLabel = translateDescriptor(i18n, label);
						return (
							<CheckboxItem
								key={String(key)}
								label={translatedLabel}
								checked={Boolean(DeveloperOptions[key])}
								onCheckedChange={(checked) => {
									updateOption(key, checked as DeveloperOptionsState[typeof key]);
									if (key === 'selfHostedModeOverride') {
										window.location.reload();
									}
								}}
								data-flx="channel.channel-header-components.developer-tools-context-menu.toggle-group-submenu.checkbox-item"
							>
								{description ? (
									// biome-ignore lint/a11y/useAriaPropsSupportedByRole: project policy forbids the native title attribute, so aria-label holds the description on the developer-options row
									<span
										aria-label={translateDescriptor(i18n, description)}
										data-flx="channel.channel-header-components.developer-tools-context-menu.toggle-group-submenu.span"
									>
										{translatedLabel}
									</span>
								) : (
									translatedLabel
								)}
							</CheckboxItem>
						);
					})}
				</>
			)}
			data-flx="channel.channel-header-components.developer-tools-context-menu.toggle-group-submenu.menu-item-submenu"
		/>
	);
});
export const GeneralDeveloperOptionsMenu: React.FC = observer(() => {
	const toggleGroups = getToggleGroups();
	return (
		<>
			{toggleGroups.map((group, index) => (
				<ToggleGroupSubmenu
					key={group.title.id ?? index}
					group={group}
					data-flx="channel.channel-header-components.developer-tools-context-menu.general-developer-options-menu.toggle-group-submenu"
				/>
			))}
		</>
	);
});

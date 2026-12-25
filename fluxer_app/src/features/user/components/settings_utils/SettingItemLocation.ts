// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	getAdvancedSettingsCategory,
	getAdvancedSettingsCategorySectionId,
} from '@app/features/user/components/modals/tabs/advanced_settings_tab/AdvancedSettingsCategories';
import {
	getAdvancedSettingSourceSection,
	getAdvancedSettingSourceTab,
} from '@app/features/user/components/modals/tabs/advanced_settings_tab/AdvancedSettingsItemUtils';
import type {UserSettingsSubtabType} from '@app/features/user/components/settings_utils/SettingsConstants';
import type {
	SearchableSettingItem,
	UserSettingsTabType,
} from '@app/features/user/components/settings_utils/SettingsSectionRegistry';

interface SettingItemLocation {
	readonly tabType: UserSettingsTabType;
	readonly sectionId: UserSettingsSubtabType | undefined;
}

export function resolveSettingItemLocation(item: SearchableSettingItem): SettingItemLocation {
	if (item.audience === 'advanced') {
		return {
			tabType: 'advanced_settings',
			sectionId: getAdvancedSettingsCategorySectionId(getAdvancedSettingsCategory(item)) as UserSettingsSubtabType,
		};
	}
	return {tabType: getAdvancedSettingSourceTab(item), sectionId: getAdvancedSettingSourceSection(item)};
}

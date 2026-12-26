// SPDX-License-Identifier: AGPL-3.0-or-later

import {plainLabel} from '@app/features/mods/ModLabels';
import type {SectionDefinition} from '@app/features/user/components/settings_utils/section_registry/SectionRegistryTypes';

export const buildsSections = [
	{
		id: 'builds-current',
		tabType: 'builds',
		label: plainLabel('This build'),
		keywords: ['update', 'version', 'check for updates'],
		isAdvanced: false,
	},
	{
		id: 'builds-list',
		tabType: 'builds',
		label: plainLabel('All builds'),
		keywords: ['switch build', 'versions', 'go back', 'rollback'],
		isAdvanced: false,
	},
	{
		id: 'builds-themes',
		tabType: 'builds',
		label: plainLabel('Shared theme library'),
		keywords: ['shared themes', 'theme library', 'community themes'],
		isAdvanced: false,
	},
	{
		id: 'builds-people',
		tabType: 'builds',
		label: plainLabel('People you follow'),
		keywords: ['github', 'friend', 'fork'],
		isAdvanced: false,
	},
	{
		id: 'builds-publish',
		tabType: 'builds',
		label: plainLabel('Publish your own'),
		keywords: ['publish build', 'github', 'share build'],
		isAdvanced: false,
	},
] as const satisfies ReadonlyArray<SectionDefinition>;

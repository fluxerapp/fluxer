// SPDX-License-Identifier: AGPL-3.0-or-later

import {plainLabel} from '@app/features/mods/ModLabels';
import type {SectionDefinition} from '@app/features/user/components/settings_utils/section_registry/SectionRegistryTypes';

export const modsSections = [
	{
		id: 'mods-library',
		tabType: 'mods',
		label: plainLabel('Your mods'),
		keywords: ['mods', 'import mod', 'plugins', 'skins'],
		isAdvanced: false,
	},
	{
		id: 'mods-music',
		tabType: 'mods',
		label: plainLabel('Music'),
		keywords: ['music', 'ambient', 'soundtrack', 'background music', 'songs'],
		isAdvanced: false,
	},
	{
		id: 'mods-feel',
		tabType: 'mods',
		label: plainLabel('Typing and selection sounds'),
		keywords: ['typing sounds', 'keyboard sounds', 'click sounds', 'hover', 'random pitch'],
		isAdvanced: false,
	},
	{
		id: 'mods-look',
		tabType: 'mods',
		label: plainLabel('Look'),
		keywords: ['wallpaper', 'background', 'accent color', 'scan lines', 'screen effect'],
		isAdvanced: false,
	},
	{
		id: 'mods-activity',
		tabType: 'mods',
		label: plainLabel('Activity status'),
		keywords: ['rich presence', 'game activity', 'now playing', 'status'],
		isAdvanced: false,
	},
	{
		id: 'mods-parts',
		tabType: 'mods',
		label: plainLabel('What mods can change'),
		keywords: ['mods', 'theme', 'ringtone', 'notification sounds'],
		isAdvanced: false,
	},
	{
		id: 'mods-create',
		tabType: 'mods',
		label: plainLabel('Make a mod'),
		keywords: ['create mod', 'edit mod', 'share mod', 'mod.json', 'zip', 'pack'],
		isAdvanced: false,
	},
] as const satisfies ReadonlyArray<SectionDefinition>;

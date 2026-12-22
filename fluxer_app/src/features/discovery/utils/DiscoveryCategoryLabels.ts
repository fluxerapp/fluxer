// SPDX-License-Identifier: AGPL-3.0-or-later

import {DiscoveryCategories, type DiscoveryCategory} from '@fluxer/constants/src/DiscoveryConstants';
import type {DiscoveryCategoryResponse} from '@fluxer/schema/src/domains/guild/GuildDiscoverySchemas';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const ALL_CATEGORIES_DESCRIPTOR = msg({
	message: 'All',
	comment: 'Label for all categories in the Explore tabs and search filters.',
});

export const DISCOVERY_CATEGORY_DESCRIPTORS: Record<DiscoveryCategory, MessageDescriptor> = {
	[DiscoveryCategories.GAMING]: msg({
		message: 'Gaming',
		comment: 'Community category in Explore tabs, search filters and community settings.',
	}),
	[DiscoveryCategories.MUSIC]: msg({
		message: 'Music',
		comment: 'Community category in Explore tabs, search filters and community settings.',
	}),
	[DiscoveryCategories.ENTERTAINMENT]: msg({
		message: 'Entertainment',
		comment: 'Community category in Explore tabs, search filters and community settings.',
	}),
	[DiscoveryCategories.EDUCATION]: msg({
		message: 'Education',
		comment: 'Community category in Explore tabs, search filters and community settings.',
	}),
	[DiscoveryCategories.SCIENCE_AND_TECHNOLOGY]: msg({
		message: 'Science & technology',
		comment: 'Community category in Explore tabs, search filters and community settings.',
	}),
	[DiscoveryCategories.CONTENT_CREATOR]: msg({
		message: 'Streamers, video makers and artists',
		comment:
			'Community category in Explore tabs, search filters and community settings. Communities run by a streamer, video maker or artist for their audience.',
	}),
	[DiscoveryCategories.ANIME_AND_MANGA]: msg({
		message: 'Anime & manga',
		comment: 'Community category in Explore tabs, search filters and community settings.',
	}),
	[DiscoveryCategories.MOVIES_AND_TV]: msg({
		message: 'Movies & TV',
		comment: 'Community category in Explore tabs, search filters and community settings. "TV" is short for television.',
	}),
	[DiscoveryCategories.OTHER]: msg({
		message: 'Other',
		comment: 'Catch-all community category in Explore tabs, search filters and community settings.',
	}),
};

export function getDiscoveryCategoryLabel(i18n: I18n, category: DiscoveryCategoryResponse): string {
	const descriptor = DISCOVERY_CATEGORY_DESCRIPTORS[category.id as DiscoveryCategory];
	return descriptor ? i18n._(descriptor) : category.name;
}

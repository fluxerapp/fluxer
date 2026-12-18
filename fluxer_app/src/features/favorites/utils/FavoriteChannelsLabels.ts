// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	ADD_TO_FAVORITE_CHANNELS_DESCRIPTOR,
	FAVORITE_CHANNELS_DESCRIPTOR,
	REMOVE_FROM_FAVORITE_CHANNELS_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import type {MessageDescriptor} from '@lingui/core';

export function favoriteChannelsDescriptor(): MessageDescriptor {
	return FAVORITE_CHANNELS_DESCRIPTOR;
}

export function addToFavoriteChannelsDescriptor(): MessageDescriptor {
	return ADD_TO_FAVORITE_CHANNELS_DESCRIPTOR;
}

export function removeFromFavoriteChannelsDescriptor(): MessageDescriptor {
	return REMOVE_FROM_FAVORITE_CHANNELS_DESCRIPTOR;
}

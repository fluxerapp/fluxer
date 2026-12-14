// SPDX-License-Identifier: AGPL-3.0-or-later

import FavoritesRollout from '@app/features/favorites/state/FavoritesRollout';
import {
	ADD_TO_FAVORITE_CHANNELS_DESCRIPTOR,
	ADD_TO_FAVORITES_DESCRIPTOR,
	FAVORITE_CHANNELS_DESCRIPTOR,
	FAVORITES_DESCRIPTOR,
	REMOVE_FROM_FAVORITE_CHANNELS_DESCRIPTOR,
	REMOVE_FROM_FAVORITES_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import type {MessageDescriptor} from '@lingui/core';

export function favoriteChannelsDescriptor(): MessageDescriptor {
	return FavoritesRollout.enabled ? FAVORITE_CHANNELS_DESCRIPTOR : FAVORITES_DESCRIPTOR;
}

export function addToFavoriteChannelsDescriptor(): MessageDescriptor {
	return FavoritesRollout.enabled ? ADD_TO_FAVORITE_CHANNELS_DESCRIPTOR : ADD_TO_FAVORITES_DESCRIPTOR;
}

export function removeFromFavoriteChannelsDescriptor(): MessageDescriptor {
	return FavoritesRollout.enabled ? REMOVE_FROM_FAVORITE_CHANNELS_DESCRIPTOR : REMOVE_FROM_FAVORITES_DESCRIPTOR;
}

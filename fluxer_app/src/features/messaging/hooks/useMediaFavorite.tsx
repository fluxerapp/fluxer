// SPDX-License-Identifier: AGPL-3.0-or-later

import {useFavoriteToggle} from '@app/features/favorites/hooks/useFavoriteToggle';
import {mediaFavoriteTarget} from '@app/features/favorites/utils/FavoriteTargets';
import type {FavoriteKind} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import {useLingui} from '@lingui/react/macro';
import {useCallback, useMemo} from 'react';

interface UseMediaFavoriteParams {
	channelId?: string;
	messageId?: string;
	attachmentId?: string;
	embedIndex?: number;
	defaultName?: string;
	defaultAltText?: string;
	contentHash?: string | null;
	isGifv?: boolean;
	gifSlug?: string | null;
	gifProvider?: string | null;
	embedURL?: string;
	proxyURL?: string;
	naturalWidth?: number;
	naturalHeight?: number;
	favoriteKind?: FavoriteKind;
	favoriteSrc?: string;
	favoriteProxySrc?: string;
}

interface UseMediaFavoriteReturn {
	isFavorited: boolean;
	toggleFavorite: (e?: React.MouseEvent) => Promise<void>;
	canFavorite: boolean;
}

export function useMediaFavorite({
	channelId,
	messageId,
	attachmentId,
	embedIndex,
	defaultName,
	defaultAltText,
	contentHash,
	isGifv,
	gifSlug,
	gifProvider,
	embedURL,
	proxyURL,
	naturalWidth,
	naturalHeight,
	favoriteKind = 'image',
	favoriteSrc,
	favoriteProxySrc,
}: UseMediaFavoriteParams): UseMediaFavoriteReturn {
	const {i18n} = useLingui();
	const favoriteTarget = useMemo(
		() =>
			mediaFavoriteTarget(i18n, {
				channelId,
				messageId,
				attachmentId,
				embedIndex,
				kind: favoriteKind,
				isGifv: Boolean(isGifv),
				url: embedURL ?? favoriteSrc,
				proxyUrl: proxyURL ?? favoriteProxySrc,
				width: naturalWidth,
				height: naturalHeight,
				defaultName,
				altText: defaultAltText,
				provider: gifProvider,
				slug: gifSlug,
				contentHash,
			}),
		[
			channelId,
			messageId,
			attachmentId,
			embedIndex,
			isGifv,
			favoriteKind,
			embedURL,
			favoriteSrc,
			proxyURL,
			favoriteProxySrc,
			naturalWidth,
			naturalHeight,
			defaultName,
			defaultAltText,
			gifProvider,
			gifSlug,
			contentHash,
			i18n,
		],
	);
	const {toggle: toggleFavoriteItem, isFavorited} = useFavoriteToggle(favoriteTarget);
	const canFavorite = favoriteTarget !== null;
	const toggleFavorite = useCallback(
		async (e?: React.MouseEvent) => {
			e?.stopPropagation();
			if (!canFavorite) return;
			toggleFavoriteItem();
		},
		[canFavorite, toggleFavoriteItem],
	);
	return {
		isFavorited,
		toggleFavorite,
		canFavorite,
	};
}

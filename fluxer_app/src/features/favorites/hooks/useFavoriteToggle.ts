// SPDX-License-Identifier: AGPL-3.0-or-later

import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import FavoriteItems from '@app/features/favorites/state/FavoriteItems';
import {type FavoriteTarget, favoriteTargetKeys} from '@app/features/favorites/utils/FavoriteTargets';
import {useLingui} from '@lingui/react/macro';
import {reaction} from 'mobx';
import {useCallback, useMemo, useSyncExternalStore} from 'react';

interface FavoriteToggle {
	isFavorited: boolean;
	toggle: (event?: {stopPropagation: () => void}) => void;
}

export function useFavoriteToggle(target: FavoriteTarget | null): FavoriteToggle {
	const {i18n} = useLingui();
	const keys = useMemo(() => (target ? favoriteTargetKeys(target) : []), [target]);
	const subscribe = useCallback(
		(listener: () => void) => reaction(() => FavoriteItems.findByKeys(keys)?.wire ?? null, listener),
		[keys],
	);
	const wire = useSyncExternalStore(subscribe, () => FavoriteItems.findByKeys(keys)?.wire ?? null);
	const isFavorited = wire !== null;
	const toggle = useCallback(
		(event?: {stopPropagation: () => void}) => {
			event?.stopPropagation();
			if (!target) return;
			const current = FavoriteItems.findByKeys(favoriteTargetKeys(target));
			if (current) void FavoriteItemCommands.unfavorite(i18n, current);
			else void FavoriteItemCommands.favorite(i18n, target);
		},
		[target, i18n],
	);
	return useMemo(() => ({isFavorited, toggle}), [isFavorited, toggle]);
}

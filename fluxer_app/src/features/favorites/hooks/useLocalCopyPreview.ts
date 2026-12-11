// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import FavoritesCopies from '@app/features/favorites/state/FavoritesCopies';
import {useEffect, useState} from 'react';

export function useLocalCopyPreview(item: FavoriteItem): string | null {
	const wanted = FavoritesCopies.canRestore(item) && item.contentType.startsWith('image/');
	const [preview, setPreview] = useState<string | null>(null);
	useEffect(() => {
		if (!wanted) {
			setPreview(null);
			return;
		}
		let cancelled = false;
		void FavoritesCopies.previewUrl(item.id).then((url) => {
			if (!cancelled) setPreview(url);
		});
		return () => {
			cancelled = true;
		};
	}, [wanted, item.id]);
	return wanted ? preview : null;
}

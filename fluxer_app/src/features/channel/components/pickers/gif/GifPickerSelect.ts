// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import type {FavoriteAwareGif} from '@app/features/channel/components/pickers/gif/GifPickerTypes';
import type {Gif} from '@app/features/expressions/commands/GifCommands';
import * as GifCommands from '@app/features/expressions/commands/GifCommands';
import * as GifSlugUtils from '@app/features/expressions/utils/GifSlugUtils';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import FavoriteItems from '@app/features/favorites/state/FavoriteItems';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';

interface GifPickerSelectOptions {
	searchTerm: string;
	shiftKey: boolean;
	autoSend: boolean;
	selectGif?: (gif: Gif) => void;
	onClose?: () => void;
}

export function selectGifPickerGif(gif: FavoriteAwareGif, options: GifPickerSelectOptions): void {
	const {searchTerm, shiftKey, autoSend, selectGif, onClose} = options;
	const provider = RuntimeConfig.gifProvider;
	if (selectGif) {
		const shareId = GifSlugUtils.resolveShareId(provider, gif);
		if (shareId) GifCommands.registerShare(shareId, searchTerm);
		selectGif(gif);
		onClose?.();
		return;
	}
	const lookup = gif.favoriteGifLookup;
	const favoriteItem = lookup?.itemId ? FavoriteItems.get(lookup.itemId) : null;
	if (favoriteItem) {
		FavoriteItemCommands.send(favoriteItem, {shiftKey, autoSend, onClose});
		return;
	}
	if (lookup) {
		ComponentBus.dispatch('GIF_SELECT', {gif, autoSend: autoSend && !shiftKey});
		if (!shiftKey) onClose?.();
		return;
	}
	const shareId = GifSlugUtils.resolveShareId(provider, gif);
	if (!shareId) return;
	GifCommands.registerShare(shareId, searchTerm);
	const shareUrl = GifSlugUtils.resolveShareUrl(provider, {url: gif.url, slug: shareId});
	ComponentBus.dispatch('GIF_SELECT', {
		gif: {...gif, id: shareId, url: shareUrl},
		autoSend: autoSend && !shiftKey,
	});
	if (!shiftKey) onClose?.();
}

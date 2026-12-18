// SPDX-License-Identifier: AGPL-3.0-or-later

import {useAnimatedMediaVideoPlayback} from '@app/features/app/hooks/useAnimatedMediaPlayback';
import {useShouldAnimate} from '@app/features/app/hooks/useShouldAnimate';
import styles from '@app/features/channel/components/AutocompleteEmoji.module.css';
import {
	favoriteTileSrc,
	freshUrl,
	isGifPreview,
	KindGlyph,
	previewOf,
} from '@app/features/favorites/components/FavoriteDisplay';
import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import {useApiAttachmentPlaybackSrc, useApiAttachmentSrc} from '@app/features/messaging/hooks/useApiAttachmentSources';
import {observer} from 'mobx-react-lite';
import {useRef} from 'react';

const AUTOCOMPLETE_THUMB_PX = 32;

const AutocompleteMemeVideo = ({src}: {src: string}) => {
	const videoRef = useRef<HTMLVideoElement>(null);
	const playbackAllowed = useAnimatedMediaVideoPlayback(videoRef);
	const playbackSrc = useApiAttachmentPlaybackSrc(src || undefined);
	return (
		<video
			ref={videoRef}
			className={styles.memeVideo}
			muted
			autoPlay={playbackAllowed}
			loop
			playsInline
			preload="auto"
			src={playbackSrc}
			data-flx="channel.autocomplete-meme-preview.meme-video"
		/>
	);
};

const AutocompleteFavoritePreview = observer(({item}: {item: FavoriteItem}) => {
	const preview = previewOf(item, AUTOCOMPLETE_THUMB_PX);
	const isAudio = item.kind === 'audio';
	const motionAllowed = useShouldAnimate({
		kind: 'gif',
		isAnimated: !isAudio && (preview.isVideo || isGifPreview(item, preview)),
	});
	const hasPreview = !isAudio && !item.isUnavailable && (item.kind !== 'link' || item.proxyUrl !== null);
	const playVideo = hasPreview && preview.isVideo && motionAllowed;
	const imageSrc = hasPreview && !playVideo ? favoriteTileSrc(item, AUTOCOMPLETE_THUMB_PX, motionAllowed) : '';
	const imageDisplaySrc = useApiAttachmentSrc(imageSrc, imageSrc.length > 0);
	if (playVideo) {
		return (
			<AutocompleteMemeVideo src={freshUrl(preview.src)} data-flx="channel.autocomplete-meme-preview.favorite-video" />
		);
	}
	if (!imageSrc) {
		return (
			<div className={styles.audioIconWrapper} data-flx="channel.autocomplete-meme-preview.favorite-glyph-wrapper">
				<KindGlyph
					item={item}
					className={styles.audioIcon}
					data-flx="channel.autocomplete-meme-preview.favorite-glyph"
				/>
			</div>
		);
	}
	return (
		<img
			draggable={false}
			className={styles.memeIcon}
			src={imageDisplaySrc || undefined}
			alt={item.name}
			aria-hidden={true}
			data-flx="channel.autocomplete-meme-preview.favorite-icon"
		/>
	);
});

export const AutocompleteMemePreview = observer(({meme}: {meme: FavoriteItem}) => (
	<AutocompleteFavoritePreview item={meme} data-flx="channel.autocomplete-meme-preview.favorite" />
));

// SPDX-License-Identifier: AGPL-3.0-or-later

import {useAnimatedMediaVideoPlayback} from '@app/features/app/hooks/useAnimatedMediaPlayback';
import {useShouldAnimate} from '@app/features/app/hooks/useShouldAnimate';
import styles from '@app/features/channel/components/AutocompleteEmoji.module.css';
import {PickerThumbnail} from '@app/features/channel/components/pickers/shared/PickerThumbnail';
import {
	favoriteTileSrc,
	freshUrl,
	isGifPreview,
	KindGlyph,
	previewOf,
} from '@app/features/favorites/components/FavoriteDisplay';
import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import {useApiAttachmentPlaybackSrc} from '@app/features/messaging/hooks/useApiAttachmentSources';
import {useVideoRecovery} from '@app/features/messaging/hooks/useVideoRecovery';
import {observer} from 'mobx-react-lite';
import {type CSSProperties, type ReactNode, useRef, useState} from 'react';

const HIDDEN_STYLE: CSSProperties = {visibility: 'hidden'};
const AUTOCOMPLETE_ANIMATED_PX = 32;

interface AnimatedLayerProps {
	src: string;
	'data-flx': string;
}

const AutocompleteMemeVideo = ({src, 'data-flx': flx}: AnimatedLayerProps) => {
	const videoRef = useRef<HTMLVideoElement>(null);
	const playbackAllowed = useAnimatedMediaVideoPlayback(videoRef);
	const playbackSrc = useApiAttachmentPlaybackSrc(src || undefined);
	const [readySrc, setReadySrc] = useState<string | null>(null);
	const {attempt, onError, onLoaded} = useVideoRecovery(playbackSrc ?? '', videoRef);
	return (
		<video
			key={attempt}
			ref={videoRef}
			className={styles.memeAnimated}
			style={readySrc === playbackSrc ? undefined : HIDDEN_STYLE}
			muted
			autoPlay={playbackAllowed}
			loop
			playsInline
			preload="auto"
			src={playbackSrc}
			onLoadedData={() => {
				setReadySrc(playbackSrc ?? null);
				onLoaded();
			}}
			onError={onError}
			data-flx={flx}
		/>
	);
};

const AutocompleteMemeAnimatedImage = ({src, 'data-flx': flx}: AnimatedLayerProps) => {
	const [readySrc, setReadySrc] = useState<string | null>(null);
	return (
		<img
			draggable={false}
			className={styles.memeAnimated}
			style={readySrc === src ? undefined : HIDDEN_STYLE}
			src={src}
			alt=""
			aria-hidden={true}
			onLoad={() => setReadySrc(src)}
			data-flx={flx}
		/>
	);
};

const AutocompleteFavoritePreview = observer(({item, isInteracting}: {item: FavoriteItem; isInteracting: boolean}) => {
	const preview = previewOf(item);
	const isAudio = item.kind === 'audio';
	const isGifImage = isGifPreview(item, preview);
	const motionAllowed = useShouldAnimate({
		kind: 'gif',
		isAnimated: !isAudio && (preview.isVideo || isGifImage),
		isHovering: isInteracting,
	});
	const hasPreview = !isAudio && !item.isUnavailable && (item.kind !== 'link' || item.proxyUrl !== null);
	const stillSrc = hasPreview ? favoriteTileSrc(item, false) : '';
	const glyph = (
		<div className={styles.audioIconWrapper} data-flx="channel.autocomplete-meme-preview.favorite-glyph-wrapper">
			<KindGlyph item={item} className={styles.audioIcon} data-flx="channel.autocomplete-meme-preview.favorite-glyph" />
		</div>
	);
	let animated: ReactNode = null;
	if (hasPreview && motionAllowed && preview.isVideo && isInteracting) {
		animated = (
			<AutocompleteMemeVideo src={freshUrl(preview.src)} data-flx="channel.autocomplete-meme-preview.favorite-video" />
		);
	} else if (hasPreview && motionAllowed && isGifImage) {
		animated = (
			<AutocompleteMemeAnimatedImage
				src={favoriteTileSrc(item, true, AUTOCOMPLETE_ANIMATED_PX)}
				data-flx="channel.autocomplete-meme-preview.favorite-animated"
			/>
		);
	}
	return (
		<>
			{stillSrc ? (
				<PickerThumbnail
					draggable={false}
					className={styles.memeIcon}
					src={stillSrc}
					alt={item.name}
					aria-hidden={true}
					placeholder={item.placeholder}
					fallback={glyph}
					data-flx="channel.autocomplete-meme-preview.favorite-icon"
				/>
			) : (
				glyph
			)}
			{animated}
		</>
	);
});

export const AutocompleteMemePreview = observer(
	({meme, isInteracting}: {meme: FavoriteItem; isInteracting: boolean}) => (
		<AutocompleteFavoritePreview
			item={meme}
			isInteracting={isInteracting}
			data-flx="channel.autocomplete-meme-preview.favorite"
		/>
	),
);

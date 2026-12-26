// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ScreenEffect} from '@app/features/mods/ModTypes';
import styles from '@app/features/mods/ModVisuals.module.css';
import Mods from '@app/features/mods/state/Mods';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useRef, useState} from 'react';

const GRAIN_SVG = `<svg xmlns="http://www.w3.org/2000/svg" width="160" height="160"><filter id="n"><feTurbulence type="fractalNoise" baseFrequency=".9" numOctaves="2" stitchTiles="stitch"/><feColorMatrix values="0 0 0 0 1 0 0 0 0 1 0 0 0 0 1 0 0 0 1.4 -.55"/></filter><rect width="160" height="160" filter="url(#n)"/></svg>`;
const GRAIN_IMAGE = `url("data:image/svg+xml,${encodeURIComponent(GRAIN_SVG)}")`;
const EFFECT_CLASSES: Partial<Record<ScreenEffect, string>> = {
	scanlines: styles.scanlines,
	vignette: styles.vignette,
};

function useObjectUrl(blob: Blob | null): string | null {
	const [url, setUrl] = useState<string | null>(null);
	useEffect(() => {
		if (!blob) {
			setUrl(null);
			return;
		}
		const next = URL.createObjectURL(blob);
		setUrl(next);
		return () => URL.revokeObjectURL(next);
	}, [blob]);
	return url;
}

const WallpaperVideo: React.FC<{src: string; blur: string | undefined}> = ({src, blur}) => {
	const ref = useRef<HTMLVideoElement>(null);
	useEffect(() => {
		const sync = () => {
			const video = ref.current;
			if (!video) return;
			const calm = document.documentElement.classList.contains('reduced-motion');
			if (document.hasFocus() && !calm) void video.play().catch(() => {});
			else video.pause();
		};
		sync();
		window.addEventListener('focus', sync);
		window.addEventListener('blur', sync);
		return () => {
			window.removeEventListener('focus', sync);
			window.removeEventListener('blur', sync);
		};
	}, []);
	return (
		<video
			ref={ref}
			className={styles.wallpaperMedia}
			src={src}
			style={{filter: blur}}
			muted
			loop
			playsInline
			disablePictureInPicture
			data-flx="mods.mod-visuals.wallpaper-video"
		/>
	);
};

export const ModWallpaper: React.FC = observer(() => {
	const {wallpaper, settings} = Mods;
	const url = useObjectUrl(wallpaper);
	if (!wallpaper || !url) return null;
	const blur = settings.wallpaperBlur > 0 ? `blur(${settings.wallpaperBlur}px)` : undefined;
	return (
		<div className={styles.wallpaper} aria-hidden data-flx="mods.mod-visuals.wallpaper">
			{wallpaper.type.startsWith('video/') ? (
				<WallpaperVideo key={url} src={url} blur={blur} data-flx="mods.mod-visuals.wallpaper-video--2" />
			) : (
				<img
					className={styles.wallpaperMedia}
					src={url}
					alt=""
					style={{filter: blur}}
					data-flx="mods.mod-visuals.wallpaper-image"
				/>
			)}
			<div
				className={styles.wallpaperDim}
				style={{opacity: settings.wallpaperDim / 100}}
				data-flx="mods.mod-visuals.wallpaper-dim"
			/>
		</div>
	);
});

export const ModScreenEffect: React.FC = observer(() => {
	const {screenEffect} = Mods.settings;
	if (screenEffect === 'none') return null;
	return (
		<div
			className={clsx(styles.effect, EFFECT_CLASSES[screenEffect])}
			aria-hidden
			data-overlay-pass-through="true"
			data-flx="mods.mod-visuals.effect"
		>
			{screenEffect === 'grain' ? (
				<div
					className={styles.grainLayer}
					style={{backgroundImage: GRAIN_IMAGE}}
					data-flx="mods.mod-visuals.grain-layer"
				/>
			) : null}
		</div>
	);
});

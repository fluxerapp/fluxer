// SPDX-License-Identifier: AGPL-3.0-or-later

import {useMergeRefs} from '@app/features/app/hooks/useMergeRefs';
import {
	awaitImage,
	hasFailedImage,
	hasImage,
	rememberImage,
	reportImageError,
} from '@app/features/messaging/utils/ImageCacheUtils';
import {
	forwardRef,
	type HTMLAttributes,
	type ImgHTMLAttributes,
	useEffect,
	useLayoutEffect,
	useRef,
	useState,
} from 'react';

type RecoveringImageProps = ImgHTMLAttributes<HTMLImageElement> & {src: string; alt: string};

type EmojiImageProps = HTMLAttributes<HTMLElement> & {
	src: string;
	alt: string;
	text: string;
	textClassName?: string;
	loading?: ImgHTMLAttributes<HTMLImageElement>['loading'];
	'data-flx': string;
};

function markLoading(image: HTMLImageElement, loading: boolean): void {
	image.style.opacity = loading ? '0' : '';
	image.toggleAttribute('data-loading', loading);
}

export function useImageReady(src: string): boolean {
	const [readySrc, setReadySrc] = useState<string | null>(null);
	const ready = readySrc === src || hasImage(src);
	useEffect(() => {
		if (ready) return;
		return awaitImage(src, () => setReadySrc(src));
	}, [ready, src]);
	return ready;
}

export const EmojiImage = forwardRef<HTMLElement, EmojiImageProps>(function EmojiImage(
	{src, alt, text, className, textClassName, loading, draggable, 'aria-label': ariaLabel, 'data-flx': flx, ...props},
	ref,
) {
	const textRef = useRef<HTMLElement>(null);
	const elementRef = useMergeRefs<HTMLElement>([textRef, ref]);
	const [failedSrc, setFailedSrc] = useState<string | null>(() => (hasFailedImage(src) ? src : null));
	const failed = failedSrc === src;
	useEffect(() => {
		if (!failed) return;
		return awaitImage(src, () => setFailedSrc(null), {element: () => textRef.current});
	}, [failed, src]);
	if (failed) {
		return (
			<span
				ref={elementRef}
				role="img"
				aria-label={ariaLabel ?? alt}
				className={textClassName}
				{...props}
				data-flx={flx}
			>
				{text}
			</span>
		);
	}
	return (
		<RecoveringImage
			{...props}
			ref={elementRef}
			data-flx={flx}
			src={src}
			alt={alt}
			aria-label={ariaLabel}
			className={className}
			loading={loading}
			draggable={draggable}
			onError={() => setFailedSrc(src)}
		/>
	);
});

export const RecoveringImage = forwardRef<HTMLImageElement, RecoveringImageProps>(function RecoveringImage(
	{src, alt, onLoad, onError, ...props},
	ref,
) {
	const imageRef = useRef<HTMLImageElement>(null);
	const mergedRef = useMergeRefs<HTMLImageElement>([imageRef, ref]);
	const [failedSrc, setFailedSrc] = useState<string | null>(() => (hasFailedImage(src) ? src : null));
	const [attempt, setAttempt] = useState(0);
	const failed = failedSrc === src;
	useLayoutEffect(() => {
		const image = imageRef.current;
		if (image != null) markLoading(image, failed || !image.complete);
	}, [src, attempt, failed]);
	useEffect(() => {
		if (!failed) return;
		return awaitImage(
			src,
			() => {
				setFailedSrc(null);
				setAttempt((value) => value + 1);
			},
			{element: () => imageRef.current?.parentElement ?? null},
		);
	}, [failed, src]);
	return (
		<img
			key={attempt}
			ref={mergedRef}
			data-flx="ui.recovering-image.img"
			{...props}
			src={failed ? undefined : src}
			alt={alt}
			onLoad={(event) => {
				markLoading(event.currentTarget, false);
				rememberImage(src, event.currentTarget);
				onLoad?.(event);
			}}
			onError={(event) => {
				markLoading(event.currentTarget, true);
				reportImageError(src);
				setFailedSrc(src);
				onError?.(event);
			}}
		/>
	);
});

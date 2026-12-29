// SPDX-License-Identifier: AGPL-3.0-or-later

import {safePause, safePlay} from '@app/features/channel/components/GifVideoPool';
import {useApiAttachmentPlaybackSrc, useApiAttachmentSrc} from '@app/features/messaging/hooks/useApiAttachmentSources';
import AttachmentUrlRefresher from '@app/features/messaging/state/AttachmentUrlRefresher';
import {
	claimFreshRound,
	forgetFreshRounds,
	isOnScreen,
	onRecoveryWake,
} from '@app/features/messaging/utils/ImageCacheUtils';
import {MEDIA_RETRY_FRESH_ROUND_FAILURES, mediaRetryDelayMs} from '@app/features/messaging/utils/MediaRetryConstants';
import {observeIntersection} from '@app/features/platform/utils/SharedIntersectionObserver';
import {useEffect, useRef} from 'react';

const HAVE_METADATA_READY_STATE = 1;
const SCROLL_SETTLE_MS = 120;

interface GifVideoPoolLike {
	takeElement: () => HTMLVideoElement;
	registerActive: (video: HTMLVideoElement) => void;
	unregisterActive: (video: HTMLVideoElement) => void;
	returnElement: (video: HTMLVideoElement) => void;
	isGloballyPaused?: () => boolean;
}

interface PlaybackIntent {
	autoPlay: boolean;
	playbackStartTime: number | null;
}

let lastScrollAt = Number.NEGATIVE_INFINITY;
const trackedDocuments = new WeakSet<Document>();

function trackScrolling(ownerDocument: Document): void {
	if (trackedDocuments.has(ownerDocument)) return;
	trackedDocuments.add(ownerDocument);
	ownerDocument.addEventListener(
		'scroll',
		() => {
			lastScrollAt = performance.now();
		},
		{capture: true, passive: true},
	);
}

function untilScrollSettles(): number {
	return Math.max(0, lastScrollAt + SCROLL_SETTLE_MS - performance.now());
}

function startPlayback(
	video: HTMLVideoElement,
	{autoPlay, playbackStartTime}: PlaybackIntent,
	videoPool: GifVideoPoolLike,
): (() => void) | undefined {
	const globallyPaused = videoPool.isGloballyPaused?.() ?? false;
	video.autoplay = autoPlay && playbackStartTime === null && !globallyPaused;
	if (globallyPaused) return;
	if (!autoPlay) {
		safePause(video);
		return;
	}
	const seekTarget = playbackStartTime !== null && playbackStartTime > 0 ? playbackStartTime : null;
	const playFromStartTime = () => {
		if (seekTarget !== null) {
			const duration = Number.isFinite(video.duration) && video.duration > 0 ? video.duration : null;
			const target = duration === null ? seekTarget : Math.min(seekTarget, Math.max(0, duration - 0.05));
			try {
				video.currentTime = target;
			} catch {}
		}
		void safePlay(video);
	};
	if (seekTarget !== null && video.readyState < HAVE_METADATA_READY_STATE) {
		video.addEventListener('loadedmetadata', playFromStartTime, {once: true});
		return () => video.removeEventListener('loadedmetadata', playFromStartTime);
	}
	playFromStartTime();
	return;
}

export function usePooledVideo({
	src,
	containerRef,
	videoPool,
	autoPlay,
	enabled = true,
	preload,
	playbackStartTime = null,
	wholeFile = false,
}: {
	src: string | null | undefined;
	containerRef: React.RefObject<HTMLDivElement | null>;
	videoPool: GifVideoPoolLike;
	autoPlay: boolean;
	enabled?: boolean;
	preload?: HTMLVideoElement['preload'];
	playbackStartTime?: number | null;
	wholeFile?: boolean;
}) {
	const videoRef = useRef<HTMLVideoElement | null>(null);
	const intentRef = useRef<PlaybackIntent>({autoPlay, playbackStartTime});
	intentRef.current = {autoPlay, playbackStartTime};
	const stopPlaybackRef = useRef<(() => void) | undefined>(undefined);
	const effectivePreload = preload ?? (autoPlay ? 'auto' : 'metadata');
	const requestedSrc = enabled && src ? src : undefined;
	const streamedSrc = useApiAttachmentPlaybackSrc(wholeFile ? undefined : requestedSrc);
	const wholeFileSrc = useApiAttachmentSrc(
		wholeFile ? (requestedSrc ?? '') : '',
		wholeFile && requestedSrc !== undefined,
	);
	const playbackSrc = wholeFile ? requestedSrc && wholeFileSrc : streamedSrc;
	useEffect(() => {
		if (!enabled) return;
		if (!src || !playbackSrc) return;
		const container = containerRef.current;
		if (!container) return;
		let video: HTMLVideoElement | null = null;
		let attachTimer = 0;
		let retryTimer = 0;
		let stopWake: (() => void) | null = null;
		let failures = 0;
		const clearRetry = () => {
			window.clearTimeout(retryTimer);
			retryTimer = 0;
			stopWake?.();
			stopWake = null;
		};
		const retry = () => {
			clearRetry();
			if (!video) return;
			releaseElement();
			attach();
		};
		const onVideoError = () => {
			if (retryTimer !== 0 || stopWake != null) return;
			failures += 1;
			void AttachmentUrlRefresher.refresh(src, {force: failures > 1});
			const delay = mediaRetryDelayMs(failures);
			stopWake = onRecoveryWake((fresh) => {
				if (fresh && isOnScreen(container) && claimFreshRound(src)) {
					failures = Math.min(failures, MEDIA_RETRY_FRESH_ROUND_FAILURES);
					retry();
				} else if (!fresh && delay !== null) retry();
			});
			if (delay !== null) retryTimer = window.setTimeout(retry, delay);
		};
		const reveal = () => {
			failures = 0;
			forgetFreshRounds(src);
			if (video) video.style.visibility = '';
		};
		const stopPlayback = () => {
			stopPlaybackRef.current?.();
			stopPlaybackRef.current = undefined;
		};
		const attach = () => {
			attachTimer = 0;
			const wait = untilScrollSettles();
			if (wait > 0) {
				attachTimer = window.setTimeout(attach, wait);
				return;
			}
			const element = videoPool.takeElement();
			video = element;
			videoRef.current = element;
			element.autoplay = false;
			element.preload = effectivePreload;
			element.addEventListener('error', onVideoError);
			element.style.visibility = 'hidden';
			element.addEventListener('loadeddata', reveal);
			element.src = playbackSrc;
			container.appendChild(element);
			videoPool.registerActive(element);
			stopPlayback();
			stopPlaybackRef.current = startPlayback(element, intentRef.current, videoPool);
		};
		const releaseElement = () => {
			const element = video;
			if (!element) return;
			video = null;
			stopPlayback();
			element.removeEventListener('error', onVideoError);
			element.removeEventListener('loadeddata', reveal);
			element.style.visibility = '';
			videoPool.unregisterActive(element);
			videoPool.returnElement(element);
			if (videoRef.current === element) videoRef.current = null;
		};
		const detach = () => {
			window.clearTimeout(attachTimer);
			attachTimer = 0;
			clearRetry();
			releaseElement();
		};
		if (typeof IntersectionObserver === 'undefined') {
			attach();
			return detach;
		}
		trackScrolling(container.ownerDocument);
		const stopObserving = observeIntersection(container, (entry) => {
			if (!entry.isIntersecting) detach();
			else if (!video && attachTimer === 0) attach();
		});
		return () => {
			stopObserving();
			detach();
		};
	}, [src, playbackSrc, enabled, containerRef, videoPool, effectivePreload]);
	useEffect(() => {
		const video = videoRef.current;
		if (!video) return;
		stopPlaybackRef.current?.();
		stopPlaybackRef.current = startPlayback(video, {autoPlay, playbackStartTime}, videoPool);
	}, [videoPool, autoPlay, playbackStartTime]);
	return videoRef;
}
